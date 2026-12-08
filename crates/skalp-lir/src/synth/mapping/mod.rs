//! Technology Mapping
//!
//! This module implements cut-based technology mapping for converting
//! AIGs to gate-level netlists using cells from a technology library.
//!
//! # Algorithm Overview
//!
//! 1. **Cut Enumeration**: Find K-feasible cuts for each node
//! 2. **Cut Evaluation**: Score cuts based on area, delay, or other metrics
//! 3. **Covering**: Select best cuts to cover the entire AIG
//! 4. **Recovery**: Apply area recovery on non-critical paths
//!
//! # References
//!
//! - Cong, J., & Ding, Y. (1994). FlowMap: An optimal technology mapping algorithm.
//! - Mishchenko, A., et al. (2007). Combinational and sequential mapping with priority cuts.

mod cell_sizer;
mod cut_mapper;
mod delay_mapper;
mod phase_mapper;

pub use cell_sizer::{
    size_cells, size_cells_for_area, size_cells_for_timing, CellSizer, CellSizingConfig,
    CellSizingStats, DriveStrength,
};
pub use cut_mapper::{CutMapper, CutMapperConfig, MappingResult};
pub use delay_mapper::{DelayMapper, DelayMappingConfig};

use super::timing::CellTiming;
use super::{Aig, AigNodeId, Cut};
use crate::tech_library::{CellFunction, TechLibrary};
use indexmap::IndexMap;

/// Returns the canonical pin evaluation order for a cell function.
///
/// This defines the order gate_eval expects inputs in, using the same
/// abstract pin names (A, B, C, S, D) as `function_to_truth_tables`.
/// The pin_mapping on each CutMatch/MappedNode tells us which leaf
/// maps to which functional pin; this function tells us where each
/// functional pin goes in the eval input vector.
///
/// For most cells this is just alphabetical (A, B, C, D).
/// For MUX2, gate_eval expects [sel, d0, d1] = [S, A, B].
pub fn eval_pin_order(function: &CellFunction) -> Option<&'static [&'static str]> {
    match function {
        // 1-input
        CellFunction::Inv | CellFunction::Buf => Some(&["A"]),
        // 2-input symmetric — order doesn't matter, but canonical is [A, B]
        CellFunction::And2
        | CellFunction::Or2
        | CellFunction::Nand2
        | CellFunction::Nor2
        | CellFunction::Xor2
        | CellFunction::Xnor2 => Some(&["A", "B"]),
        // 2-input asymmetric
        CellFunction::AndNot | CellFunction::OrNot => Some(&["A", "B"]),
        // 3-input symmetric
        CellFunction::And3 | CellFunction::Or3 | CellFunction::Nand3 | CellFunction::Nor3 => {
            Some(&["A", "B", "C"])
        }
        // 3-input asymmetric — gate_eval expects [a, b, c] = [A, B, C]
        CellFunction::Aoi21 | CellFunction::Oai21 => Some(&["A", "B", "C"]),
        // 4-input symmetric
        CellFunction::And4 | CellFunction::Or4 | CellFunction::Nand4 | CellFunction::Nor4 => {
            Some(&["A", "B", "C", "D"])
        }
        // 4-input asymmetric — gate_eval expects [a, b, c, d] = [A, B, C, D]
        CellFunction::Aoi22 | CellFunction::Oai22 => Some(&["A", "B", "C", "D"]),
        // MUX2: gate_eval expects [sel, d0, d1] = [S, A, B]
        CellFunction::Mux2 => Some(&["S", "A", "B"]),
        _ => None,
    }
}

/// Mapping objective
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum MappingObjective {
    /// Minimize area (gate count)
    Area,
    /// Minimize delay (critical path)
    Delay,
    /// Balance area and delay
    #[default]
    Balanced,
}

/// A mapped node in the netlist
#[derive(Debug, Clone)]
pub struct MappedNode {
    /// Cell type from library
    pub cell_type: String,
    /// Input connections (AigNodeId, inverted)
    pub inputs: Vec<(AigNodeId, bool)>,
    /// Cell area
    pub area: f64,
    /// Cell delay (worst-case)
    pub delay: f64,
    /// Whether the cell's output needs to be inverted
    /// When true, the actual function is !cell_function
    /// This can be absorbed if consumers use the inverted output
    pub output_inverted: bool,
    /// Truth table for LUT cells (used by AIG writer to emit LUT INIT values)
    pub truth_table: Option<u64>,
    /// Pin mapping: cut leaf i maps to cell pin pin_mapping[i].
    /// For asymmetric gates with permuted truth tables (e.g. OAI21),
    /// the AIG writer uses this to reorder input nets to match cell pin order.
    pub pin_mapping: Option<Vec<String>>,
}

/// Mapping statistics
#[derive(Debug, Clone, Default)]
pub struct MappingStats {
    /// Total number of cells
    pub cell_count: usize,
    /// Total area
    pub total_area: f64,
    /// Critical path delay
    pub critical_delay: f64,
    /// Number of inverters
    pub inverter_count: usize,
    /// Number of buffers
    pub buffer_count: usize,
    /// Cells by type
    pub cells_by_type: IndexMap<String, usize>,
}

impl MappingStats {
    /// Create new empty stats
    pub fn new() -> Self {
        Self::default()
    }

    /// Record a cell
    pub fn record_cell(&mut self, cell_type: &str, area: f64) {
        self.cell_count += 1;
        self.total_area += area;

        *self.cells_by_type.entry(cell_type.to_string()).or_insert(0) += 1;

        if cell_type.starts_with("INV") {
            self.inverter_count += 1;
        } else if cell_type.starts_with("BUF") {
            self.buffer_count += 1;
        }
    }

    /// Get summary string
    pub fn summary(&self) -> String {
        format!(
            "Cells: {}, Area: {:.1}, Delay: {:.1}ps, Inv: {}, Buf: {}",
            self.cell_count,
            self.total_area,
            self.critical_delay,
            self.inverter_count,
            self.buffer_count
        )
    }
}

/// Cut match: associates a cut with a library cell
#[derive(Debug, Clone)]
pub struct CutMatch {
    /// The cut being matched
    pub cut: Cut,
    /// Matched cell type
    pub cell_type: String,
    /// Cell area
    pub area: f64,
    /// Cell delay
    pub delay: f64,
    /// Input pin mapping (cut leaf index -> cell pin name)
    pub pin_mapping: Vec<String>,
    /// Whether each input should be inverted
    pub input_inversions: Vec<bool>,
    /// Whether output should be inverted
    pub output_inverted: bool,
}

/// A library cell that computes a cut's function or its complement, from
/// the cut's leaves or their complements
#[derive(Debug, Clone)]
pub struct PhasedMatch {
    /// Matched cell type
    pub cell_type: String,
    /// Cell area
    pub area: f64,
    /// Cell delay
    pub delay: f64,
    /// Input pin mapping (cut leaf index -> cell pin name)
    pub pin_mapping: Vec<String>,
    /// Per leaf, whether the cell reads its complement
    pub leaf_inverted: Vec<bool>,
    /// Whether the cell's output is the complement of the cut's function
    pub output_inverted: bool,
}

/// `table` over `inputs` variables, with variable `input` complemented
fn table_with_input_negated(table: u64, input: usize) -> u64 {
    const HIGH: [u64; 6] = [
        0xAAAA_AAAA_AAAA_AAAA,
        0xCCCC_CCCC_CCCC_CCCC,
        0xF0F0_F0F0_F0F0_F0F0,
        0xFF00_FF00_FF00_FF00,
        0xFFFF_0000_FFFF_0000,
        0xFFFF_FFFF_0000_0000,
    ];
    let shift = 1u32 << input;
    ((table & HIGH[input]) >> shift) | ((table << shift) & HIGH[input])
}

/// Delay of a LUT5 made of two LUT4s and a mux, relative to one LUT4. A
/// mapping level stands for a LUT and the route into it: on Nexus 276 ps
/// against 213 ps through the cell, plus ~700 ps of routing either way, so
/// (276 + 700) / (213 + 700) = 1.07. Rounding this up costs depth: the
/// mapper then takes an extra LUT4 level to save a few LUT5s.
const WIDE_LUT_DELAY_FACTOR: f64 = 1.07;

/// Library cell matcher

#[derive(Debug)]
pub struct CellMatcher {
    /// Cell library
    cells: IndexMap<String, CellTiming>,
    /// Truth table to cell mapping
    tt_to_cell: IndexMap<u64, Vec<CellMatch>>,
    /// Universal LUT cells for FPGA targets: (cell_name, area, delay,
    /// max_inputs), narrowest first. ANY truth table with ≤max_inputs is
    /// implementable in one such cell.
    universal_luts: Vec<(String, f64, f64, usize)>,
    /// Area and delay of the library's smallest inverter: what a cell
    /// matched on the complement of a cut's function costs on top
    inverter: Option<(f64, f64)>,
    /// Whether the delays are the library's own (ps), not level counts
    real_delays: bool,
    /// Whether the areas are the library's own
    real_areas: bool,
}

/// Every order of `0..n`
fn permutations(n: usize) -> Vec<Vec<usize>> {
    let mut result = vec![Vec::new()];
    for _ in 0..n {
        result = result
            .into_iter()
            .flat_map(|prefix: Vec<usize>| {
                (0..n)
                    .filter(|i| !prefix.contains(i))
                    .map(|i| {
                        let mut next = prefix.clone();
                        next.push(i);
                        next
                    })
                    .collect::<Vec<_>>()
            })
            .collect();
    }
    result
}

/// The truth table over cut leaves of a cell with truth table `table` over
/// its pins, when leaf `i` drives pin `order[i]`
fn permuted_table(table: u64, order: &[usize]) -> u64 {
    let mut result = 0u64;
    for row in 0..1usize << order.len() {
        let pin_row = order.iter().enumerate().fold(0usize, |acc, (leaf, &pin)| {
            acc | (((row >> leaf) & 1) << pin)
        });
        result |= ((table >> pin_row) & 1) << row;
    }
    result
}

#[derive(Debug, Clone)]
struct CellMatch {
    cell_type: String,
    area: f64,
    delay: f64,
    input_pins: Vec<String>,
}

impl CellMatcher {
    /// Create a new cell matcher with hardcoded cells for testing
    ///
    /// # Warning
    /// This is intended for testing only. For production use,
    /// use `from_library()` to ensure cells come from the target library.
    #[cfg(test)]
    pub fn new() -> Self {
        let mut matcher = Self {
            cells: IndexMap::new(),
            tt_to_cell: IndexMap::new(),
            universal_luts: Vec::new(),
            inverter: None,
            real_delays: false,
            real_areas: false,
        };
        matcher.init_basic_cells();
        matcher
    }

    /// Create a cell matcher from a technology library
    ///
    /// This is the only way to create a CellMatcher for production use.
    /// The matcher will only contain cells available in the library.
    /// If the library is missing required cells, synthesis will fail
    /// when attempting to use unavailable cells.
    pub fn from_library(library: &TechLibrary) -> Self {
        let mut matcher = Self {
            cells: IndexMap::new(),
            tt_to_cell: IndexMap::new(),
            universal_luts: Vec::new(),
            inverter: None,
            real_delays: false,
            real_areas: false,
        };

        // Real areas where every cell logic can map onto has one
        let real_area = !library.is_fpga()
            && library.iter_cells().all(|(_, cell)| {
                cell.area.is_some()
                    || (Self::function_to_truth_tables(&cell.function).is_none()
                        && !matches!(cell.function, CellFunction::Table { .. }))
            });

        // Real delays likewise, where every such cell has timing arcs: the
        // slowest arc into a typical load of three inverter inputs. Without
        // them a slow cell and a fast one look alike, and with real areas
        // the mapper would build a carry chain from the smallest cell
        // whatever its speed.
        let mappable = |cell: &crate::tech_library::LibraryCell| {
            Self::function_to_truth_tables(&cell.function).is_some()
                || matches!(cell.function, CellFunction::Table { .. })
        };
        let arc_delay = |cell: &crate::tech_library::LibraryCell, load_ff: f64| {
            cell.timing
                .as_ref()?
                .arcs
                .values()
                .map(|arc| arc.avg_delay_ps(load_ff))
                .reduce(f64::max)
        };
        let load_ff = 3.0
            * library
                .iter_cells()
                .filter(|(_, cell)| matches!(cell.function, CellFunction::Inv))
                .filter_map(|(_, cell)| cell.input_capacitance_ff)
                .min()
                .map_or(3.0, f64::from);
        let real_delay = real_area
            && library
                .iter_cells()
                .filter(|(_, cell)| mappable(cell) || matches!(cell.function, CellFunction::Inv))
                .all(|(_, cell)| arc_delay(cell, load_ff).is_some());

        matcher.real_delays = real_delay;
        matcher.real_areas = real_area;

        // Of the drive strengths of one gate, the mapper uses the smallest.
        // The stronger ones are faster into the same load, so with real
        // delays every cell on a long path would be the largest of its
        // kind; sizing belongs after placement, when the loads are known.
        let mut smallest: std::collections::HashMap<&CellFunction, (&str, f64)> =
            std::collections::HashMap::new();
        if real_area {
            for (name, cell) in library.iter_cells().filter(|(_, cell)| mappable(cell)) {
                let area = cell.area.unwrap_or(f64::MAX);
                let entry = smallest.entry(&cell.function).or_insert((name, area));
                if area < entry.1 {
                    *entry = (name, area);
                }
            }
        }

        // Add cells from the library based on their function
        for (name, cell) in library.iter_cells() {
            if smallest
                .get(&cell.function)
                .is_some_and(|&(kept, _)| kept != name)
            {
                continue;
            }
            // Universal LUT cells for FPGA targets. A LUT5 built from two
            // LUT4s and a mux takes the area of two LUT4s.
            let lut_inputs = match &cell.function {
                CellFunction::Lut4 => Some(4),
                CellFunction::Lut5 => Some(5),
                CellFunction::Lut6 => Some(6),
                _ => None,
            };
            if let Some(k) = lut_inputs {
                let area = 1.0 + cell.fit * 15.0;
                let delay = 15.0 + cell.fit * 50.0;
                if !matcher.universal_luts.iter().any(|l| l.3 == k) {
                    matcher
                        .universal_luts
                        .push((name.to_string(), area, delay, k));
                }
            }

            // A standard cell library gives each cell's area: the mapper
            // then weighs a wide gate against the small ones it replaces.
            // Elsewhere fit stands for relative complexity
            // (fit ~0.05-0.2 → area ~1-4).
            let area = match cell.area {
                Some(area) if real_area => area,
                _ => 1.0 + cell.fit * 15.0,
            };
            let delay = match arc_delay(cell, load_ff) {
                Some(delay) if real_delay => delay,
                _ => 15.0 + cell.fit * 50.0,
            };
            if matches!(cell.function, CellFunction::Inv) {
                let inverter = matcher.inverter.get_or_insert((area, delay));
                if area < inverter.0 {
                    *inverter = (area, delay);
                }
            }

            if let Some(tt_pin_pairs) = Self::function_to_truth_tables(&cell.function) {
                // Each pair has its own truth table and pin mapping
                for (tt, pins) in tt_pin_pairs {
                    matcher.add_cell_match(tt, name, area, delay, pins);
                }
            }

            // A cell given by its truth table matches under every order
            // of its pins: one entry per distinct table
            if let CellFunction::Table { inputs, table } = cell.function {
                let inputs = inputs as usize;
                if inputs == cell.inputs.len() {
                    let mut seen = Vec::new();
                    for order in permutations(inputs) {
                        // Leaf `i` of the cut drives pin `order[i]`
                        let tt = permuted_table(table, &order);
                        if seen.contains(&tt) {
                            continue;
                        }
                        seen.push(tt);
                        let pins: Vec<&str> =
                            order.iter().map(|&pin| cell.inputs[pin].as_str()).collect();
                        matcher.add_cell_match(tt, name, area, delay, pins);
                    }
                }
            }
        }

        matcher.universal_luts.sort_by_key(|l| l.3);
        // A LUT5 next to LUT4s is two of them and a mux (see
        // CellFunction::Lut5): twice the area, and a little slower than one
        // LUT4 (the mux), far less than two LUT4 levels and the route
        // between them.
        if let Some(&(_, lut4_area, lut4_delay, _)) =
            matcher.universal_luts.iter().find(|l| l.3 == 4)
        {
            for lut in matcher.universal_luts.iter_mut().filter(|l| l.3 == 5) {
                lut.1 = 2.0 * lut4_area;
                lut.2 = lut4_delay * WIDE_LUT_DELAY_FACTOR;
            }
        }
        matcher
    }

    /// The narrowest universal LUT cell that takes `num_inputs` inputs.
    fn universal_lut_for(&self, num_inputs: usize) -> Option<&(String, f64, f64, usize)> {
        self.universal_luts.iter().find(|l| l.3 >= num_inputs)
    }

    /// Map a CellFunction to its truth table(s) and pin names
    ///
    /// Returns None for functions that don't have a simple truth table
    /// (like sequential elements or custom cells).
    /// Each entry in the vector is (truth_table, pin_mapping) to correctly
    /// handle permutations where inputs need reordering.
    fn function_to_truth_tables(function: &CellFunction) -> Option<Vec<(u64, Vec<&'static str>)>> {
        match function {
            // 2-input gates - symmetric, no need for permutations
            CellFunction::And2 => Some(vec![(0x8, vec!["A", "B"])]),
            CellFunction::Or2 => Some(vec![(0xE, vec!["A", "B"])]),
            CellFunction::Nand2 => Some(vec![(0x7, vec!["A", "B"])]),
            CellFunction::Nor2 => Some(vec![(0x1, vec!["A", "B"])]),
            CellFunction::Xor2 => Some(vec![(0x6, vec!["A", "B"])]),
            CellFunction::Xnor2 => Some(vec![(0x9, vec!["A", "B"])]),
            // ANDNOT/ORNOT need different pin orderings for each permutation
            CellFunction::AndNot => Some(vec![
                (0x2, vec!["A", "B"]), // a & ~b
                (0x4, vec!["B", "A"]), // ~a & b (swap inputs)
            ]),
            CellFunction::OrNot => Some(vec![
                (0xB, vec!["A", "B"]), // a | ~b
                (0xD, vec!["B", "A"]), // ~a | b (swap inputs)
            ]),

            // 3-input gates - symmetric
            CellFunction::And3 => Some(vec![(0x80, vec!["A", "B", "C"])]),
            CellFunction::Or3 => Some(vec![(0xFE, vec!["A", "B", "C"])]),
            CellFunction::Nand3 => Some(vec![(0x7F, vec!["A", "B", "C"])]),
            CellFunction::Nor3 => Some(vec![(0x01, vec!["A", "B", "C"])]),

            // 4-input gates - symmetric
            CellFunction::And4 => Some(vec![(0x8000, vec!["A", "B", "C", "D"])]),
            CellFunction::Or4 => Some(vec![(0xFFFE, vec!["A", "B", "C", "D"])]),
            CellFunction::Nand4 => Some(vec![(0x7FFF, vec!["A", "B", "C", "D"])]),
            CellFunction::Nor4 => Some(vec![(0x0001, vec!["A", "B", "C", "D"])]),

            // Complex gates - each permutation needs its own pin mapping
            CellFunction::Aoi21 => Some(vec![
                // AOI21(A,B,C) = ~((A&B) | C); A,B symmetric (AND pair), C is OR input
                (0x07, vec!["A", "B", "C"]), // C=i2: ~((i0&i1) | i2)
                (0x13, vec!["A", "C", "B"]), // C=i1: ~((i0&i2) | i1)
                (0x15, vec!["C", "A", "B"]), // C=i0: ~((i1&i2) | i0)
            ]),
            CellFunction::Oai21 => Some(vec![
                // OAI21(A,B,C) = ~((A|B) & C); A,B symmetric (OR pair), C is AND input
                (0x1F, vec!["A", "B", "C"]), // C=i2: ~((i0|i1) & i2)
                (0x37, vec!["A", "C", "B"]), // C=i1: ~((i0|i2) & i1)
                (0x57, vec!["C", "A", "B"]), // C=i0: ~((i1|i2) & i0)
            ]),
            // AOI22(A,B,C,D) = ~((A&B) | (C&D)); OAI22 the same with | and &.
            // Each list names the pin of input i0, i1, i2, i3, one entry per
            // pairing of the inputs: (i0,i1)(i2,i3), (i0,i2)(i1,i3), (i0,i3)(i1,i2).
            CellFunction::Aoi22 => Some(vec![
                (0x0777, vec!["A", "B", "C", "D"]),
                (0x135F, vec!["A", "C", "B", "D"]),
                (0x153F, vec!["A", "C", "D", "B"]),
            ]),
            CellFunction::Oai22 => Some(vec![
                (0x111F, vec!["A", "B", "C", "D"]),
                (0x0537, vec!["A", "C", "B", "D"]),
                (0x0357, vec!["A", "C", "D", "B"]),
            ]),

            // MUX: s ? b : a
            // All 6 input permutations for proper matching regardless of leaf ordering
            // The truth table depends on which input maps to index 0, 1, 2
            CellFunction::Mux2 => Some(vec![
                (0xCA, vec!["A", "B", "S"]), // inputs: (A=i0, B=i1, S=i2)
                (0xE2, vec!["A", "S", "B"]), // inputs: (A=i0, S=i1, B=i2)
                (0xAC, vec!["B", "A", "S"]), // inputs: (B=i0, A=i1, S=i2)
                (0xB8, vec!["B", "S", "A"]), // inputs: (B=i0, S=i1, A=i2)
                (0xE4, vec!["S", "A", "B"]), // inputs: (S=i0, A=i1, B=i2)
                (0xD8, vec!["S", "B", "A"]), // inputs: (S=i0, B=i1, A=i2)
            ]),

            // Sequential and other cells don't have truth tables
            _ => None,
        }
    }

    /// Initialize with basic combinational cells (for testing only)
    #[cfg(test)]
    fn init_basic_cells(&mut self) {
        // 2-input gates (truth table for 2 inputs: bits [0..3])
        // AND: f = a & b, tt = 1000 = 0x8
        self.add_cell_match(0x8, "AND2_X1", 2.0, 25.0, vec!["A", "B"]);

        // OR: f = a | b, tt = 1110 = 0xE
        self.add_cell_match(0xE, "OR2_X1", 2.0, 22.0, vec!["A", "B"]);

        // NAND: f = !(a & b), tt = 0111 = 0x7
        self.add_cell_match(0x7, "NAND2_X1", 1.5, 18.0, vec!["A", "B"]);

        // NOR: f = !(a | b), tt = 0001 = 0x1
        self.add_cell_match(0x1, "NOR2_X1", 1.5, 20.0, vec!["A", "B"]);

        // XOR: f = a ^ b, tt = 0110 = 0x6
        self.add_cell_match(0x6, "XOR2_X1", 3.0, 35.0, vec!["A", "B"]);

        // XNOR: f = !(a ^ b), tt = 1001 = 0x9
        self.add_cell_match(0x9, "XNOR2_X1", 3.0, 35.0, vec!["A", "B"]);

        // ANDNOT: f = a & ~b, tt = 0010 = 0x2
        // (output when: a=0,b=0->0, a=0,b=1->0, a=1,b=0->1, a=1,b=1->0)
        self.add_cell_match(0x2, "ANDNOT_X1", 1.5, 20.0, vec!["A", "B"]);
        // ANDNOT permuted: f = ~a & b, tt = 0100 = 0x4 (swap inputs)
        self.add_cell_match(0x4, "ANDNOT_X1", 1.5, 20.0, vec!["B", "A"]);

        // ORNOT: f = a | ~b, tt = 1011 = 0xB
        // (output when: a=0,b=0->1, a=0,b=1->0, a=1,b=0->1, a=1,b=1->1)
        self.add_cell_match(0xB, "ORNOT_X1", 1.5, 20.0, vec!["A", "B"]);
        // ORNOT permuted: f = ~a | b, tt = 1101 = 0xD (swap inputs)
        self.add_cell_match(0xD, "ORNOT_X1", 1.5, 20.0, vec!["B", "A"]);

        // Single input gates
        // Inverter: f = !a, tt = 01 = 0x1 for 1 input
        // Buffer: f = a, tt = 10 = 0x2 for 1 input
        // Note: These are handled specially in mapping

        // 3-input gates
        // AND3: tt for 3 inputs (8 bits), f = a & b & c
        self.add_cell_match(0x80, "AND3_X1", 2.5, 30.0, vec!["A", "B", "C"]);

        // OR3: f = a | b | c
        self.add_cell_match(0xFE, "OR3_X1", 2.5, 28.0, vec!["A", "B", "C"]);

        // NAND3: f = !(a & b & c)
        self.add_cell_match(0x7F, "NAND3_X1", 2.0, 22.0, vec!["A", "B", "C"]);

        // NOR3: f = !(a | b | c)
        self.add_cell_match(0x01, "NOR3_X1", 2.0, 24.0, vec!["A", "B", "C"]);

        // MUX (3-input function): s ? b : a
        // All 6 input permutations for proper matching regardless of leaf ordering
        self.add_cell_match(0xCA, "MUX2_X1", 3.0, 30.0, vec!["A", "B", "S"]);
        self.add_cell_match(0xD2, "MUX2_X1", 3.0, 30.0, vec!["A", "S", "B"]);
        self.add_cell_match(0xAC, "MUX2_X1", 3.0, 30.0, vec!["B", "A", "S"]);
        self.add_cell_match(0xB4, "MUX2_X1", 3.0, 30.0, vec!["B", "S", "A"]);
        self.add_cell_match(0xE4, "MUX2_X1", 3.0, 30.0, vec!["S", "A", "B"]);
        self.add_cell_match(0xD8, "MUX2_X1", 3.0, 30.0, vec!["S", "B", "A"]);

        // AOI21: !(a & b | c)
        self.add_cell_match(0x15, "AOI21_X1", 2.0, 20.0, vec!["A", "B", "C"]);

        // OAI21: !((a | b) & c)
        self.add_cell_match(0x57, "OAI21_X1", 2.0, 20.0, vec!["A", "B", "C"]);

        // 4-input gates (16 bits)
        self.add_cell_match(0x8000, "AND4_X1", 3.0, 35.0, vec!["A", "B", "C", "D"]);
        self.add_cell_match(0xFFFE, "OR4_X1", 3.0, 32.0, vec!["A", "B", "C", "D"]);
        self.add_cell_match(0x7FFF, "NAND4_X1", 2.5, 25.0, vec!["A", "B", "C", "D"]);
        self.add_cell_match(0x0001, "NOR4_X1", 2.5, 28.0, vec!["A", "B", "C", "D"]);

        // AOI4: !(a&b | c&d) - 4-input AND-OR-Invert with 2+2 structure
        // Truth tables for different pairings of 4 inputs:
        // !(a&b | c&d) = 0x0777 - pairs are (0,1) and (2,3)
        // !(a&c | b&d) = 0x135F - pairs are (0,2) and (1,3)
        // !(a&d | b&c) = 0x153F - pairs are (0,3) and (1,2)
        self.add_cell_match(0x0777, "AOI4_X1", 2.0, 22.0, vec!["A", "B", "C", "D"]);
        self.add_cell_match(0x135F, "AOI4_X1", 2.0, 22.0, vec!["A", "C", "B", "D"]);
        self.add_cell_match(0x153F, "AOI4_X1", 2.0, 22.0, vec!["A", "C", "D", "B"]);

        // OAI4: !((a|b) & (c|d)) - 4-input OR-AND-Invert with 2+2 structure
        // Truth tables for different pairings:
        // !((a|b) & (c|d)) = 0x111F - pairs are (0,1) and (2,3)
        // !((a|c) & (b|d)) = 0x0537 - pairs are (0,2) and (1,3)
        // !((a|d) & (b|c)) = 0x0357 - pairs are (0,3) and (1,2)
        self.add_cell_match(0x111F, "OAI4_X1", 2.0, 22.0, vec!["A", "B", "C", "D"]);
        self.add_cell_match(0x0537, "OAI4_X1", 2.0, 22.0, vec!["A", "C", "B", "D"]);
        self.add_cell_match(0x0357, "OAI4_X1", 2.0, 22.0, vec!["A", "C", "D", "B"]);

        // Additional AOI21/OAI21 permutations for better matching
        // Standard AOI21: !(a&b | c) with c as the single input
        // 0x15 is !(a | b&c), so we need to add !(a&b | c) = 0x07
        self.add_cell_match(0x07, "AOI21_X1", 2.0, 20.0, vec!["A", "B", "C"]); // !(a&b | c)
                                                                               // Other permutations
        self.add_cell_match(0x23, "AOI21_X1", 2.0, 20.0, vec!["A", "C", "B"]); // !(a&c | b)
        self.add_cell_match(0x45, "AOI21_X1", 2.0, 20.0, vec!["B", "C", "A"]); // !(b&c | a)

        // Standard OAI21: !((a|b) & c) with c as the single input
        // 0x57 is !((a|b) & c), let's add permutations
        self.add_cell_match(0x1F, "OAI21_X1", 2.0, 20.0, vec!["A", "B", "C"]); // !((a|b) & c)
        self.add_cell_match(0x2F, "OAI21_X1", 2.0, 20.0, vec!["A", "C", "B"]); // !((a|c) & b)
        self.add_cell_match(0x4F, "OAI21_X1", 2.0, 20.0, vec!["B", "C", "A"]); // !((b|c) & a)
    }

    fn add_cell_match(
        &mut self,
        truth_table: u64,
        cell_type: &str,
        area: f64,
        delay: f64,
        pins: Vec<&str>,
    ) {
        let entry = self.tt_to_cell.entry(truth_table).or_default();
        entry.push(CellMatch {
            cell_type: cell_type.to_string(),
            area,
            delay,
            input_pins: pins.iter().map(|s| s.to_string()).collect(),
        });
    }

    /// Find matching cells for a truth table
    pub fn find_matches(&self, truth_table: u64, num_inputs: usize) -> Vec<CutMatch> {
        let mut matches = Vec::new();

        // Mask truth table to the actual number of inputs
        // (six inputs fill the whole word)
        let mask = if num_inputs >= 6 {
            u64::MAX
        } else {
            (1u64 << (1 << num_inputs)) - 1
        };
        let tt = truth_table & mask;

        // Direct match FIRST (non-inverted) — preferred when costs are equal.
        // Using output_inverted=false avoids cascading inverter cells through
        // multi-level logic (e.g., carry chains in adders).
        if let Some(cells) = self.tt_to_cell.get(&tt) {
            for cell in cells {
                if cell.input_pins.len() == num_inputs {
                    matches.push(CutMatch {
                        cut: Cut {
                            leaves: Vec::new(),
                            truth_table: tt,
                            area_cost: cell.area as f32,
                            arrival_time: cell.delay as f32,
                            area_flow: cell.area as f32,
                            edge_count: num_inputs as u32,
                        },
                        cell_type: cell.cell_type.clone(),
                        area: cell.area,
                        delay: cell.delay,
                        pin_mapping: cell.input_pins.clone(),
                        input_inversions: vec![false; num_inputs],
                        output_inverted: false,
                    });
                }
            }
        }

        // A LUT that holds the cut computes any function of its inputs, so
        // on a LUT target a gate plus an output inverter is never better than
        // one LUT: the inverter is another cell and another level.
        let lut_covers = self.universal_lut_for(num_inputs).is_some();

        // Inverted match — fallback when no direct match exists, or when the
        // inverted cell has strictly better area/delay.
        let inverted_tt = !tt & mask;
        // Readers of the node take it through an inverter
        let (inverter_area, inverter_delay) = self.inverter.unwrap_or((0.0, 0.0));
        if let Some(cells) = self.tt_to_cell.get(&inverted_tt).filter(|_| !lut_covers) {
            for cell in cells {
                if cell.input_pins.len() == num_inputs {
                    matches.push(CutMatch {
                        cut: Cut {
                            leaves: Vec::new(),
                            truth_table: tt,
                            area_cost: cell.area as f32,
                            arrival_time: cell.delay as f32,
                            area_flow: cell.area as f32,
                            edge_count: num_inputs as u32,
                        },
                        cell_type: cell.cell_type.clone(),
                        area: cell.area + inverter_area,
                        delay: cell.delay + inverter_delay,
                        pin_mapping: cell.input_pins.clone(),
                        input_inversions: vec![false; num_inputs],
                        output_inverted: true,
                    });
                }
            }
        }

        // Universal LUT fallback: for FPGA targets, ANY truth table with ≤K inputs
        // can be implemented in a single LUT cell. This avoids the AND2_X1 fallback
        // which wastes 2–3 of the LUT's 4 inputs.
        if matches.is_empty() {
            if let Some((lut_name, area, delay, _)) = self.universal_lut_for(num_inputs) {
                let (area, delay) = (*area, *delay);
                {
                    let pin_names: Vec<String> =
                        (0..num_inputs).map(|i| format!("I{}", i)).collect();
                    matches.push(CutMatch {
                        cut: Cut {
                            leaves: Vec::new(),
                            truth_table: tt,
                            area_cost: area as f32,
                            arrival_time: delay as f32,
                            area_flow: area as f32,
                            edge_count: num_inputs as u32,
                        },
                        cell_type: lut_name.clone(),
                        area,
                        delay,
                        pin_mapping: pin_names,
                        input_inversions: vec![false; num_inputs],
                        output_inverted: false,
                    });
                }
            }
        }

        matches
    }

    /// Whether cell delays are the library's own, in picoseconds
    pub fn has_real_delays(&self) -> bool {
        self.real_delays
    }

    /// Whether signals are mapped in both polarities: a standard-cell
    /// library, whose cells compute fixed functions and whose areas say
    /// what an inverter costs next to them. A LUT computes either polarity
    /// of any function, so there the question does not arise.
    pub fn maps_phases(&self) -> bool {
        self.real_areas && self.inverter.is_some() && self.universal_luts.is_empty()
    }

    /// Area and delay of the library's smallest inverter
    pub fn inverter(&self) -> (f64, f64) {
        self.inverter.unwrap_or((0.0, 0.0))
    }

    /// Every way a library cell computes `truth_table` over `num_inputs`
    /// leaves or its complement, reading each leaf plain or complemented.
    ///
    /// A cell with table `g` wired to leaves complemented as in `mask`
    /// computes `g(x ^ mask)`: it matches when that is the cut's function
    /// (or the complement), so `g` is that function with the masked
    /// variables complemented.
    pub fn find_phased_matches(&self, truth_table: u64, num_inputs: usize) -> Vec<PhasedMatch> {
        let mut matches = Vec::new();
        if num_inputs == 0 || num_inputs > 6 {
            return matches;
        }
        let bits = if num_inputs >= 6 {
            u64::MAX
        } else {
            (1u64 << (1 << num_inputs)) - 1
        };
        for output_inverted in [false, true] {
            let wanted = if output_inverted {
                !truth_table & bits
            } else {
                truth_table & bits
            };
            for mask in 0..(1usize << num_inputs) {
                let mut table = wanted;
                for input in (0..num_inputs).filter(|i| mask >> i & 1 == 1) {
                    table = table_with_input_negated(table, input) & bits;
                }
                let Some(cells) = self.tt_to_cell.get(&table) else {
                    continue;
                };
                for cell in cells.iter().filter(|c| c.input_pins.len() == num_inputs) {
                    matches.push(PhasedMatch {
                        cell_type: cell.cell_type.clone(),
                        area: cell.area,
                        delay: cell.delay,
                        pin_mapping: cell.input_pins.clone(),
                        leaf_inverted: (0..num_inputs).map(|i| mask >> i & 1 == 1).collect(),
                        output_inverted,
                    });
                }
            }
        }
        matches
    }

    /// Whether the library has a LUT cell, which computes any function
    pub fn has_universal_lut(&self) -> bool {
        !self.universal_luts.is_empty()
    }

    /// Area of the library's smallest inverter (0 without one)
    pub fn inverter_area(&self) -> f64 {
        self.inverter.map_or(0.0, |(area, _)| area)
    }

    /// The smallest cell that computes the complement of `truth_table`, as
    /// a match whose output is inverted, at the cell's own area and delay:
    /// for a node whose readers all take it inverted, and so need no
    /// inverter after this cell.
    pub fn find_complement_cell(&self, truth_table: u64, num_inputs: usize) -> Option<CutMatch> {
        let (inverter_area, inverter_delay) = self.inverter.unwrap_or((0.0, 0.0));
        self.find_matches(truth_table, num_inputs)
            .into_iter()
            .filter(|m| m.output_inverted)
            .min_by(|a, b| a.area.total_cmp(&b.area))
            .map(|mut m| {
                m.area -= inverter_area;
                m.delay -= inverter_delay;
                m
            })
    }

    /// Get area for a cell type
    pub fn get_area(&self, cell_type: &str) -> f64 {
        // Search through all truth table entries
        for cells in self.tt_to_cell.values() {
            for cell in cells {
                if cell.cell_type == cell_type {
                    return cell.area;
                }
            }
        }
        1.0 // Default
    }

    /// Get delay for a cell type
    pub fn get_delay(&self, cell_type: &str) -> f64 {
        for cells in self.tt_to_cell.values() {
            for cell in cells {
                if cell.cell_type == cell_type {
                    return cell.delay;
                }
            }
        }
        20.0 // Default
    }
}

#[cfg(test)]
impl Default for CellMatcher {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {

    #[test]
    fn negating_a_table_input_swaps_its_halves() {
        // a & b over (a = input 0, b = input 1)
        assert_eq!(table_with_input_negated(0x8, 0) & 0xF, 0x4); // !a & b
        assert_eq!(table_with_input_negated(0x8, 1) & 0xF, 0x2); // a & !b
                                                                 // Twice is the table itself, for every input of a six-input table
        let table = 0x0123_4567_89AB_CDEFu64;
        for input in 0..6 {
            let once = table_with_input_negated(table, input);
            assert_ne!(once, table);
            assert_eq!(table_with_input_negated(once, input), table);
        }
    }

    #[test]
    fn phased_matches_read_leaves_and_give_outputs_in_either_polarity() {
        let mut matcher = CellMatcher::new();
        matcher.tt_to_cell.clear();
        matcher.add_cell_match(0x7, "NAND2", 3.0, 10.0, vec!["A", "B"]);
        matcher.add_cell_match(0x1, "NOR2", 3.0, 12.0, vec!["A", "B"]);

        // a & b: a NAND with its output complemented, or a NOR of the
        // complemented leaves
        let matches = matcher.find_phased_matches(0x8, 2);
        let found = |cell: &str, leaves: [bool; 2], output: bool| {
            matches.iter().any(|m| {
                m.cell_type == cell && m.leaf_inverted == leaves && m.output_inverted == output
            })
        };
        assert!(found("NAND2", [false, false], true));
        assert!(found("NOR2", [true, true], false));
        assert_eq!(matches.len(), 2);

        // a & !b: the NOR reads a complemented, the NAND b
        let matches = matcher.find_phased_matches(0x2, 2);
        let found = |cell: &str, leaves: [bool; 2], output: bool| {
            matches.iter().any(|m| {
                m.cell_type == cell && m.leaf_inverted == leaves && m.output_inverted == output
            })
        };
        assert!(found("NOR2", [true, false], false));
        assert!(found("NAND2", [false, true], true));
        assert_eq!(matches.len(), 2);

        // Nothing computes an XOR
        assert!(matcher.find_phased_matches(0x6, 2).is_empty());
    }
    use super::*;

    /// A six-input cut fills the whole truth-table word (a 6-LUT library
    /// once overflowed building its mask)
    #[test]
    fn six_input_cuts_are_matched_without_overflow() {
        let matcher = CellMatcher::new();
        let _ = matcher.find_matches(0x8000_0000_0000_0001, 6);
        assert_eq!(crate::synth::npn::truth_table_ones(u64::MAX, 6), 64);
    }

    /// Every truth table the matcher offers for a cell, with its pin list,
    /// is what the cell computes with input i_k on the listed pin. A wrong
    /// pin list wires a matched cut into the cell crosswise (an AOI22 once
    /// paired (i0,i2)(i1,i3) where its table said (i0,i3)(i1,i2)).
    /// A library with an inverter and one truth-table cell
    fn table_library(name: &str, pins: &[&str], table: u64, area: f64) -> TechLibrary {
        let mut library = TechLibrary::new("test");
        let mut inverter =
            crate::tech_library::LibraryCell::new_comb("inv", CellFunction::Inv, 0.0);
        inverter.area = Some(3.75);
        library.add_cell(inverter);
        let mut cell = crate::tech_library::LibraryCell::new_comb(
            name,
            CellFunction::Table {
                inputs: pins.len() as u8,
                table,
            },
            0.0,
        );
        cell.inputs = pins.iter().map(|p| p.to_string()).collect();
        cell.outputs = vec!["X".to_string()];
        cell.area = Some(area);
        library.add_cell(cell);
        library
    }

    #[test]
    fn a_truth_table_cell_matches_under_any_order_of_its_pins() {
        // a21o: X = (A1 & A2) | B1, rows over [A1, A2, B1]
        let cell_table = 0b1111_1000u64;
        let pins = ["A1", "A2", "B1"];
        let matcher = CellMatcher::from_library(&table_library("a21o", &pins, cell_table, 8.76));

        // Every function of three leaves that the cell computes under some
        // pin order: the match names, per leaf, the pin it drives
        let mut matched = 0;
        for order in permutations(3) {
            let cut_table = permuted_table(cell_table, &order);
            let found = matcher.find_matches(cut_table, 3);
            let direct: Vec<_> = found.iter().filter(|m| !m.output_inverted).collect();
            assert_eq!(direct.len(), 1, "order {order:?}");
            let m = direct[0];
            assert_eq!(m.cell_type, "a21o");
            assert_eq!(m.area, 8.76);
            for row in 0..8u64 {
                // The cell's row when leaf i drives pin m.pin_mapping[i]
                let cell_row = m
                    .pin_mapping
                    .iter()
                    .enumerate()
                    .fold(0u64, |acc, (leaf, pin)| {
                        let k = pins.iter().position(|p| p == pin).unwrap() as u64;
                        acc | (((row >> leaf) & 1) << k)
                    });
                assert_eq!(
                    (cut_table >> row) & 1,
                    (cell_table >> cell_row) & 1,
                    "order {order:?} row {row}"
                );
            }
            matched += 1;
        }
        assert_eq!(matched, 6);
        // A1 and A2 are interchangeable: three distinct tables, not six
        let distinct: std::collections::HashSet<u64> = permutations(3)
            .iter()
            .map(|order| permuted_table(cell_table, order))
            .collect();
        assert_eq!(distinct.len(), 3);
        assert_eq!(
            matcher.tt_to_cell.values().map(Vec::len).sum::<usize>(),
            3,
            "one entry per distinct table"
        );
    }

    #[test]
    fn a_cell_matched_on_the_complement_pays_for_its_inverter() {
        let cell_table = 0b1111_1000u64;
        let matcher = CellMatcher::from_library(&table_library(
            "a21o",
            &["A1", "A2", "B1"],
            cell_table,
            8.76,
        ));
        // The complement (an a21oi) has no cell of its own here
        let found = matcher.find_matches(!cell_table & 0xff, 3);
        assert_eq!(found.len(), 1);
        assert!(found[0].output_inverted);
        assert_eq!(found[0].area, 8.76 + 3.75);
        assert!(found[0].delay > matcher.find_matches(cell_table, 3)[0].delay);
    }

    #[test]
    fn truth_tables_match_the_cells_on_their_pins() {
        use crate::primitive_eval::{cell_function_to_primitive, evaluate_primitive};
        let functions = [
            CellFunction::And2,
            CellFunction::Or2,
            CellFunction::Nand2,
            CellFunction::Nor2,
            CellFunction::Xor2,
            CellFunction::Xnor2,
            CellFunction::AndNot,
            CellFunction::OrNot,
            CellFunction::And3,
            CellFunction::Or3,
            CellFunction::Nand3,
            CellFunction::Nor3,
            CellFunction::And4,
            CellFunction::Or4,
            CellFunction::Nand4,
            CellFunction::Nor4,
            CellFunction::Aoi21,
            CellFunction::Oai21,
            CellFunction::Aoi22,
            CellFunction::Oai22,
            CellFunction::Mux2,
        ];
        for function in functions {
            let tables = CellMatcher::function_to_truth_tables(&function)
                .unwrap_or_else(|| panic!("{function:?}: no truth table"));
            let eval_pins = eval_pin_order(&function)
                .unwrap_or_else(|| panic!("{function:?}: no evaluation pin order"));
            let primitive = cell_function_to_primitive(&function);
            for (table, pins) in tables {
                assert_eq!(pins.len(), eval_pins.len(), "{function:?} {pins:?}");
                for row in 0..1u64 << pins.len() {
                    // input i_k drives pin pins[k]
                    let inputs: Vec<bool> = eval_pins
                        .iter()
                        .map(|pin| {
                            let k = pins.iter().position(|p| p == pin).expect("pin listed");
                            row >> k & 1 == 1
                        })
                        .collect();
                    let out = evaluate_primitive(&primitive, &inputs)[0];
                    assert_eq!(
                        out,
                        table >> row & 1 == 1,
                        "{function:?} table {table:#x} pins {pins:?}, row {row:#b}"
                    );
                }
            }
        }
    }

    #[test]
    fn test_mapping_stats() {
        let mut stats = MappingStats::new();
        stats.record_cell("AND2_X1", 2.0);
        stats.record_cell("INV_X1", 1.0);
        stats.record_cell("BUF_X1", 1.0);

        assert_eq!(stats.cell_count, 3);
        assert_eq!(stats.total_area, 4.0);
        assert_eq!(stats.inverter_count, 1);
        assert_eq!(stats.buffer_count, 1);
    }

    #[test]
    fn test_cell_matcher() {
        let matcher = CellMatcher::new();

        // AND2 should match truth table 0x8
        let matches = matcher.find_matches(0x8, 2);
        assert!(!matches.is_empty());
        assert!(matches.iter().any(|m| m.cell_type == "AND2_X1"));

        // OR2 should match truth table 0xE
        let matches = matcher.find_matches(0xE, 2);
        assert!(matches.iter().any(|m| m.cell_type == "OR2_X1"));
    }

    #[test]
    fn test_cell_matcher_with_inversion() {
        let matcher = CellMatcher::new();

        // NAND2 has tt = 0x7 = !AND2 (0x8)
        // Looking for AND with inverted output should find NAND
        let matches = matcher.find_matches(0x8, 2);
        // Direct AND2 match
        assert!(matches
            .iter()
            .any(|m| m.cell_type == "AND2_X1" && !m.output_inverted));
    }

    #[test]
    fn test_mapping_objective_default() {
        let obj = MappingObjective::default();
        assert_eq!(obj, MappingObjective::Balanced);
    }

    #[test]
    fn test_andnot_cell_matching() {
        let matcher = CellMatcher::new();

        // ANDNOT: a & ~b has truth table 0x2
        // Row 0 (a=0, b=0): 0 & ~0 = 0 & 1 = 0
        // Row 1 (a=1, b=0): 1 & ~0 = 1 & 1 = 1 <- bit 1
        // Row 2 (a=0, b=1): 0 & ~1 = 0 & 0 = 0
        // Row 3 (a=1, b=1): 1 & ~1 = 1 & 0 = 0
        // So truth table = 0010 = 0x2
        let matches = matcher.find_matches(0x2, 2);
        assert!(
            matches.iter().any(|m| m.cell_type == "ANDNOT_X1"),
            "Expected ANDNOT_X1 for truth table 0x2, got: {:?}",
            matches.iter().map(|m| &m.cell_type).collect::<Vec<_>>()
        );

        // ~a & b has truth table 0x4 (swap inputs)
        let matches = matcher.find_matches(0x4, 2);
        assert!(
            matches.iter().any(|m| m.cell_type == "ANDNOT_X1"),
            "Expected ANDNOT_X1 for truth table 0x4"
        );

        // ORNOT: a | ~b has truth table 0xB
        let matches = matcher.find_matches(0xB, 2);
        assert!(
            matches.iter().any(|m| m.cell_type == "ORNOT_X1"),
            "Expected ORNOT_X1 for truth table 0xB"
        );

        // ~a | b has truth table 0xD
        let matches = matcher.find_matches(0xD, 2);
        assert!(
            matches.iter().any(|m| m.cell_type == "ORNOT_X1"),
            "Expected ORNOT_X1 for truth table 0xD"
        );
    }

    #[test]
    fn test_library_aware_cell_matcher() {
        use crate::get_stdlib_library;

        let lib = get_stdlib_library("asic_7nm").expect("Failed to load library");
        let matcher = CellMatcher::from_library(&lib);

        // The library should have ANDNOT cells
        let matches = matcher.find_matches(0x2, 2);
        assert!(
            matches.iter().any(|m| m.cell_type.contains("ANDNOT")),
            "Library-aware matcher should find ANDNOT for truth table 0x2"
        );

        // Basic gates should still work
        let matches = matcher.find_matches(0x8, 2);
        assert!(
            matches.iter().any(|m| m.cell_type.contains("AND")),
            "Library-aware matcher should find AND2 for truth table 0x8"
        );
    }

    #[test]
    fn test_mux_all_permutations() {
        let matcher = CellMatcher::new();

        // All 6 MUX permutations should match MUX2_X1
        let mux_truth_tables = [0xCA, 0xD2, 0xAC, 0xB4, 0xE4, 0xD8];

        for tt in mux_truth_tables {
            let matches = matcher.find_matches(tt, 3);
            assert!(
                matches.iter().any(|m| m.cell_type == "MUX2_X1"),
                "Expected MUX2_X1 for truth table 0x{:02X}, got: {:?}",
                tt,
                matches.iter().map(|m| &m.cell_type).collect::<Vec<_>>()
            );
        }
    }
}
