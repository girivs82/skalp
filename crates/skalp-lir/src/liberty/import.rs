//! Building a [`TechLibrary`] from a PDK's Liberty file
//!
//! The technology mapper targets cells by what they compute
//! ([`CellFunction`]), and a netlist cell lists its connections in a fixed
//! order per function (a `Mux2` is `[sel, d0, d1]`). A Liberty file gives
//! each cell's function as a Boolean expression over its own pin names. The
//! importer bridges the two:
//!
//! - **Combinational cells.** The cell's truth table is compared with the
//!   table of every function the mapper knows, under every ordering of the
//!   cell's input pins. The reference tables come from
//!   [`evaluate_primitive`], the gate simulator's own definition of each
//!   function, so a cell is accepted exactly when it computes what Skalp
//!   simulates. The ordering that matches becomes the entry's pin list.
//! - **Other gates.** Any other cell with one output and up to six inputs
//!   (`a21o`, `o211ai`, `nand2b`, `mux2i`, ...) becomes a
//!   [`CellFunction::Table`]: its truth table over its pins in the
//!   library's order, which the mapper matches under every pin order.
//! - **Flip-flops and latches.** The `ff` or `latch` group gives the clock,
//!   the next state and the asynchronous clear; they are matched against
//!   the plain, reset, enable and reset-enable flip-flops, and the latch.
//! - **Tie cells.** An output whose function is `0` or `1`.
//!
//! A cell that matches nothing the mapper can use (a scan flip-flop, a
//! tristate buffer, a filler) is left out, and the [`ImportReport`] says
//! why, so nothing is dropped silently.
//!
//! Timing is reduced to the mapper's model, a delay linear in the load, by
//! fitting each arc's delay table at a mid-range input slew.

use super::ast::{parse_liberty, Group, LibertyParseError};
use super::expr::{BoolExpr, ExprError};
use crate::glob::glob_matches;
use crate::primitive_eval::{cell_function_to_primitive, evaluate_primitive};
use crate::tech_library::{
    ArcSense, CellDrive, CellFunction, CellPins, CellTables, CellTiming, CheckArc, CheckKind,
    DelayArc, LibraryCell, LookupTable, TechLibrary, TimingArc,
};
use indexmap::IndexMap;
use std::fmt;
use std::path::Path;

/// Why a Liberty file could not be imported
#[derive(Debug)]
pub enum LibertyImportError {
    /// The file could not be read
    Io(String),
    /// The file is not valid Liberty
    Syntax(LibertyParseError),
    /// The file is valid Liberty but not a usable cell library
    Library(String),
}

impl fmt::Display for LibertyImportError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            LibertyImportError::Io(message) => write!(f, "cannot read Liberty file: {message}"),
            LibertyImportError::Syntax(err) => write!(f, "{err}"),
            LibertyImportError::Library(message) => {
                write!(f, "unusable Liberty library: {message}")
            }
        }
    }
}

impl std::error::Error for LibertyImportError {}

impl From<LibertyParseError> for LibertyImportError {
    fn from(err: LibertyParseError) -> Self {
        LibertyImportError::Syntax(err)
    }
}

/// What an import did with each cell of the Liberty file
#[derive(Debug, Clone, Default)]
pub struct ImportReport {
    /// Cells the mapper can use: library entry name and its function. A
    /// cell with two useful outputs appears once per output.
    pub imported: Vec<(String, CellFunction)>,
    /// Cells left out, each with the reason
    pub skipped: Vec<(String, String)>,
}

impl ImportReport {
    /// One line saying how many cells were imported and left out
    pub fn summary(&self) -> String {
        format!(
            "{} cells imported, {} left out",
            self.imported.len(),
            self.skipped.len()
        )
    }
}

/// Read a Liberty file and build the library the mapper targets
///
/// `exclude` lists cell-name patterns (`*` matches any text) for cells that
/// must not be used, such as a flow's list of cells kept for clock trees.
pub fn import_liberty_file(
    path: &Path,
    exclude: &[String],
) -> Result<(TechLibrary, ImportReport), LibertyImportError> {
    import_liberty_file_with(path, exclude, &[], &[])
}

/// [`import_liberty_file`], with the cells clock trees are built from:
/// `clock_buffers` lists cell-name patterns for buffers that are kept for
/// clocks. They are imported as clock buffers ([`CellFunction::ClkBuf`]),
/// which logic is never mapped onto, whether or not `exclude` names them
/// (a flow's list of cells not to synthesize with usually does).
/// `delay_buffers` lists, in the same way, buffers kept for adding delay
/// where data comes too early for a hold check
/// ([`CellFunction::DelayBuf`]).
pub fn import_liberty_file_with(
    path: &Path,
    exclude: &[String],
    clock_buffers: &[String],
    delay_buffers: &[String],
) -> Result<(TechLibrary, ImportReport), LibertyImportError> {
    import_liberty_file_keeping(
        path,
        exclude,
        &Kept {
            clock_buffers,
            delay_buffers,
            diodes: &[],
        },
    )
}

/// The cells of a library that are kept for one purpose each, by
/// cell-name patterns (`*` matches any text). Logic is never mapped onto
/// them, and they are imported whether or not the list of cells to leave
/// out names them (a flow's list of cells not to synthesize with usually
/// does) and whatever the library says of using them.
#[derive(Debug, Clone, Copy, Default)]
pub struct Kept<'a> {
    /// Buffers for clock trees ([`CellFunction::ClkBuf`])
    pub clock_buffers: &'a [String],
    /// Buffers for adding delay where data comes too early for a hold
    /// check ([`CellFunction::DelayBuf`])
    pub delay_buffers: &'a [String],
    /// Antenna diodes ([`CellFunction::Diode`]): cells with one input pin
    /// and nothing else
    pub diodes: &'a [String],
}

/// [`import_liberty_file`], with the cells kept for a purpose (see
/// [`Kept`])
pub fn import_liberty_file_keeping(
    path: &Path,
    exclude: &[String],
    kept: &Kept,
) -> Result<(TechLibrary, ImportReport), LibertyImportError> {
    let text = std::fs::read_to_string(path)
        .map_err(|e| LibertyImportError::Io(format!("{}: {e}", path.display())))?;
    let library = parse_liberty(&text)?;
    import_liberty_keeping(&library, exclude, kept)
}

/// Build the library the mapper targets from a parsed Liberty `library`
/// group. See [`import_liberty_file`].
pub fn import_liberty(
    library: &Group,
    exclude: &[String],
) -> Result<(TechLibrary, ImportReport), LibertyImportError> {
    import_liberty_with(library, exclude, &[], &[])
}

/// [`import_liberty`], with the cells clock trees are built from and
/// those delay is added with (see [`import_liberty_file_with`])
pub fn import_liberty_with(
    library: &Group,
    exclude: &[String],
    clock_buffers: &[String],
    delay_buffers: &[String],
) -> Result<(TechLibrary, ImportReport), LibertyImportError> {
    import_liberty_keeping(
        library,
        exclude,
        &Kept {
            clock_buffers,
            delay_buffers,
            diodes: &[],
        },
    )
}

/// [`import_liberty`], with the cells kept for a purpose (see [`Kept`])
pub fn import_liberty_keeping(
    library: &Group,
    exclude: &[String],
    kept: &Kept,
) -> Result<(TechLibrary, ImportReport), LibertyImportError> {
    let (clock_buffers, delay_buffers) = (kept.clock_buffers, kept.delay_buffers);
    if library.kind != "library" {
        return Err(LibertyImportError::Library(format!(
            "the top-level group is `{}`, not `library`",
            library.kind
        )));
    }
    let units = Units::of(library)?;
    let templates: IndexMap<&str, &Group> = library
        .groups_of("lu_table_template")
        .map(|t| (t.name(), t))
        .collect();

    let mut report = ImportReport::default();
    let mut entries: Vec<LibraryCell> = Vec::new();
    for cell in library.groups_of("cell") {
        let name = cell.name();
        // Kept for clock trees or for adding delay: a buffer, and no
        // cell for logic
        let buffer = [
            (clock_buffers, CellFunction::ClkBuf, "clock"),
            (delay_buffers, CellFunction::DelayBuf, "delay"),
        ]
        .into_iter()
        .find(|(patterns, ..)| patterns.iter().any(|pattern| glob_matches(pattern, name)));
        if let Some((_, function, what)) = buffer {
            let buffers: Vec<View> = recognise(cell)
                .unwrap_or_default()
                .into_iter()
                .filter(|view| view.function == CellFunction::Buf)
                .collect();
            if buffers.is_empty() {
                report.skipped.push((
                    name.to_string(),
                    format!("named as a {what} buffer, but is no buffer"),
                ));
            }
            // A cell named for clocks that nothing else keeps from
            // logic is still a buffer for a heavy net (a library with
            // no cells of its own for clock trees has all its buffers
            // named for them)
            let free = function == CellFunction::ClkBuf
                && !exclude.iter().any(|pattern| glob_matches(pattern, name));
            for view in buffers {
                let mut entry = view.into_library_cell(cell, &units, &templates);
                entry.function = function.clone();
                entry.buffers_loads = free;
                entries.push(entry);
            }
            continue;
        }
        if kept
            .diodes
            .iter()
            .any(|pattern| glob_matches(pattern, name))
        {
            match diode(cell) {
                Ok(view) => entries.push(view.into_library_cell(cell, &units, &templates)),
                Err(reason) => report.skipped.push((
                    name.to_string(),
                    format!("named as an antenna diode, but {reason}"),
                )),
            }
            continue;
        }
        if exclude.iter().any(|pattern| glob_matches(pattern, name)) {
            report
                .skipped
                .push((name.to_string(), "excluded by the caller".to_string()));
            continue;
        }
        match recognise(cell) {
            Ok(views) => {
                for view in views {
                    entries.push(view.into_library_cell(cell, &units, &templates));
                }
            }
            Err(reason) => report.skipped.push((name.to_string(), reason)),
        }
    }

    // The mapper takes the first cell of a function when nothing else
    // separates them, so list the smallest first: the lowest drive
    // strength is the starting point, and sizing moves up from it.
    entries.sort_by(|a, b| {
        let area = |c: &LibraryCell| c.area.unwrap_or(f64::MAX);
        area(a)
            .total_cmp(&area(b))
            .then(a.drive_strength.cmp(&b.drive_strength))
            .then_with(|| a.name.cmp(&b.name))
    });

    let mut tech = TechLibrary::new(library.name());
    tech.max_transition_ps = library
        .number("default_max_transition")
        .map(|limit| limit * units.to_ps);
    measure_of(library, &mut tech);
    tech.reference_voltage = library.number("nom_voltage");
    tech.reference_temperature = library.number("nom_temperature");
    for entry in entries {
        report
            .imported
            .push((entry.name.clone(), entry.function.clone()));
        tech.add_cell(entry);
    }
    if !tech.has_function(&CellFunction::Inv) {
        return Err(LibertyImportError::Library(
            "no usable Inv cell: the mapper needs an inverter and a flip-flop".to_string(),
        ));
    }
    // A flip-flop without a reset, or one with a reset to hold off
    if !tech.has_function(&CellFunction::Dff) && !tech.has_function(&CellFunction::DffR) {
        return Err(LibertyImportError::Library(
            "no usable Dff cell: the mapper needs an inverter and a flip-flop".to_string(),
        ));
    }
    Ok((tech, report))
}

/// How a library measures its transition times: between which two
/// points of the swing, and stated as how much of that
fn measure_of(library: &Group, tech: &mut TechLibrary) {
    // A transition is measured between these two points of the swing
    let threshold = |which: &str| {
        ["rise", "fall"]
            .iter()
            .find_map(|edge| library.number(&format!("slew_{which}_threshold_pct_{edge}")))
            .map(|percent| percent / 100.0)
    };
    if let (Some(lower), Some(upper)) = (threshold("lower"), threshold("upper")) {
        if 0.0 < lower && lower < upper && upper < 1.0 {
            tech.slew_thresholds = Some((lower, upper));
        }
    }
    if let Some(derate) = library.number("slew_derate_from_library") {
        if 0.0 < derate && derate <= 1.0 {
            tech.slew_derate = Some(derate);
        }
    }
}

/// The pad cells of a pad library, for timing through them: every cell
/// with a pin that is a pad (`is_pad`) and one signal path, a buffer
/// from the bond pad to the core or from the core to the bond pad. A
/// pad library marks its cells `dont_use` (no logic is mapped onto a
/// pad) and has no inverter or flip-flop: neither stops it here. Pads
/// this cannot time (with a tristate or two-way pad pin) are in the
/// report's `skipped`, as are the library's other cells.
pub fn import_pad_library(
    library: &Group,
) -> Result<(TechLibrary, ImportReport), LibertyImportError> {
    if library.kind != "library" {
        return Err(LibertyImportError::Library(format!(
            "the top-level group is `{}`, not `library`",
            library.kind
        )));
    }
    let units = Units::of(library)?;
    let templates: IndexMap<&str, &Group> = library
        .groups_of("lu_table_template")
        .map(|t| (t.name(), t))
        .collect();
    let mut report = ImportReport::default();
    let mut tech = TechLibrary::new(library.name());
    tech.max_transition_ps = library
        .number("default_max_transition")
        .map(|limit| limit * units.to_ps);
    measure_of(library, &mut tech);
    for cell in library.groups_of("cell") {
        let name = cell.name();
        let has_pad = cell
            .groups_of("pin")
            .any(|pin| pin.simple("is_pad").is_some_and(|v| v != "false"));
        if !has_pad {
            report
                .skipped
                .push((name.to_string(), "has no pad pin".to_string()));
            continue;
        }
        match recognise_as(cell, true) {
            Ok(views) => {
                let buffers: Vec<View> = views
                    .into_iter()
                    .filter(|view| view.function == CellFunction::Buf)
                    .collect();
                if buffers.is_empty() {
                    report.skipped.push((
                        name.to_string(),
                        "is no buffer between its pad and the core".to_string(),
                    ));
                }
                for view in buffers {
                    let entry = view.into_library_cell(cell, &units, &templates);
                    report
                        .imported
                        .push((entry.name.clone(), entry.function.clone()));
                    tech.add_cell(entry);
                }
            }
            Err(reason) => report.skipped.push((name.to_string(), reason)),
        }
    }
    Ok((tech, report))
}

/// [`import_pad_library`] of a file
pub fn import_pad_library_file(
    path: &Path,
) -> Result<(TechLibrary, ImportReport), LibertyImportError> {
    let text = std::fs::read_to_string(path)
        .map_err(|e| LibertyImportError::Io(format!("{}: {e}", path.display())))?;
    import_pad_library(&parse_liberty(&text)?)
}

/// The library's time and capacitance units, as multipliers to the
/// picoseconds and femtofarads a [`TechLibrary`] is in
struct Units {
    to_ps: f64,
    to_ff: f64,
}

impl Units {
    fn of(library: &Group) -> Result<Self, LibertyImportError> {
        let bad = |what: &str, text: &str| {
            LibertyImportError::Library(format!("unrecognised {what} `{text}`"))
        };
        // Liberty's default time unit is 1ns
        let time = library.simple("time_unit").unwrap_or("1ns");
        let to_ps = scaled(
            time,
            &[
                ("ps", 1.0),
                ("ns", 1e3),
                ("us", 1e6),
                ("ms", 1e9),
                ("s", 1e12),
            ],
        )
        .ok_or_else(|| bad("time_unit", time))?;
        // and its default capacitance unit is 1pF
        let to_ff = match library.complex("capacitive_load_unit") {
            None => 1e3,
            Some(args) => {
                let joined = args.join("");
                scaled(&joined, &[("ff", 1.0), ("pf", 1e3), ("nf", 1e6)])
                    .ok_or_else(|| bad("capacitive_load_unit", &args.join(", ")))?
            }
        };
        Ok(Self { to_ps, to_ff })
    }
}

/// `"1ns"` with `[("ns", 1e3)]` is `1000.0`: the number times the unit
fn scaled(text: &str, units: &[(&str, f64)]) -> Option<f64> {
    let text = text.trim().to_ascii_lowercase();
    // Longest suffix first, so "ns" is not read as "s"
    let mut units: Vec<_> = units.to_vec();
    units.sort_by_key(|(suffix, _)| std::cmp::Reverse(suffix.len()));
    let (number, factor) = units
        .iter()
        .find_map(|(suffix, factor)| text.strip_suffix(suffix).map(|n| (n, *factor)))?;
    let number: f64 = if number.trim().is_empty() {
        1.0
    } else {
        number.trim().parse().ok()?
    };
    Some(number * factor)
}

/// One use the mapper can make of a Liberty cell
struct View {
    /// Library entry name: the cell's, or `cell:PIN` when the cell has more
    /// than one useful output
    entry: String,
    function: CellFunction,
    /// Data input pins, in the order a netlist cell of this function lists
    /// its inputs
    inputs: Vec<String>,
    /// Output pins, in the order a netlist cell lists its outputs
    outputs: Vec<String>,
    clock: Option<String>,
    reset: Option<String>,
    reset_active_low: bool,
}

/// The combinational functions the mapper instantiates, each a candidate
/// for a Liberty cell with as many inputs and outputs
const COMBINATIONAL: &[CellFunction] = &[
    CellFunction::Inv,
    CellFunction::Buf,
    CellFunction::Nand2,
    CellFunction::Nand3,
    CellFunction::Nand4,
    CellFunction::Nor2,
    CellFunction::Nor3,
    CellFunction::Nor4,
    CellFunction::And2,
    CellFunction::And3,
    CellFunction::And4,
    CellFunction::Or2,
    CellFunction::Or3,
    CellFunction::Or4,
    CellFunction::Xor2,
    CellFunction::Xnor2,
    CellFunction::AndNot,
    CellFunction::OrNot,
    CellFunction::Aoi21,
    CellFunction::Aoi22,
    CellFunction::Oai21,
    CellFunction::Oai22,
    CellFunction::Mux2,
    CellFunction::Mux4,
    CellFunction::HalfAdder,
    CellFunction::FullAdder,
];

/// Work out what a Liberty cell is, or say why the mapper cannot use it
/// A cell named as an antenna diode: its one pin, an input
fn diode(cell: &Group) -> Result<View, String> {
    let mut pins = cell.groups_of("pin");
    let (Some(pin), None) = (pins.next(), pins.next()) else {
        return Err("has not one pin".to_string());
    };
    if pin.simple("direction") != Some("input") {
        return Err(format!("its pin `{}` is no input", pin.name()));
    }
    if cell.groups_of("bus").next().is_some() || cell.groups_of("bundle").next().is_some() {
        return Err("has bus pins".to_string());
    }
    Ok(View {
        entry: cell.name().to_string(),
        function: CellFunction::Diode,
        inputs: vec![pin.name().to_string()],
        outputs: Vec::new(),
        clock: None,
        reset: None,
        reset_active_low: false,
    })
}

fn recognise(cell: &Group) -> Result<Vec<View>, String> {
    recognise_as(cell, false)
}

/// [`recognise`]; with `as_placed` a cell the library keeps logic from
/// being mapped onto (`dont_use`) is read all the same: it is in the
/// design because someone placed it there
fn recognise_as(cell: &Group, as_placed: bool) -> Result<Vec<View>, String> {
    let name = cell.name();
    if cell.group("statetable").is_some() {
        return Err("described by a state table".to_string());
    }
    if cell.simple("clock_gating_integrated_cell").is_some() {
        return Err("a clock-gating cell".to_string());
    }
    // Cells for power management compute ordinary functions (an isolation
    // cell is an AND) but exist for their electrical behaviour; logic must
    // not be mapped onto them
    for (attribute, what) in [
        ("is_isolation_cell", "an isolation cell"),
        ("is_level_shifter", "a level shifter"),
        ("always_on", "an always-on cell"),
        ("retention_cell", "a retention cell"),
        ("dont_use", "marked dont_use"),
    ] {
        if as_placed && attribute == "dont_use" {
            continue;
        }
        if cell.simple(attribute).is_some_and(|v| v != "false") {
            return Err(what.to_string());
        }
    }
    let mut inputs: Vec<&str> = Vec::new();
    let mut outputs: Vec<(&str, BoolExpr)> = Vec::new();
    for pin in cell.groups_of("pin") {
        match pin.simple("direction") {
            Some("input") => inputs.push(pin.name()),
            Some("output") => {
                if pin.simple("three_state").is_some() {
                    return Err("has a tristate output".to_string());
                }
                let function = pin
                    .simple("function")
                    .ok_or_else(|| format!("output `{}` has no function", pin.name()))?;
                let expr = BoolExpr::parse(function).map_err(|e: ExprError| e.to_string())?;
                outputs.push((pin.name(), expr));
            }
            Some(other) => return Err(format!("has an `{other}` pin")),
            None => return Err(format!("pin `{}` has no direction", pin.name())),
        }
    }
    if cell.groups_of("bus").next().is_some() || cell.groups_of("bundle").next().is_some() {
        return Err("has bus pins".to_string());
    }
    if outputs.is_empty() {
        return Err("has no outputs".to_string());
    }

    if let Some(ff) = cell.group("ff") {
        return recognise_flip_flop(name, ff, &inputs, &outputs).map(|v| vec![v]);
    }
    if let Some(latch) = cell.group("latch") {
        return recognise_latch(name, latch, &inputs, &outputs).map(|v| vec![v]);
    }

    // Tie cell: no inputs, each output a constant
    if inputs.is_empty() {
        let several = outputs.len() > 1;
        return outputs
            .iter()
            .map(|(pin, expr)| {
                let function = match expr {
                    BoolExpr::Const(true) => CellFunction::TieHigh,
                    BoolExpr::Const(false) => CellFunction::TieLow,
                    _ => {
                        return Err(format!(
                            "output `{pin}` of a cell with no inputs is not a constant"
                        ))
                    }
                };
                Ok(View {
                    entry: if several {
                        format!("{name}:{pin}")
                    } else {
                        name.to_string()
                    },
                    function,
                    inputs: Vec::new(),
                    outputs: vec![pin.to_string()],
                    clock: None,
                    reset: None,
                    reset_active_low: false,
                })
            })
            .collect();
    }

    if inputs.len() > 6 {
        return Err(format!(
            "{} inputs: more than the mapper's cells take",
            inputs.len()
        ));
    }
    for (pin, expr) in &outputs {
        if let Some(unknown) = expr
            .variables()
            .into_iter()
            .find(|v| !inputs.contains(&v.as_str()))
        {
            return Err(format!(
                "output `{pin}` reads `{unknown}`, which is not an input pin"
            ));
        }
    }
    for function in COMBINATIONAL {
        if let Some((ordered_inputs, ordered_outputs)) = match_function(function, &inputs, &outputs)
        {
            return Ok(vec![View {
                entry: name.to_string(),
                function: function.clone(),
                inputs: ordered_inputs,
                outputs: ordered_outputs,
                clock: None,
                reset: None,
                reset_active_low: false,
            }]);
        }
    }
    // Any other function of one output is a truth table over the cell's
    // pins in the order the library lists them
    let [(pin, expr)] = outputs.as_slice() else {
        return Err("has several outputs and is none of the adders".to_string());
    };
    let table = expr.truth_table(&inputs).map_err(|e| e.to_string())?;
    if let Some(unused) = (0..inputs.len()).find(|&k| !table_depends_on(table, inputs.len(), k)) {
        return Err(format!(
            "output `{pin}` does not depend on input `{}`",
            inputs[unused]
        ));
    }
    Ok(vec![View {
        entry: name.to_string(),
        function: CellFunction::Table {
            inputs: inputs.len() as u8,
            table,
        },
        inputs: inputs.iter().map(|i| i.to_string()).collect(),
        outputs: vec![pin.to_string()],
        clock: None,
        reset: None,
        reset_active_low: false,
    }])
}

/// Whether a truth table over `inputs` variables changes with variable `k`
fn table_depends_on(table: u64, inputs: usize, k: usize) -> bool {
    (0..1usize << inputs)
        .filter(|row| row & (1 << k) == 0)
        .any(|row| (table >> row) & 1 != (table >> (row | (1 << k))) & 1)
}

/// If the cell computes `function` under some ordering of its input and
/// output pins, that ordering
fn match_function(
    function: &CellFunction,
    inputs: &[&str],
    outputs: &[(&str, BoolExpr)],
) -> Option<(Vec<String>, Vec<String>)> {
    let primitive = cell_function_to_primitive(function);
    let rows = 1usize << inputs.len();
    // The function's own outputs, one truth table each, with input `k` of
    // the function as bit `k` of the row
    let mut reference: Vec<u64> = Vec::new();
    for row in 0..rows {
        let values: Vec<bool> = (0..inputs.len()).map(|k| (row >> k) & 1 == 1).collect();
        let result = evaluate_primitive(&primitive, &values);
        if row == 0 {
            reference = vec![0; result.len()];
        }
        for (table, bit) in reference.iter_mut().zip(result) {
            if bit {
                *table |= 1 << row;
            }
        }
    }
    let (function_inputs, function_outputs) = function.default_pins();
    if function_inputs.len() != inputs.len()
        || function_outputs.len() != outputs.len()
        || reference.len() != outputs.len()
    {
        return None;
    }

    let mut order: Vec<usize> = (0..inputs.len()).collect();
    loop {
        let ordered: Vec<&str> = order.iter().map(|&i| inputs[i]).collect();
        let tables: Vec<u64> = outputs
            .iter()
            .map(|(_, expr)| expr.truth_table(&ordered))
            .collect::<Result<_, _>>()
            .ok()?;
        // Each of the function's outputs must be one of the cell's
        let mut used = vec![false; outputs.len()];
        let picked: Option<Vec<usize>> = reference
            .iter()
            .map(|want| {
                let found = (0..outputs.len()).find(|&o| !used[o] && tables[o] == *want)?;
                used[found] = true;
                Some(found)
            })
            .collect();
        if let Some(picked) = picked {
            return Some((
                ordered.iter().map(|s| s.to_string()).collect(),
                picked.iter().map(|&o| outputs[o].0.to_string()).collect(),
            ));
        }
        if !next_permutation(&mut order) {
            return None;
        }
    }
}

/// Step `order` to the next permutation in lexicographic order; false once
/// it was the last
fn next_permutation(order: &mut [usize]) -> bool {
    let Some(pivot) = (1..order.len()).rev().find(|&i| order[i - 1] < order[i]) else {
        return false;
    };
    let swap = (pivot..order.len())
        .rev()
        .find(|&j| order[j] > order[pivot - 1])
        .expect("an element after the pivot is larger than the one before it");
    order.swap(pivot - 1, swap);
    order[pivot..].reverse();
    true
}

/// A pin, or its inverse: the only forms a clock or a reset may take
fn pin_or_inverse(expr: &BoolExpr) -> Option<(&str, bool)> {
    match expr {
        BoolExpr::Var(pin) => Some((pin, false)),
        BoolExpr::Not(inner) => match inner.as_ref() {
            BoolExpr::Var(pin) => Some((pin, true)),
            _ => None,
        },
        _ => None,
    }
}

/// The cell's one output, which must be the state variable itself
fn state_output<'a>(state: &Group, outputs: &'a [(&'a str, BoolExpr)]) -> Result<&'a str, String> {
    let variable = state.args.first().map(String::as_str).unwrap_or("IQ");
    match outputs {
        [(pin, BoolExpr::Var(read))] if read == variable => Ok(pin),
        [_] => Err("its output is not the stored value".to_string()),
        _ => Err("has more than one output".to_string()),
    }
}

/// The asynchronous clear of an `ff` or `latch` group: its pin and whether
/// it is active low. A preset has no counterpart in the mapper's cells.
fn clear_of(state: &Group) -> Result<Option<(String, bool)>, String> {
    if state.simple("preset").is_some() {
        return Err("has an asynchronous set".to_string());
    }
    let Some(clear) = state.simple("clear") else {
        return Ok(None);
    };
    let expr = BoolExpr::parse(clear).map_err(|e| e.to_string())?;
    let (pin, inverted) =
        pin_or_inverse(&expr).ok_or_else(|| format!("its clear `{clear}` is not a single pin"))?;
    Ok(Some((pin.to_string(), inverted)))
}

fn recognise_flip_flop(
    name: &str,
    ff: &Group,
    inputs: &[&str],
    outputs: &[(&str, BoolExpr)],
) -> Result<View, String> {
    let q = state_output(ff, outputs)?;
    let variable = ff.args.first().map(String::as_str).unwrap_or("IQ");

    let clocked_on = ff
        .simple("clocked_on")
        .ok_or("its ff group has no clocked_on")?;
    let clock_expr = BoolExpr::parse(clocked_on).map_err(|e| e.to_string())?;
    let clock = match pin_or_inverse(&clock_expr) {
        Some((pin, false)) => pin.to_string(),
        Some((_, true)) => return Err("clocked on the falling edge".to_string()),
        None => return Err(format!("its clock `{clocked_on}` is not a single pin")),
    };
    let clear = clear_of(ff)?;

    let next_state = ff
        .simple("next_state")
        .ok_or("its ff group has no next_state")?;
    let next = BoolExpr::parse(next_state).map_err(|e| e.to_string())?;
    let data: Vec<String> = next
        .variables()
        .into_iter()
        .filter(|v| v != variable)
        .collect();

    // Every input must be the clock, the reset or part of the next state:
    // a pin left over (a sleep or scan pin) is behaviour not modelled here
    let mut accounted: Vec<&str> = data.iter().map(String::as_str).collect();
    accounted.push(&clock);
    if let Some((pin, _)) = &clear {
        accounted.push(pin);
    }
    if let Some(extra) = inputs.iter().find(|pin| !accounted.contains(pin)) {
        return Err(format!("input `{extra}` is not its clock, reset or data"));
    }
    if let Some(missing) = accounted.iter().find(|pin| !inputs.contains(pin)) {
        return Err(format!("`{missing}` is not an input pin"));
    }

    let (data_pins, has_enable) = match data.as_slice() {
        [d] => {
            let table = next
                .truth_table(&[d.as_str(), variable])
                .map_err(|e| e.to_string())?;
            // next = d, whatever the stored value: rows are (d, iq)
            if table != 0b1010 {
                return Err(format!("its next state `{next_state}` is not its data pin"));
            }
            (vec![d.clone()], false)
        }
        [a, b] => {
            // next = e ? d : iq, with (d, e) either way round
            let enabled = |d: &str, e: &str| -> Result<bool, String> {
                let table = next
                    .truth_table(&[d, e, variable])
                    .map_err(|e| e.to_string())?;
                // rows are (d, e, iq): e=0 keeps iq, e=1 takes d
                Ok(table == 0b1011_1000)
            };
            if enabled(a, b)? {
                (vec![a.clone(), b.clone()], true)
            } else if enabled(b, a)? {
                (vec![b.clone(), a.clone()], true)
            } else {
                return Err(format!(
                    "its next state `{next_state}` is not a data pin with an enable"
                ));
            }
        }
        _ => {
            return Err(format!(
                "its next state `{next_state}` reads {} pins",
                data.len()
            ))
        }
    };

    let function = match (clear.is_some(), has_enable) {
        (false, false) => CellFunction::Dff,
        (true, false) => CellFunction::DffR,
        (false, true) => CellFunction::DffE,
        (true, true) => CellFunction::DffRE,
    };
    Ok(View {
        entry: name.to_string(),
        function,
        inputs: data_pins,
        outputs: vec![q.to_string()],
        clock: Some(clock),
        reset_active_low: clear.as_ref().is_some_and(|(_, low)| *low),
        reset: clear.map(|(pin, _)| pin),
    })
}

fn recognise_latch(
    name: &str,
    latch: &Group,
    inputs: &[&str],
    outputs: &[(&str, BoolExpr)],
) -> Result<View, String> {
    let q = state_output(latch, outputs)?;
    if clear_of(latch)?.is_some() {
        return Err("a latch with an asynchronous reset".to_string());
    }
    let single_pin = |attribute: &str| -> Result<String, String> {
        let text = latch
            .simple(attribute)
            .ok_or_else(|| format!("its latch group has no {attribute}"))?;
        let expr = BoolExpr::parse(text).map_err(|e| e.to_string())?;
        match pin_or_inverse(&expr) {
            Some((pin, false)) => Ok(pin.to_string()),
            Some((_, true)) => Err(format!("its {attribute} `{text}` is inverted")),
            None => Err(format!("its {attribute} `{text}` is not a single pin")),
        }
    };
    let enable = single_pin("enable")?;
    let data = single_pin("data_in")?;
    if let Some(extra) = inputs.iter().find(|pin| **pin != enable && **pin != data) {
        return Err(format!("input `{extra}` is not its gate or data"));
    }
    Ok(View {
        entry: name.to_string(),
        function: CellFunction::Latch,
        // A latch cell lists [en, d] and has no clock
        inputs: vec![enable, data],
        outputs: vec![q.to_string()],
        clock: None,
        reset: None,
        reset_active_low: false,
    })
}

impl View {
    fn into_library_cell(
        self,
        cell: &Group,
        units: &Units,
        templates: &IndexMap<&str, &Group>,
    ) -> LibraryCell {
        let physical = cell.name();
        // A PDK publishes no failure rates; safety analysis needs them from
        // elsewhere
        let mut entry = LibraryCell::new_comb(&self.entry, self.function.clone(), 0.0);
        entry.area = cell.number("area");
        entry.drive_strength = drive_strength(physical);

        let pin = |name: &str| cell.groups_of("pin").find(|p| p.name() == name);
        let all_inputs = self
            .inputs
            .iter()
            .chain(self.clock.iter())
            .chain(self.reset.iter());
        entry.input_capacitance_ff = all_inputs
            .filter_map(|name| pin(name)?.number("capacitance"))
            .map(|c| c * units.to_ff)
            .reduce(f64::max)
            .map(|c| c.round().max(1.0) as u32);

        // Delay arcs to each output, from every pin they are measured from
        let mut arcs = IndexMap::new();
        for output in &self.outputs {
            let Some(output_pin) = pin(output) else {
                continue;
            };
            let mut by_source: IndexMap<String, Vec<&Group>> = IndexMap::new();
            for timing in output_pin.groups_of("timing") {
                let delay_arc = matches!(
                    timing.simple("timing_type"),
                    None | Some("combinational" | "rising_edge" | "falling_edge")
                );
                if let (true, Some(source)) = (delay_arc, timing.simple("related_pin")) {
                    by_source
                        .entry(source.to_string())
                        .or_default()
                        .push(timing);
                }
            }
            for (source, timings) in by_source {
                if let Some(arc) = fit_arc(&timings, units, templates) {
                    arcs.insert(format!("{source}->{output}"), arc);
                }
            }
        }
        if let (Some(clock), Some(q)) = (&self.clock, self.outputs.first()) {
            entry.clk_to_q_ps = arcs
                .get(&format!("{clock}->{q}"))
                .map(|arc: &TimingArc| arc.rise_base_ps.max(arc.fall_base_ps));
            let constraint = |kind: &str| -> Option<u32> {
                self.inputs
                    .iter()
                    .filter_map(|data| pin(data))
                    .flat_map(|p| p.groups_of("timing"))
                    .filter(|t| {
                        t.simple("timing_type")
                            .is_some_and(|ty| ty.starts_with(kind))
                            && t.simple("related_pin") == Some(clock.as_str())
                    })
                    .flat_map(|t| t.groups.iter())
                    .filter(|table| table.kind.ends_with("_constraint"))
                    .filter_map(mid_table_value)
                    .map(|v| v * units.to_ps)
                    .reduce(f64::max)
                    // A negative hold time is no constraint
                    .map(|ps| ps.max(0.0).round() as u32)
            };
            entry.setup_ps = constraint("setup_");
            entry.hold_ps = constraint("hold_");
        }
        // What the output drives: the slowest transition of any arc, as a
        // line in the load, and the library's limit on the load
        let mut drive = CellDrive::default();
        for name in self.inputs.iter().chain(&self.clock).chain(&self.reset) {
            let Some(input) = pin(name) else {
                continue;
            };
            if let Some(capacitance) = input.number("capacitance") {
                // Where the library gives a range, its top: the limits
                // on a net's load and transition are checked with it
                let most = ["rise_capacitance_range", "fall_capacitance_range"]
                    .into_iter()
                    .filter_map(|range| input.complex(range))
                    .flatten()
                    .filter_map(|end| end.trim().parse::<f64>().ok())
                    .fold(capacitance, f64::max);
                drive
                    .pin_capacitance_ff
                    .insert(name.clone(), most * units.to_ff);
            }
        }
        let mut characterized = false;
        for output in &self.outputs {
            let Some(output_pin) = pin(output) else {
                continue;
            };
            if let Some(limit) = output_pin.number("max_capacitance") {
                let limit = limit * units.to_ff;
                drive.max_capacitance_ff = Some(
                    drive
                        .max_capacitance_ff
                        .map_or(limit, |l: f64| l.min(limit)),
                );
                characterized = true;
            }
            for timing in output_pin.groups_of("timing") {
                for kind in ["rise_transition", "fall_transition"] {
                    let fit = timing.group(kind).and_then(|table| {
                        fit_delay_table(table, templates.get(table.name()).copied(), units)
                    });
                    if let Some((base, slope)) = fit {
                        // The slower at a typical load decides
                        if base + 10.0 * slope > drive.slew_base_ps + 10.0 * drive.slew_ps_per_ff {
                            (drive.slew_base_ps, drive.slew_ps_per_ff) = (base, slope);
                        }
                        characterized = true;
                    }
                }
            }
        }
        // A diode drives nothing; its pin is a load like any other
        if characterized || self.function == CellFunction::Diode {
            entry.drive = Some(drive);
        }

        // The tables themselves, for timing analysis
        let mut tables = CellTables::default();
        for output in &self.outputs {
            let Some(output_pin) = pin(output) else {
                continue;
            };
            for timing in output_pin.groups_of("timing") {
                let clock_rising = match timing.simple("timing_type") {
                    // An asynchronous set or clear moves the output as an
                    // input of a gate does
                    None | Some("combinational" | "clear" | "preset") => None,
                    Some("rising_edge") => Some(true),
                    Some("falling_edge") => Some(false),
                    // Three-state enables
                    Some(_) => continue,
                };
                let Some(from) = timing.simple("related_pin") else {
                    continue;
                };
                let table = |kind: &str| {
                    let table = timing.group(kind)?;
                    lookup_table(table, templates.get(table.name()).copied(), units)
                };
                let arc = DelayArc {
                    from: from.to_string(),
                    to: output.clone(),
                    sense: match timing.simple("timing_sense") {
                        Some("positive_unate") => ArcSense::Same,
                        Some("negative_unate") => ArcSense::Inverted,
                        _ => ArcSense::Either,
                    },
                    clock_rising,
                    when: timing.simple("when").map(str::to_string),
                    cell_rise: table("cell_rise"),
                    cell_fall: table("cell_fall"),
                    rise_transition: table("rise_transition"),
                    fall_transition: table("fall_transition"),
                };
                if arc.cell_rise.is_some() || arc.cell_fall.is_some() {
                    tables.delays.push(arc);
                }
            }
        }
        for name in self.inputs.iter().chain(&self.clock).chain(&self.reset) {
            let Some(input) = pin(name) else {
                continue;
            };
            let Some(both) = input.number("capacitance") else {
                continue;
            };
            let edge = |attribute: &str| input.number(attribute).unwrap_or(both) * units.to_ff;
            let (rise, fall) = (edge("rise_capacitance"), edge("fall_capacitance"));
            tables.pin_capacitance_ff.insert(name.clone(), (rise, fall));
            if let Some(limit) = input.number("max_transition") {
                tables
                    .pin_max_transition_ps
                    .insert(name.clone(), limit * units.to_ps);
            }
            let range = |attribute: &str| -> Option<(f64, f64)> {
                let ends: Vec<f64> = input
                    .complex(attribute)?
                    .iter()
                    .filter_map(|end| end.trim().parse().ok())
                    .collect();
                match ends[..] {
                    [least, most] if least <= most => {
                        Some((least * units.to_ff, most * units.to_ff))
                    }
                    _ => None,
                }
            };
            let (rises, falls) = (
                range("rise_capacitance_range"),
                range("fall_capacitance_range"),
            );
            if rises.is_some() || falls.is_some() {
                tables.pin_capacitance_range_ff.insert(
                    name.clone(),
                    [rises.unwrap_or((rise, rise)), falls.unwrap_or((fall, fall))],
                );
            }
        }
        if let Some(clock) = &self.clock {
            for data in self.inputs.iter().chain(&self.reset) {
                let Some(data_pin) = pin(data) else {
                    continue;
                };
                for timing in data_pin.groups_of("timing") {
                    if timing.simple("related_pin") != Some(clock.as_str()) {
                        continue;
                    }
                    let (kind, clock_rising) = match timing.simple("timing_type") {
                        Some("setup_rising") => (CheckKind::Setup, true),
                        Some("setup_falling") => (CheckKind::Setup, false),
                        Some("hold_rising") => (CheckKind::Hold, true),
                        Some("hold_falling") => (CheckKind::Hold, false),
                        Some("recovery_rising") => (CheckKind::Recovery, true),
                        Some("recovery_falling") => (CheckKind::Recovery, false),
                        Some("removal_rising") => (CheckKind::Removal, true),
                        Some("removal_falling") => (CheckKind::Removal, false),
                        _ => continue,
                    };
                    let table = |kind: &str| {
                        let table = timing.group(kind)?;
                        lookup_table(table, templates.get(table.name()).copied(), units)
                    };
                    let check = CheckArc {
                        pin: data.clone(),
                        clock: clock.clone(),
                        kind,
                        clock_rising,
                        rise_constraint: table("rise_constraint"),
                        fall_constraint: table("fall_constraint"),
                    };
                    if check.rise_constraint.is_some() || check.fall_constraint.is_some() {
                        tables.checks.push(check);
                    }
                }
            }
        }
        // A diode has neither a delay nor a check, and is a load all the
        // same: its pin's capacitance by edge, and its range
        if !tables.delays.is_empty()
            || !tables.checks.is_empty()
            || self.function == CellFunction::Diode
        {
            entry.tables = Some(tables);
        }

        if !arcs.is_empty() {
            entry.timing = Some(CellTiming {
                arcs,
                corners: IndexMap::new(),
            });
        }

        entry.inputs = self.inputs;
        entry.outputs = self.outputs;
        entry.pins = Some(CellPins {
            physical_cell: (self.entry != physical).then(|| physical.to_string()),
            clock: self.clock,
            reset: self.reset,
            reset_active_low: self.reset_active_low,
        });
        entry
    }
}

/// `sky130_fd_sc_hd__nand2_4` drives four times `..._1`: the number a
/// cell's name ends in, by the convention every open PDK follows
fn drive_strength(name: &str) -> u8 {
    name.rsplit('_')
        .next()
        .and_then(|suffix| suffix.parse::<u32>().ok())
        .map(|n| n.clamp(1, u8::MAX as u32) as u8)
        .unwrap_or(1)
}

/// The numbers of a table's `index_N` or of one row of its `values`
fn numbers(text: &str) -> Vec<f64> {
    text.split(',')
        .filter_map(|n| n.trim().parse().ok())
        .collect()
}

/// A delay or constraint table: its two axes and its rows
struct Table {
    index_1: Vec<f64>,
    index_2: Vec<f64>,
    /// `rows[i][j]` is the value at `index_1[i]`, `index_2[j]`
    rows: Vec<Vec<f64>>,
}

impl Table {
    fn read(table: &Group, template: Option<&Group>) -> Option<Self> {
        let index = |name: &str| -> Vec<f64> {
            table
                .complex(name)
                .or_else(|| template.and_then(|t| t.complex(name)))
                .map(|args| numbers(&args.join(",")))
                .unwrap_or_default()
        };
        let index_1 = index("index_1");
        let index_2 = index("index_2");
        let flat: Vec<f64> = table
            .complex("values")?
            .iter()
            .flat_map(|row| numbers(row))
            .collect();
        let width = index_2.len().max(1);
        if flat.is_empty() || flat.len() != index_1.len().max(1) * width {
            return None;
        }
        Some(Self {
            index_1,
            index_2,
            rows: flat.chunks(width).map(<[f64]>::to_vec).collect(),
        })
    }
}

/// A Liberty table in picoseconds, its first variable the transition at
/// the arc's input (or the clock's transition for a check) in
/// picoseconds, its second the output's load in femtofarads (or the data
/// pin's transition in picoseconds). The template says which index is
/// which; without one the usual order is assumed, and a table of one
/// variable is taken to be over the first.
fn lookup_table(table: &Group, template: Option<&Group>, units: &Units) -> Option<LookupTable> {
    let read = Table::read(table, template)?;
    let variable = |n: &str| template.and_then(|t| t.simple(n));
    let unit = |name: Option<&str>| match name {
        Some("total_output_net_capacitance") => units.to_ff,
        _ => units.to_ps,
    };
    let is_second = |name: Option<&str>| {
        matches!(
            name,
            Some("total_output_net_capacitance" | "constrained_pin_transition")
        )
    };
    let (first, second) = (variable("variable_1"), variable("variable_2"));
    let scale = |axis: &[f64], name: Option<&str>| -> Vec<f64> {
        axis.iter().map(|v| v * unit(name)).collect()
    };
    let values = |rows: &[Vec<f64>]| -> Vec<Vec<f64>> {
        rows.iter()
            .map(|row| row.iter().map(|v| v * units.to_ps).collect())
            .collect()
    };
    // Turned so the transition is the first variable
    let swapped = is_second(first) && !is_second(second);
    let rising = |axis: &[f64]| axis.windows(2).all(|pair| pair[0] < pair[1]);
    let table = if swapped {
        let columns = read.rows.first().map_or(0, Vec::len);
        let turned: Vec<Vec<f64>> = (0..columns)
            .map(|j| read.rows.iter().map(|row| row[j]).collect())
            .collect();
        LookupTable {
            slew_ps: scale(&read.index_2, second),
            other: scale(&read.index_1, first),
            values_ps: values(&turned),
        }
    } else {
        LookupTable {
            slew_ps: scale(&read.index_1, first),
            other: scale(&read.index_2, second),
            values_ps: values(&read.rows),
        }
    };
    (rising(&table.slew_ps) && rising(&table.other)).then_some(table)
}

/// The value at the middle of a constraint table: a mid-range slew on both
/// the clock and the data pin
fn mid_table_value(table: &Group) -> Option<f64> {
    let table = Table::read(table, None)?;
    let row = table.rows.get(table.rows.len() / 2)?;
    row.get(row.len() / 2).copied()
}

/// Reduce the delay tables of one pin-to-pin arc to a delay linear in the
/// load. Several timing groups (one per state of the other inputs) are
/// covered by the slowest.
fn fit_arc(
    timings: &[&Group],
    units: &Units,
    templates: &IndexMap<&str, &Group>,
) -> Option<TimingArc> {
    let fit_edge = |kind: &str| -> Option<(f64, f64)> {
        timings
            .iter()
            .filter_map(|timing| {
                let table = timing.group(kind)?;
                let template = templates.get(table.name()).copied();
                fit_delay_table(table, template, units)
            })
            // The slowest at a typical load decides
            .max_by(|a, b| (a.0 + 10.0 * a.1).total_cmp(&(b.0 + 10.0 * b.1)))
    };
    let rise = fit_edge("cell_rise");
    let fall = fit_edge("cell_fall");
    let (rise, fall) = match (rise, fall) {
        (Some(r), Some(f)) => (r, f),
        // An output that only ever moves one way through this arc
        (Some(only), None) | (None, Some(only)) => (only, only),
        (None, None) => return None,
    };
    Some(TimingArc {
        rise_base_ps: rise.0.max(0.0).round() as u32,
        rise_slope_ps_per_ff: rise.1,
        fall_base_ps: fall.0.max(0.0).round() as u32,
        fall_slope_ps_per_ff: fall.1,
    })
}

/// Least-squares line through a delay table's values against load, at the
/// table's middle input slew: `(delay at no load in ps, ps per fF)`
fn fit_delay_table(table: &Group, template: Option<&Group>, units: &Units) -> Option<(f64, f64)> {
    let read = Table::read(table, template)?;
    // Which axis is the load is the template's to say; the usual layout
    // (slew, then load) is assumed without one
    let variable = |n: &str| template.and_then(|t| t.simple(n));
    let load_is_first = variable("variable_1") == Some("total_output_net_capacitance");
    let points: Vec<(f64, f64)> = if load_is_first {
        let column = read.index_2.len() / 2;
        read.index_1
            .iter()
            .zip(&read.rows)
            .map(|(load, row)| (*load, row.get(column).copied().unwrap_or(0.0)))
            .collect()
    } else {
        let row = read.rows.get(read.index_1.len() / 2)?;
        read.index_2
            .iter()
            .copied()
            .zip(row.iter().copied())
            .collect()
    };
    if points.is_empty() {
        // A table with no load axis is a single delay
        let only = read.rows.first()?.first()?;
        return Some((only * units.to_ps, 0.0));
    }
    let points: Vec<(f64, f64)> = points
        .into_iter()
        .map(|(load, delay)| (load * units.to_ff, delay * units.to_ps))
        .collect();
    let n = points.len() as f64;
    let mean_x = points.iter().map(|p| p.0).sum::<f64>() / n;
    let mean_y = points.iter().map(|p| p.1).sum::<f64>() / n;
    let spread: f64 = points.iter().map(|p| (p.0 - mean_x).powi(2)).sum();
    if spread == 0.0 {
        return Some((mean_y, 0.0));
    }
    let slope = points
        .iter()
        .map(|p| (p.0 - mean_x) * (p.1 - mean_y))
        .sum::<f64>()
        / spread;
    Some((mean_y - slope * mean_x, slope))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A small library in the style of sky130_fd_sc_hd: the same pin
    /// names, function strings and table layout
    const LIBRARY: &str = r#"
    library ("demo_tt") {
        time_unit : "1ns";
        capacitive_load_unit(1.0, "pf");
        nom_voltage : 1.8;
        nom_temperature : 25.0;
        lu_table_template ("del_1_3_3") {
            variable_1 : "input_net_transition";
            variable_2 : "total_output_net_capacitance";
            index_1("1, 2, 3");
            index_2("1, 2, 3");
        }
        cell ("demo__inv_1") {
            area : 3.75;
            pg_pin ("VPWR") { pg_type : "primary_power"; }
            pin ("A") { direction : "input"; capacitance : 0.0023; }
            pin ("Y") {
                direction : "output";
                function : "!A";
                timing () {
                    related_pin : "A";
                    timing_sense : "negative_unate";
                    cell_rise ("del_1_3_3") {
                        index_1("0.01, 0.1, 1.0");
                        index_2("0.001, 0.011, 0.021");
                        values("0.02, 0.06, 0.10", "0.05, 0.10, 0.15", "0.2, 0.3, 0.4");
                    }
                    cell_fall ("del_1_3_3") {
                        index_1("0.01, 0.1, 1.0");
                        index_2("0.001, 0.011, 0.021");
                        values("0.02, 0.05, 0.08", "0.04, 0.07, 0.10", "0.2, 0.3, 0.4");
                    }
                }
            }
        }
        cell ("demo__inv_2") {
            area : 5.0;
            pin ("A") { direction : "input"; capacitance : 0.0045; }
            pin ("Y") { direction : "output"; function : "!A"; }
        }
        cell ("demo__a21oi_1") {
            area : 5.0;
            pin ("A1") { direction : "input"; }
            pin ("A2") { direction : "input"; }
            pin ("B1") { direction : "input"; }
            pin ("Y") { direction : "output"; function : "(!A1&!B1) | (!A2&!B1)"; }
        }
        cell ("demo__mux2_1") {
            area : 11.26;
            pin ("A0") { direction : "input"; }
            pin ("A1") { direction : "input"; }
            pin ("S") { direction : "input"; }
            pin ("X") { direction : "output"; function : "(A0&!S) | (A1&S)"; }
        }
        cell ("demo__a21o_1") {
            area : 8.76;
            pin ("A1") { direction : "input"; }
            pin ("A2") { direction : "input"; }
            pin ("B1") { direction : "input"; }
            pin ("X") { direction : "output"; function : "(A1&A2) | B1"; }
        }
        cell ("demo__lazy_1") {
            area : 5.0;
            pin ("A") { direction : "input"; }
            pin ("B") { direction : "input"; }
            pin ("X") { direction : "output"; function : "(A&B) | (A&!B)"; }
        }
        cell ("demo__and2b_1") {
            area : 7.5;
            pin ("A_N") { direction : "input"; }
            pin ("B") { direction : "input"; }
            pin ("X") { direction : "output"; function : "(!A_N&B)"; }
        }
        cell ("demo__ha_1") {
            area : 12.5;
            pin ("A") { direction : "input"; }
            pin ("B") { direction : "input"; }
            pin ("COUT") { direction : "output"; function : "(A&B)"; }
            pin ("SUM") { direction : "output"; function : "(A&!B) | (!A&B)"; }
        }
        cell ("demo__conb_1") {
            area : 3.75;
            pin ("HI") { direction : "output"; function : "1"; }
            pin ("LO") { direction : "output"; function : "0"; }
        }
        cell ("demo__dfxtp_1") {
            area : 20.0;
            ff ("IQ","IQ_N") { clocked_on : "CLK"; next_state : "D"; }
            pin ("CLK") { direction : "input"; clock : "true"; capacitance : 0.0018; }
            pin ("D") {
                direction : "input";
                capacitance : 0.0017;
                timing () {
                    related_pin : "CLK";
                    timing_type : "setup_rising";
                    rise_constraint ("vio") {
                        index_1("0.01, 0.5, 1.5");
                        index_2("0.01, 0.5, 1.5");
                        values("0.05, 0.1, 0.2", "0.06, 0.12, 0.2", "0.1, 0.2, 0.3");
                    }
                }
                timing () {
                    related_pin : "CLK";
                    timing_type : "hold_rising";
                    rise_constraint ("vio") {
                        index_1("0.01, 0.5, 1.5");
                        index_2("0.01, 0.5, 1.5");
                        values("-0.03, -0.05, -0.1", "-0.03, -0.04, -0.1", "0.0, -0.1, -0.2");
                    }
                }
            }
            pin ("Q") {
                direction : "output";
                function : "IQ";
                timing () {
                    related_pin : "CLK";
                    timing_type : "rising_edge";
                    cell_rise ("del_1_3_3") {
                        index_1("0.01, 0.1, 1.0");
                        index_2("0.001, 0.011, 0.021");
                        values("0.3, 0.34, 0.38", "0.31, 0.35, 0.39", "0.4, 0.5, 0.6");
                    }
                }
            }
        }
        cell ("demo__dfrtp_1") {
            area : 25.0;
            ff ("IQ","IQ_N") { clear : "!RESET_B"; clocked_on : "CLK"; next_state : "D"; }
            pin ("CLK") { direction : "input"; clock : "true"; }
            pin ("D") { direction : "input"; }
            pin ("RESET_B") { direction : "input"; }
            pin ("Q") { direction : "output"; function : "IQ"; }
        }
        cell ("demo__edfxtp_1") {
            area : 30.0;
            ff ("IQ","IQ_N") { clocked_on : "CLK"; next_state : "(D&DE) | (IQ&!DE)"; }
            pin ("CLK") { direction : "input"; clock : "true"; }
            pin ("D") { direction : "input"; }
            pin ("DE") { direction : "input"; }
            pin ("Q") { direction : "output"; function : "IQ"; }
        }
        cell ("demo__dlxtp_1") {
            area : 15.0;
            latch ("IQ","IQ_N") { data_in : "D"; enable : "GATE"; }
            pin ("D") { direction : "input"; }
            pin ("GATE") { direction : "input"; clock : "true"; }
            pin ("Q") { direction : "output"; function : "IQ"; }
        }
        cell ("demo__sdfxtp_1") {
            area : 27.0;
            ff ("IQ","IQ_N") { clocked_on : "CLK"; next_state : "(D&!SCE) | (SCD&SCE)"; }
            pin ("CLK") { direction : "input"; clock : "true"; }
            pin ("D") { direction : "input"; }
            pin ("SCD") { direction : "input"; }
            pin ("SCE") { direction : "input"; }
            pin ("Q") { direction : "output"; function : "IQ"; }
        }
        cell ("demo__dfstp_1") {
            area : 26.0;
            ff ("IQ","IQ_N") { clocked_on : "CLK"; next_state : "D"; preset : "!SET_B"; }
            pin ("CLK") { direction : "input"; clock : "true"; }
            pin ("D") { direction : "input"; }
            pin ("SET_B") { direction : "input"; }
            pin ("Q") { direction : "output"; function : "IQ"; }
        }
        cell ("demo__ebufn_1") {
            area : 8.0;
            pin ("A") { direction : "input"; }
            pin ("TE_B") { direction : "input"; }
            pin ("Z") { direction : "output"; function : "A"; three_state : "TE_B"; }
        }
        cell ("demo__decap_3") { area : 3.75; }
        cell ("demo__inputiso0p_1") {
            area : 6.0;
            is_isolation_cell : "true";
            pin ("A") { direction : "input"; }
            pin ("SLEEP") { direction : "input"; }
            pin ("X") { direction : "output"; function : "(A&!SLEEP)"; }
        }
    }"#;

    fn import(exclude: &[&str]) -> (TechLibrary, ImportReport) {
        let exclude: Vec<String> = exclude.iter().map(|s| s.to_string()).collect();
        import_liberty(&parse_liberty(LIBRARY).unwrap(), &exclude).unwrap()
    }

    #[test]
    fn recognises_gates_and_orders_their_pins_as_the_mapper_lists_them() {
        let (lib, _) = import(&[]);
        let cell = |name: &str| lib.get_cell(name).unwrap();

        let aoi = cell("demo__a21oi_1");
        assert_eq!(aoi.function, CellFunction::Aoi21);
        // Aoi21 is ~((a & b) | c): the AND pair first, either way round
        assert_eq!(aoi.inputs[2], "B1");
        assert!(aoi.inputs[..2].iter().any(|i: &String| i == "A1"));
        assert_eq!(aoi.outputs, ["Y"]);

        let mux = cell("demo__mux2_1");
        assert_eq!(mux.function, CellFunction::Mux2);
        assert_eq!(mux.inputs, ["S", "A0", "A1"]);
        assert_eq!(mux.outputs, ["X"]);

        // a & ~b, with the cell's inverted pin as b
        let andnot = cell("demo__and2b_1");
        assert_eq!(andnot.function, CellFunction::AndNot);
        assert_eq!(andnot.inputs, ["B", "A_N"]);

        // A half adder lists [sum, carry], whatever order the cell does
        let ha = cell("demo__ha_1");
        assert_eq!(ha.function, CellFunction::HalfAdder);
        assert_eq!(ha.outputs, ["SUM", "COUT"]);
    }

    #[test]
    fn any_other_single_output_cell_is_a_truth_table_over_its_pins() {
        let (lib, _) = import(&[]);
        let cell = lib.get_cell("demo__a21o_1").unwrap();
        // Row bits: A1, A2, B1. (A1 & A2) | B1 holds at rows 3..=7.
        assert_eq!(
            cell.function,
            CellFunction::Table {
                inputs: 3,
                table: 0b1111_1000
            }
        );
        assert_eq!(cell.inputs, ["A1", "A2", "B1"]);
        assert_eq!(cell.outputs, ["X"]);
        assert_eq!(cell.area, Some(8.76));

        // The simulator's primitive computes the same function
        let primitive = cell_function_to_primitive(&cell.function);
        for row in 0..8usize {
            let pins: Vec<bool> = (0..3).map(|k| (row >> k) & 1 == 1).collect();
            let want = (pins[0] && pins[1]) || pins[2];
            assert_eq!(evaluate_primitive(&primitive, &pins), [want], "row {row}");
        }
    }

    #[test]
    fn a_cell_with_two_constant_outputs_is_both_tie_cells() {
        let (lib, _) = import(&[]);
        let high = lib.find_best_cell(&CellFunction::TieHigh).unwrap();
        assert_eq!(high.name, "demo__conb_1:HI");
        assert_eq!(high.physical_name(), "demo__conb_1");
        assert_eq!(high.outputs, ["HI"]);
        let low = lib.find_best_cell(&CellFunction::TieLow).unwrap();
        assert_eq!(low.physical_name(), "demo__conb_1");
        assert_eq!(low.outputs, ["LO"]);
    }

    #[test]
    fn recognises_flip_flops_and_the_latch() {
        let (lib, _) = import(&[]);
        let cell = |name: &str| lib.get_cell(name).unwrap();

        let dff = cell("demo__dfxtp_1");
        assert_eq!(dff.function, CellFunction::Dff);
        assert_eq!(dff.inputs, ["D"]);
        assert_eq!(dff.outputs, ["Q"]);
        let pins = dff.pins.as_ref().unwrap();
        assert_eq!(pins.clock.as_deref(), Some("CLK"));
        assert_eq!(pins.reset, None);

        let dffr = cell("demo__dfrtp_1");
        assert_eq!(dffr.function, CellFunction::DffR);
        let pins = dffr.pins.as_ref().unwrap();
        assert_eq!(pins.reset.as_deref(), Some("RESET_B"));
        assert!(pins.reset_active_low);

        let dffe = cell("demo__edfxtp_1");
        assert_eq!(dffe.function, CellFunction::DffE);
        assert_eq!(dffe.inputs, ["D", "DE"]);

        let latch = cell("demo__dlxtp_1");
        assert_eq!(latch.function, CellFunction::Latch);
        assert_eq!(latch.inputs, ["GATE", "D"]);
        assert_eq!(latch.pins.as_ref().unwrap().clock, None);
    }

    #[test]
    fn says_why_each_unusable_cell_was_left_out() {
        let (lib, report) = import(&["*inv_2"]);
        let reason = |name: &str| {
            report
                .skipped
                .iter()
                .find(|(cell, _)| cell == name)
                .map(|(_, reason)| reason.as_str())
                .unwrap_or_else(|| panic!("{name} was not skipped"))
        };
        assert!(reason("demo__sdfxtp_1").contains("next state"));
        assert!(reason("demo__dfstp_1").contains("asynchronous set"));
        assert!(reason("demo__ebufn_1").contains("tristate"));
        assert!(reason("demo__decap_3").contains("no outputs"));
        assert!(reason("demo__inputiso0p_1").contains("isolation"));
        assert!(reason("demo__inv_2").contains("excluded"));
        assert!(lib.get_cell("demo__inv_2").is_none());
        assert!(reason("demo__lazy_1").contains("does not depend on input `B`"));
        assert_eq!(report.imported.len() + report.skipped.len(), 19);
    }

    #[test]
    fn the_smallest_cell_of_a_function_comes_first() {
        let (lib, _) = import(&[]);
        let inverters = lib.find_cells_by_function(&CellFunction::Inv);
        assert_eq!(inverters[0].name, "demo__inv_1");
        assert_eq!(inverters[1].name, "demo__inv_2");
        assert_eq!(inverters[1].drive_strength, 2);
    }

    #[test]
    fn fits_delay_to_load_in_picoseconds_and_femtofarads() {
        let (lib, _) = import(&[]);
        let inv = lib.get_cell("demo__inv_1").unwrap();
        assert_eq!(inv.area, Some(3.75));
        // 0.0023 pF
        assert_eq!(inv.input_capacitance_ff, Some(2));
        let arc = &inv.timing.as_ref().unwrap().arcs["A->Y"];
        // Middle slew row: 0.05, 0.10, 0.15 ns at 1, 11, 21 fF
        assert_eq!(arc.rise_base_ps, 45);
        assert!((arc.rise_slope_ps_per_ff - 5.0).abs() < 1e-6);
        // 0.04, 0.07, 0.10 ns
        assert_eq!(arc.fall_base_ps, 37);
        assert!((arc.fall_slope_ps_per_ff - 3.0).abs() < 1e-6);

        let dff = lib.get_cell("demo__dfxtp_1").unwrap();
        // 0.31 ns at 1 fF, 4 ps per fF
        assert_eq!(dff.clk_to_q_ps, Some(306));
        // Middle of the setup table
        assert_eq!(dff.setup_ps, Some(120));
        // A negative hold time is no constraint
        assert_eq!(dff.hold_ps, Some(0));
    }

    #[test]
    fn keeps_the_tables_timing_analysis_reads() {
        let (lib, _) = import(&[]);
        let inv = lib.get_cell("demo__inv_1").unwrap();
        let tables = inv.tables.as_ref().expect("the inverter has tables");
        assert!(tables.checks.is_empty());
        assert_eq!(tables.delays.len(), 1);
        let arc = &tables.delays[0];
        assert_eq!((arc.from.as_str(), arc.to.as_str()), ("A", "Y"));
        assert_eq!(arc.sense, ArcSense::Inverted);
        assert_eq!(arc.clock_rising, None);
        assert_eq!(arc.when, None);
        assert!(arc.rise_transition.is_none() && arc.fall_transition.is_none());

        // Nanoseconds and picofarads become picoseconds and femtofarads
        let rise = arc.cell_rise.as_ref().unwrap();
        assert_eq!(rise.slew_ps, [10.0, 100.0, 1000.0]);
        let close = |a: f64, b: f64| (a - b).abs() < 1e-9 * b.abs().max(1.0);
        assert!(rise
            .other
            .iter()
            .zip([1.0, 11.0, 21.0])
            .all(|(a, b)| close(*a, b)));
        assert!(close(rise.values_ps[1][2], 150.0));
        // At a point, between points along each axis, and between four
        assert!(close(rise.at(100.0, 11.0), 100.0));
        assert!(close(rise.at(100.0, 16.0), 125.0));
        assert!(close(rise.at(55.0, 11.0), 80.0));
        assert!(close(
            rise.at(55.0, 6.0),
            (20.0 + 60.0 + 50.0 + 100.0) / 4.0
        ));
        // Beyond the table, on the line through its last two points
        assert!(close(rise.at(100.0, 31.0), 200.0));
        assert!(close(rise.at(100.0, 0.0), 45.0));
        assert!(close(rise.at(1.0, 1.0), 20.0 - 30.0 * 9.0 / 90.0));
        assert!(close(rise.at(1900.0, 21.0), 650.0));

        // A flip-flop: its output follows the clock's rising edge, and
        // its data must be steady around it
        let dff = lib.get_cell("demo__dfxtp_1").unwrap();
        let tables = dff.tables.as_ref().unwrap();
        assert_eq!(tables.delays.len(), 1);
        let arc = &tables.delays[0];
        assert_eq!((arc.from.as_str(), arc.to.as_str()), ("CLK", "Q"));
        assert_eq!(arc.clock_rising, Some(true));
        assert_eq!(arc.sense, ArcSense::Either);
        let kinds: Vec<_> = tables
            .checks
            .iter()
            .map(|c| (c.pin.as_str(), c.clock.as_str(), c.kind, c.clock_rising))
            .collect();
        assert_eq!(
            kinds,
            [
                ("D", "CLK", CheckKind::Setup, true),
                ("D", "CLK", CheckKind::Hold, true)
            ]
        );
        let setup = tables.checks[0].rise_constraint.as_ref().unwrap();
        assert!(tables.checks[0].fall_constraint.is_none());
        // Clock transition 500 ps, data transition 500 ps and 1 ns
        assert!(close(setup.at(500.0, 500.0), 120.0));
        assert!(close(setup.at(500.0, 1000.0), 160.0));
        let hold = tables.checks[1].rise_constraint.as_ref().unwrap();
        assert!(close(hold.at(10.0, 10.0), -30.0));

        // A cell with no timing groups has none
        assert!(lib.get_cell("demo__a21oi_1").unwrap().tables.is_none());
    }

    #[test]
    fn a_table_indexed_by_load_first_is_turned() {
        let text = r#"
        library ("turned") {
            lu_table_template ("load_first") {
                variable_1 : "total_output_net_capacitance";
                variable_2 : "input_net_transition";
                index_1("1, 2");
                index_2("1, 2, 3");
            }
            lu_table_template ("load_only") {
                variable_1 : "total_output_net_capacitance";
                index_1("1, 2");
            }
            cell ("t__inv_1") {
                area : 1.0;
                pin ("A") { direction : "input"; capacitance : 0.001; }
                pin ("Y") {
                    direction : "output";
                    function : "!A";
                    timing () {
                        related_pin : "A";
                        cell_rise ("load_first") {
                            index_1("0.001, 0.011");
                            index_2("0.1, 0.2, 0.4");
                            values("0.01, 0.02, 0.04", "0.11, 0.12, 0.14");
                        }
                        cell_fall ("load_only") {
                            index_1("0.001, 0.011");
                            values("0.03, 0.05");
                        }
                        rise_transition ("load_first") {
                            index_1("0.011, 0.001");
                            index_2("0.1, 0.2, 0.4");
                            values("0.01, 0.02, 0.04", "0.11, 0.12, 0.14");
                        }
                    }
                }
            }
            cell ("t__dfxtp_1") {
                area : 1.0;
                ff ("IQ","IQ_N") { clocked_on : "CLK"; next_state : "D"; }
                pin ("CLK") { direction : "input"; clock : "true"; }
                pin ("D") { direction : "input"; }
                pin ("Q") { direction : "output"; function : "IQ"; }
            }
        }"#;
        let library = parse_liberty(text).unwrap();
        let (lib, _) = import_liberty(&library, &[]).unwrap();
        let arc = &lib
            .get_cell("t__inv_1")
            .unwrap()
            .tables
            .as_ref()
            .unwrap()
            .delays[0];
        let rise = arc.cell_rise.as_ref().unwrap();
        assert_eq!(rise.slew_ps, [100.0, 200.0, 400.0]);
        assert_eq!(rise.values_ps.len(), 3);
        let close = |a: f64, b: f64| (a - b).abs() < 1e-9 * b.abs().max(1.0);
        // 0.2 ns transition into 11 fF
        assert!(close(rise.at(200.0, 11.0), 120.0));
        assert!(close(
            rise.at(300.0, 6.0),
            (20.0 + 40.0 + 120.0 + 140.0) / 4.0
        ));
        // Over the load alone: the same at any transition
        let fall = arc.cell_fall.as_ref().unwrap();
        assert!(fall.slew_ps.is_empty());
        assert!(close(fall.at(10.0, 6.0), 40.0));
        assert!(close(fall.at(900.0, 6.0), 40.0));
        // An axis that does not rise is no table
        assert!(arc.rise_transition.is_none());
    }

    #[test]
    fn a_library_without_an_inverter_or_flip_flop_is_refused() {
        let lib = parse_liberty(
            r#"library (tiny) { cell (buf) {
                pin (A) { direction : input; }
                pin (X) { direction : output; function : "A"; } } }"#,
        )
        .unwrap();
        let err = import_liberty(&lib, &[]).unwrap_err();
        assert!(err.to_string().contains("Inv"), "{err}");

        // An inverter and no flip-flop of any kind
        let lib = parse_liberty(
            r#"library (tiny) { cell (inv) {
                pin (A) { direction : input; }
                pin (Y) { direction : output; function : "!A"; } } }"#,
        )
        .unwrap();
        let err = import_liberty(&lib, &[]).unwrap_err();
        assert!(err.to_string().contains("Dff"), "{err}");
    }

    #[test]
    fn a_library_whose_every_flip_flop_has_a_reset_is_taken() {
        // IHP's sg13g2 has no flip-flop without a reset pin: the mapper
        // builds a plain one from this with the reset held off
        let lib = parse_liberty(
            r#"library (tiny) {
              cell (inv) {
                pin (A) { direction : input; }
                pin (Y) { direction : output; function : "!A"; } }
              cell (dfrbpq) {
                ff (IQ, IQN) { clear : "!RESET_B"; clocked_on : "CLK"; next_state : "D"; }
                pin (CLK) { direction : input; }
                pin (D) { direction : input; }
                pin (RESET_B) { direction : input; }
                pin (Q) { direction : output; function : "IQ"; } } }"#,
        )
        .unwrap();
        let (tech, _) = import_liberty(&lib, &[]).unwrap();
        assert!(!tech.has_function(&CellFunction::Dff));
        let with_reset = tech.find_cells_by_function(&CellFunction::DffR);
        assert_eq!(with_reset.len(), 1);
        assert!(with_reset[0].pins.as_ref().unwrap().reset_active_low);
    }

    #[test]
    fn a_cell_named_as_an_antenna_diode_is_one_pin_and_a_load() {
        // As the PDKs write theirs: one input pin, marked not to be
        // used, with a range of capacitance on IHP
        let text = r#"library (tiny) {
              time_unit : "1ns";
              capacitive_load_unit(1.0, "pf");
              cell (inv) {
                pin (A) { direction : input; capacitance : 0.002; }
                pin (Y) { direction : output; function : "!A"; } }
              cell (dff) {
                ff (IQ, IQN) { clocked_on : "CLK"; next_state : "D"; }
                pin (CLK) { direction : input; }
                pin (D) { direction : input; }
                pin (Q) { direction : output; function : "IQ"; } }
              cell (antennanp) {
                area : 5.4;
                dont_use : true;
                pin (A) {
                  direction : input;
                  capacitance : 0.0010804;
                  rise_capacitance_range (0.00025, 0.00167);
                  fall_capacitance_range (0.00025, 0.00177);
                } }
              cell (buf) {
                pin (A) { direction : input; }
                pin (X) { direction : output; function : "A"; } } }"#;
        let lib = parse_liberty(text).unwrap();
        // Not named: left out, as a cell with no output
        let (tech, report) = import_liberty(&lib, &[]).unwrap();
        assert!(tech.find_cells_by_function(&CellFunction::Diode).is_empty());
        assert!(report.skipped.iter().any(|(cell, _)| cell == "antennanp"));

        // Named: kept, whatever the list of cells to leave out says
        let (exclude, diodes) = (vec!["antenna*".to_string()], vec!["antenna*".to_string()]);
        let kept = Kept {
            diodes: &diodes,
            ..Default::default()
        };
        let (tech, report) = import_liberty_keeping(&lib, &exclude, &kept).unwrap();
        let found = tech.find_cells_by_function(&CellFunction::Diode);
        assert_eq!(found.len(), 1);
        let diode = found[0];
        assert_eq!((diode.name.as_str(), diode.area), ("antennanp", Some(5.4)));
        assert_eq!(
            (&diode.inputs, diode.outputs.len()),
            (&vec!["A".to_string()], 0)
        );
        // Its pin loads the net it is on: the top of the range
        let load = diode.drive.as_ref().unwrap().pin_capacitance_ff["A"];
        assert!((load - 1.77).abs() < 1e-9, "{load}");
        // and timing has the range itself: the least for the earliest
        // arrival on the net, the most for the latest
        let range = diode.tables.as_ref().unwrap().pin_capacitance_range_ff["A"];
        for (found, wanted) in [
            (range[0].0, 0.25),
            (range[0].1, 1.67),
            (range[1].0, 0.25),
            (range[1].1, 1.77),
        ] {
            assert!((found - wanted).abs() < 1e-9, "{range:?}");
        }
        assert!(!report.skipped.iter().any(|(cell, _)| cell == "antennanp"));
        // No logic is mapped onto it
        assert!(!CellFunction::Diode.is_aig_compatible());

        // A cell with an output is no diode, whatever it is called
        let diodes = vec!["buf".to_string()];
        let kept = Kept {
            diodes: &diodes,
            ..Default::default()
        };
        let (tech, report) = import_liberty_keeping(&lib, &[], &kept).unwrap();
        assert!(tech.find_cells_by_function(&CellFunction::Diode).is_empty());
        let (_, reason) = report
            .skipped
            .iter()
            .find(|(cell, _)| cell == "buf")
            .expect("the buffer is left out");
        assert_eq!(reason, "named as an antenna diode, but has not one pin");
    }
}
