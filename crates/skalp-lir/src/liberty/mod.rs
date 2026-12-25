//! Liberty (`.lib`) cell libraries, as open ASIC PDKs ship them
//!
//! A PDK describes its standard cells in Liberty: each cell's pins, the
//! Boolean function of each output, its flip-flop or latch behaviour, its
//! area and its timing tables. This module reads that description and turns
//! it into a [`TechLibrary`](crate::tech_library::TechLibrary) the technology
//! mapper can target, so a design is mapped onto the PDK's real cells, with
//! the PDK's pin names, rather than onto a hand-written approximation.
//!
//! - [`ast`] parses the file into groups and attributes, with no knowledge
//!   of what they mean
//! - [`expr`] evaluates Liberty Boolean expressions (`"!(A&B)"`)
//! - [`import`] recognises each cell's function and builds the library

pub mod ast;
pub mod expr;
pub mod import;

pub use ast::{parse_liberty, Group, LibertyParseError, Value};
pub use expr::{BoolExpr, ExprError};
pub use import::{
    import_liberty, import_liberty_file, import_liberty_file_keeping, import_liberty_file_with,
    import_liberty_keeping, import_liberty_with, import_pad_library, import_pad_library_file,
    ImportReport, Kept, LibertyImportError,
};
