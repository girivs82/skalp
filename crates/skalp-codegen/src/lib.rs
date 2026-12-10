//! SKALP Code Generation
//!
//! Outputs written from MIR beside a design's SystemVerilog (which is
//! emitted from HIR by `skalp-hir-codegen`):
//! - `constraints.toml`: timing constraints of vendor IP blocks
//! - `design.pdc`: Lattice pin and I/O constraints

pub mod constraints;
pub mod lattice_pdc;
