//! The lints, by category:
//!
//! - `drivers`: values driven from more than one place
//! - `unused`: unused and undriven signals, ports, variables, functions and
//!   parameters
//! - `types`: silent truncation
//! - `hardware`: long combinational paths

pub mod drivers;
pub mod hardware;
pub mod types;
pub mod unused;
