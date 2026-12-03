//! Adds the debug scan's reader to a design's source, and reads a scan back
//!
//! `skalp synth --debug-scan` adds to the top entity the signals the scan
//! pass drives (`skalp_frontend::debug_scan`) and the standard library's
//! `debug_scan_core`, on the board's UART: the host sends a break, the reader
//! answers with one line, `SCAN <hex>`. When the design already drives the
//! UART transmit pin, the reader shares it (the design's line passes through
//! while the reader is quiet); when it already reads the receive pin, the
//! reader listens on the same port. `skalp scan` sends the break and decodes
//! the line with the map the build wrote ([`SCAN_MAP_FILE`]).

use crate::mir::{DataType, Module, PortDirection};
use anyhow::{anyhow, bail, Result};
use skalp_frontend::debug_scan::{
    ScanMap, SCAN_TX_SIGNAL, SCAN_USER_TX_SIGNAL, SCAN_VECTOR_SIGNAL,
};
use skalp_frontend::parse::parse_with_errors;
use skalp_frontend::syntax::{SyntaxKind, SyntaxNode};
use std::path::Path;

/// The standard library's reader, added to the design's source
const READER_SOURCE: &str = include_str!("../../skalp-stdlib/components/debug_scan.sk");
/// File the scan map is written to, next to the bitstream
pub const SCAN_MAP_FILE: &str = "debug_scan.json";
/// Bits of each async block's step counter
pub const STEPS_WIDTH: u32 = 12;
/// UART rate: 1 Mbaud is exact on an FT2232H
pub const BAUD: u32 = 1_000_000;
/// Ports the reader adds when the design has none on the board's UART pins
const TX_PORT: &str = "skalp_scan_tx";
const RX_PORT: &str = "skalp_scan_rx";

/// The board's UART and the design's clock
pub struct ScanLink {
    pub tx_pin: &'static str,
    pub tx_io_standard: &'static str,
    pub rx_pin: &'static str,
    pub rx_io_standard: &'static str,
    /// Frequency of the design's clock, in hertz
    pub clock_hz: f64,
    pub baud: u32,
}

/// What the build needs to know after the reader is added
pub struct ScanReader {
    /// The edited source
    pub source: String,
    /// The top's port the design drives the UART with, which the scan pass
    /// hands to the reader (None: the reader has its own port)
    pub tx_port: Option<String>,
}

fn name_of(node: &SyntaxNode) -> Option<String> {
    node.children_with_tokens()
        .filter_map(|e| e.into_token())
        .find(|t| t.kind() == SyntaxKind::Ident)
        .map(|t| t.text().to_string())
}

fn before_closing_brace(node: &SyntaxNode) -> Option<usize> {
    node.descendants_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(|t| t.kind() == SyntaxKind::RBrace)
        .last()
        .map(|t| usize::from(t.text_range().start()))
}

/// The top's port on package pin `pin`, if any
fn port_on_pin<'a>(top: &'a Module, pin: &str, direction: PortDirection) -> Option<&'a str> {
    use skalp_frontend::hir::PinLocation;
    top.ports
        .iter()
        .filter(|p| p.direction == direction)
        .find(|p| {
            p.physical_constraints
                .as_ref()
                .and_then(|c| c.pin_location.as_ref())
                .is_some_and(|l| matches!(l, PinLocation::Single(x) if x == pin))
        })
        .map(|p| p.name.as_str())
}

/// Adds the reader for a scan vector of `width` bits to `source`, whose top
/// entity is `top`
pub fn add_scan_reader(
    source: &str,
    top: &Module,
    width: usize,
    link: &ScanLink,
) -> Result<ScanReader> {
    let clock = top
        .ports
        .iter()
        .find(|p| {
            matches!(p.port_type, DataType::Clock { .. }) && p.direction == PortDirection::Input
        })
        .ok_or_else(|| anyhow!("'{}' has no clock input for the debug scan", top.name))?;
    let baud = f64::from(link.baud);
    let divider = (link.clock_hz / baud).round();
    let error = (link.clock_hz / divider - baud).abs() / baud;
    if divider < 4.0 || error > 0.02 {
        bail!(
            "A {:.1} MHz clock cannot run the debug scan's UART at {} baud",
            link.clock_hz / 1e6,
            link.baud
        );
    }
    let tx = port_on_pin(top, link.tx_pin, PortDirection::Output);
    let rx = port_on_pin(top, link.rx_pin, PortDirection::Input);

    let tree = parse_with_errors(source).0;
    let entity = tree
        .descendants()
        .find(|n| n.kind() == SyntaxKind::EntityDecl && name_of(n).as_deref() == Some(&top.name))
        .ok_or_else(|| anyhow!("Cannot find entity '{}' in the source", top.name))?;
    let implementation = tree
        .descendants()
        .find(|n| n.kind() == SyntaxKind::ImplBlock && name_of(n).as_deref() == Some(&top.name))
        .ok_or_else(|| anyhow!("Cannot find the implementation of '{}'", top.name))?;
    let ports_end = before_closing_brace(&entity)
        .ok_or_else(|| anyhow!("Cannot find the end of '{}'s ports", top.name))?;
    let impl_end = before_closing_brace(&implementation)
        .ok_or_else(|| anyhow!("Cannot find the end of '{}'s implementation", top.name))?;

    let mut ports = String::new();
    if tx.is_none() {
        ports.push_str(&format!(
            "\n    out {TX_PORT}: bit @ {{ pin: \"{}\", io_standard: \"{}\" }}\n",
            link.tx_pin, link.tx_io_standard
        ));
    }
    if rx.is_none() {
        ports.push_str(&format!(
            "\n    in {RX_PORT}: bit @ {{ pin: \"{}\", io_standard: \"{}\" }}\n",
            link.rx_pin, link.rx_io_standard
        ));
    }
    let padded = width.div_ceil(4) * 4;
    let scan = if padded == width {
        SCAN_VECTOR_SIGNAL.to_string()
    } else {
        format!("{{{}'b0, {SCAN_VECTOR_SIGNAL}}}", padded - width)
    };
    let mut body = format!(
        "\n    signal {SCAN_VECTOR_SIGNAL}: bit[{width}]\n    \
         signal {SCAN_USER_TX_SIGNAL}: bit\n    \
         signal {SCAN_TX_SIGNAL}: bit\n    \
         inst skalp_scan = debug_scan_core<{padded}, {nibbles}, {divider}> {{\n        \
         clk: {clock},\n        rx: {rx},\n        user_tx: {SCAN_USER_TX_SIGNAL},\n        scan: {scan}\n    }}\n    \
         {SCAN_TX_SIGNAL} = skalp_scan.tx\n",
        nibbles = padded / 4,
        divider = divider as u64,
        clock = clock.name,
        rx = rx.unwrap_or(RX_PORT),
    );
    if tx.is_none() {
        body.push_str(&format!(
            "    {SCAN_USER_TX_SIGNAL} = 1\n    {TX_PORT} = {SCAN_TX_SIGNAL}\n"
        ));
    }

    let mut edited = String::with_capacity(source.len() + READER_SOURCE.len() + 1024);
    edited.push_str(&source[..ports_end]);
    edited.push_str(&ports);
    edited.push_str(&source[ports_end..impl_end]);
    edited.push_str(&body);
    edited.push_str(&source[impl_end..]);
    edited.push_str("\n\n");
    edited.push_str(READER_SOURCE);
    Ok(ScanReader {
        source: edited,
        tx_port: tx.map(str::to_string),
    })
}

/// Reads the scan map a build wrote to `dir`
pub fn read_scan_map(dir: &Path) -> Result<ScanMap> {
    let path = dir.join(SCAN_MAP_FILE);
    let text = std::fs::read_to_string(&path).map_err(|e| {
        anyhow!(
            "Cannot read {}: {e}. Build with `skalp synth --debug-scan` first",
            path.display()
        )
    })?;
    Ok(serde_json::from_str(&text)?)
}

/// The scan vector in the last complete `SCAN <hex>` line of `received`, bit
/// 0 first
pub fn parse_scan_line(received: &[u8], map: &ScanMap) -> Option<Vec<bool>> {
    let text = String::from_utf8_lossy(received);
    let digits = map.width.div_ceil(4);
    let line = text.rsplit("SCAN ").find_map(|rest| {
        let hex: String = rest.chars().take_while(|c| c.is_ascii_hexdigit()).collect();
        (hex.len() == digits && rest[hex.len()..].starts_with('\r')).then_some(hex)
    })?;
    let mut bits = vec![false; digits * 4];
    for (k, c) in line.chars().rev().enumerate() {
        let v = c.to_digit(16)?;
        for b in 0..4 {
            bits[4 * k + b] = v >> b & 1 == 1;
        }
    }
    bits.truncate(map.width);
    Some(bits)
}

fn field(bits: &[bool], offset: usize, width: usize) -> u64 {
    (0..width).fold(0, |v, b| v | (u64::from(bits[offset + b]) << b))
}

fn from_gray(g: u64) -> u64 {
    let mut b = g;
    let mut shift = 1;
    while shift < 64 {
        b ^= b >> shift;
        shift <<= 1;
    }
    b
}

/// A channel as one read shows it
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ChannelState {
    /// The phase bits agree: no value waiting
    Empty,
    /// A value is waiting to be taken
    Full,
}

/// One block as one read shows it
#[derive(Debug, Clone)]
pub struct BlockState {
    pub path: String,
    pub entity: String,
    /// Steps taken, modulo 2^steps_width
    pub steps: u64,
    /// (channel, is an output, state)
    pub channels: Vec<(String, bool, ChannelState)>,
}

/// Decodes one read
pub fn decode(bits: &[bool], map: &ScanMap) -> Vec<BlockState> {
    map.blocks
        .iter()
        .map(|b| BlockState {
            path: b.path.clone(),
            entity: b.entity.clone(),
            steps: from_gray(field(bits, b.steps, map.steps_width as usize)),
            channels: b
                .channels
                .iter()
                .map(|c| {
                    let state = if bits[c.req] != bits[c.ack] {
                        ChannelState::Full
                    } else {
                        ChannelState::Empty
                    };
                    (c.name.clone(), c.output, state)
                })
                .collect(),
        })
        .collect()
}

/// A report on two reads taken some time apart: per block, the steps it
/// took in between, and for a block that took none, what it waits on (an
/// input that is empty, or an output still full)
pub fn report(first: &[BlockState], second: &[BlockState], steps_width: u32) -> String {
    let modulus = 1u64 << steps_width;
    let mut out = String::new();
    let mut stuck = 0;
    for (a, b) in first.iter().zip(second) {
        let moved = (b.steps + modulus - a.steps) % modulus;
        let full_in: Vec<&str> = b
            .channels
            .iter()
            .filter(|(_, o, s)| !o && *s == ChannelState::Full)
            .map(|(n, _, _)| n.as_str())
            .collect();
        let full_out: Vec<&str> = b
            .channels
            .iter()
            .filter(|(_, o, s)| *o && *s == ChannelState::Full)
            .map(|(n, _, _)| n.as_str())
            .collect();
        let status = if moved != 0 {
            format!("{moved} steps")
        } else {
            stuck += 1;
            "no steps".to_string()
        };
        out.push_str(&format!(
            "{:<28} {:<20} {:>10}  in full: {:<24} out full: {}\n",
            b.path,
            b.entity,
            status,
            if full_in.is_empty() {
                "-".to_string()
            } else {
                full_in.join(",")
            },
            if full_out.is_empty() {
                "-".to_string()
            } else {
                full_out.join(",")
            }
        ));
    }
    out.push_str(&format!(
        "{stuck} of {} blocks took no step between the two reads\n",
        first.len()
    ));
    out
}
