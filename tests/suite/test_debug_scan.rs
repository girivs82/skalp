//! Debug scan (`skalp synth --debug-scan`): a jammed chain of self-timed
//! blocks, read back over the reader's UART in behavioural simulation, shows
//! which blocks stopped and which channels hold a value nobody takes.

use skalp_frontend::debug_scan::ScanMap;
use skalp_mir::debug_scan_reader::{
    add_scan_reader, decode, parse_scan_line, report, BlockState, ChannelState, ScanLink,
};
use skalp_mir::{DebugScanOptions, MirCompiler, OptimizationLevel};
use skalp_testing::testbench::Testbench;
use std::path::Path;

const FIXTURE: &str = "tests/fixtures/debug_scan_pipe.sk";
const TOP: &str = "ScanPipe";
const STEPS_WIDTH: u32 = 12;
/// Clocks per UART bit: a 4 MHz clock at 1 Mbaud
const DIVIDER: usize = 4;

/// The fixture with the reader added, its scan map, and the reader's options
fn build() -> (tempfile::TempDir, String, ScanMap, DebugScanOptions) {
    let context = skalp_frontend::parse_and_build_compilation_context(Path::new(FIXTURE))
        .expect("parse the fixture");
    let mir = MirCompiler::new()
        .with_optimization_level(OptimizationLevel::None)
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .expect("compile the fixture");
    let top = mir
        .modules
        .iter()
        .find(|m| m.name == TOP)
        .expect("the top module");
    let map =
        skalp_mir::debug_scan_layout(&context.main_hir, &context.module_hirs, TOP, STEPS_WIDTH)
            .expect("scan layout");
    let link = ScanLink {
        tx_pin: "A2",
        tx_io_standard: "LVCMOS33",
        rx_pin: "A1",
        rx_io_standard: "LVCMOS33",
        clock_hz: 4e6,
        baud: 1_000_000,
    };
    let source = std::fs::read_to_string(FIXTURE).expect("read the fixture");
    let reader = add_scan_reader(&source, top, map.width, &link).expect("add the reader");
    assert_eq!(
        reader.tx_port.as_deref(),
        Some("tx"),
        "the reader shares the design's transmit port"
    );
    let dir = tempfile::tempdir().expect("temporary directory");
    let path = dir.path().join("debug_scan_pipe.sk");
    std::fs::write(&path, &reader.source).expect("write the edited source");
    let options = DebugScanOptions {
        top: TOP.to_string(),
        steps_width: STEPS_WIDTH,
        tx_port: reader.tx_port,
    };
    (dir, path.to_string_lossy().into_owned(), map, options)
}

/// Sends a break, then decodes the reader's 8N1 bytes on `tx` until the line
/// has been idle for 40 bit times
async fn read_once(tb: &mut Testbench) -> Vec<u8> {
    tb.set("rx", 0u8);
    tb.clock(30 * DIVIDER).await;
    tb.set("rx", 1u8);
    let mut bytes = Vec::new();
    let mut idle = 0;
    let mut waited = 0;
    while idle < 40 * DIVIDER {
        tb.clock(1).await;
        waited += 1;
        assert!(waited < 100_000, "no end to the reader's line");
        if tb.get_u32("tx").await == 1 {
            idle += 1;
            continue;
        }
        idle = 0;
        // start bit: sample each data bit in its middle
        tb.clock(DIVIDER / 2).await;
        assert_eq!(tb.get_u32("tx").await, 0, "glitch instead of a start bit");
        let mut byte = 0u8;
        for b in 0..8 {
            tb.clock(DIVIDER).await;
            byte |= (tb.get_u32("tx").await as u8 & 1) << b;
        }
        tb.clock(DIVIDER).await;
        assert_eq!(tb.get_u32("tx").await, 1, "missing stop bit");
        bytes.push(byte);
        waited += 10 * DIVIDER;
    }
    bytes
}

fn block<'a>(states: &'a [BlockState], path: &str) -> &'a BlockState {
    states
        .iter()
        .find(|b| b.path == path)
        .unwrap_or_else(|| panic!("no block {path} in {states:?}"))
}

fn channel(state: &BlockState, name: &str) -> ChannelState {
    state
        .channels
        .iter()
        .find(|(n, _, _)| n == name)
        .unwrap_or_else(|| panic!("no channel {name} in {state:?}"))
        .2
        .clone()
}

#[tokio::test]
async fn debug_scan_shows_a_jammed_chain() {
    let (_dir, path, map, options) = build();
    let paths: Vec<&str> = map.blocks.iter().map(|b| b.path.as_str()).collect();
    assert_eq!(paths, ["src", "mid", "snk"], "{map:?}");
    // step counters plus both phase bits of each stream port (src.o, mid.i,
    // mid.o, snk.i)
    assert_eq!(map.width, 3 * STEPS_WIDTH as usize + 2 * 4, "{map:?}");

    let mut tb = Testbench::behavioral_with_debug_scan(&path, &options)
        .await
        .expect("build behavioural testbench with the debug scan");
    tb.set("rx", 1u8);
    tb.set("run", 1u8);
    tb.clock(200).await;
    assert_eq!(tb.get_u32("received").await, 5, "the sink took 5 values");
    assert_eq!(
        tb.get_u32("tx").await,
        1,
        "the design's idle line passes through"
    );

    let first = read_once(&mut tb).await;
    let text = String::from_utf8_lossy(&first).into_owned();
    assert!(text.starts_with("\r\nSCAN "), "{text:?}");
    let bits = parse_scan_line(&first, &map).unwrap_or_else(|| panic!("no scan line: {text:?}"));
    let a = decode(&bits, &map);
    tb.clock(500).await;
    let second = read_once(&mut tb).await;
    let bits = parse_scan_line(&second, &map).expect("second scan line");
    let b = decode(&bits, &map);
    let text = report(&a, &b, STEPS_WIDTH);

    // src sent 7 values: 5 taken by the sink, one held by mid, one waiting
    // in src's output
    assert_eq!(block(&b, "src").steps, 7, "{text}");
    assert_eq!(block(&b, "mid").steps, 6, "{text}");
    assert_eq!(block(&a, "src").steps, block(&b, "src").steps, "{text}");
    assert_eq!(block(&a, "mid").steps, block(&b, "mid").steps, "{text}");
    assert_eq!(channel(block(&b, "src"), "o"), ChannelState::Full, "{text}");
    assert_eq!(channel(block(&b, "mid"), "i"), ChannelState::Full, "{text}");
    assert_eq!(channel(block(&b, "mid"), "o"), ChannelState::Full, "{text}");
    assert_eq!(channel(block(&b, "snk"), "i"), ChannelState::Full, "{text}");
    assert!(
        text.contains("src") && text.contains("no steps"),
        "report: {text}"
    );
}
