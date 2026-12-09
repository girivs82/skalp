//! The real-device Nexus flow: place, route, and bitstream emission against
//! prjoxide's device data. Needs a prjoxide checkout, so it skips without one.

#![cfg(feature = "nexus-real")]

use skalp_lir::GateNetlist;
use skalp_place_route::device::nexus::prjoxide_load::find_database;
use skalp_place_route::{NexusVariant, PnrConfig};

const LFCPNX_100_IDCODE: [u8; 4] = [0x01, 0x0F, 0x40, 0x43];

fn netlist_with_pads(fixture: &str, top_name: &str) -> GateNetlist {
    let path = std::path::PathBuf::from(format!(
        "{}/tests/fixtures/{fixture}",
        env!("CARGO_MANIFEST_DIR")
    ));
    let ctx = skalp_frontend::parse_and_build_compilation_context(&path).unwrap();
    let mir = skalp_mir::MirCompiler::new()
        .with_optimization_level(skalp_mir::OptimizationLevel::None)
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .unwrap();
    let (hier, _) = skalp_lir::lower_mir_hierarchical_for_optimize_first(&mir);
    let library = skalp_lir::get_stdlib_library("nexus").unwrap();
    let mut netlist =
        skalp_lir::synthesize_hierarchical(&hier, &library, skalp_lir::synth::SynthPreset::Quick)
            .flatten();

    let top = mir.modules.iter().find(|m| m.name == top_name).unwrap();
    let constraints: indexmap::IndexMap<_, _> = top
        .ports
        .iter()
        .filter_map(|p| Some((format!("top.{}", p.name), p.physical_constraints.clone()?)))
        .collect();
    skalp_lir::insert_io_buffers(&mut netlist, &library, &constraints);
    netlist
}

#[test]
fn blinker_builds_a_bitstream_for_the_real_device() {
    let Some(db) = find_database() else {
        eprintln!("prjoxide database not found; skipping");
        return;
    };

    let netlist = netlist_with_pads("nexus_blinker.sk", "Blinker");
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the blinker should place and route");

    assert!(result.routing.success);
    assert_eq!(result.routing.unrouted_connections, 0);
    let verify_id = result
        .bitstream
        .data
        .windows(8)
        .any(|w| w[..4] == [0xE2, 0, 0, 0] && w[4..] == LFCPNX_100_IDCODE);
    assert!(verify_id, "bitstream should target the LFCPNX-100");

    // A 25-bit counter comfortably exceeds the 18 MHz oscillator it runs on.
    let timing = result.timing.expect("the real flow reports timing");
    assert!(timing.meets_timing);
    assert_eq!(timing.target_frequency, 18.0);
    assert!(timing.design_frequency > 100.0);
    assert!(!timing.critical_paths.is_empty());

    // The counter's registers sit on one low-skew clock tree, so nothing
    // races through in the fast corner either.
    let hold = timing.hold.expect("hold is checked");
    assert_eq!(hold.violations, 0, "{:?}", hold.paths.first());
    assert!(hold.worst_slack > 0.0);
    assert!(!hold.paths.is_empty());
}

/// The async block of `nexus_ncl_hold.sk`, synthesized for Nexus with
/// its matched delays sized from the library
fn ncl_hold_netlist() -> GateNetlist {
    let path = std::path::PathBuf::from(format!(
        "{}/tests/fixtures/nexus_ncl_hold.sk",
        env!("CARGO_MANIFEST_DIR")
    ));
    let ctx = skalp_frontend::parse_and_build_compilation_context(&path).unwrap();
    let mir = skalp_mir::MirCompiler::new()
        .with_optimization_level(skalp_mir::OptimizationLevel::None)
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .unwrap();
    let (hier, has_async) = skalp_lir::lower_mir_hierarchical_for_optimize_first(&mir);
    assert!(has_async);
    let hier = skalp_lir::apply_boundary_ncl_to_hierarchy(
        &hier,
        &skalp_lir::NclConfig {
            boundary_only: true,
            use_weak_completion: true,
            completion_tree_depth: None,
            generate_null_wavefront: true,
            use_opaque_arithmetic: true,
            ..Default::default()
        },
    );
    let library = skalp_lir::get_stdlib_library("nexus").unwrap();
    let mut netlist =
        skalp_lir::synthesize_hierarchical(&hier, &library, skalp_lir::synth::SynthPreset::Quick)
            .flatten_for_library(&library);
    let delays = skalp_lir::ncl_bundle::LibraryDelays::new(&library);
    skalp_lir::ncl_bundle::size_matched_delays(&mut netlist, &delays, 50);
    let top = mir.modules.iter().find(|m| m.name == "HoldTop").unwrap();
    let constraints: indexmap::IndexMap<_, _> = top
        .ports
        .iter()
        .filter_map(|p| Some((format!("top.{}", p.name), p.physical_constraints.clone()?)))
        .collect();
    skalp_lir::insert_io_buffers(&mut netlist, &library, &constraints);
    netlist
}

/// The registers of an async block are clocked by the block's step signal,
/// which fabric logic generates rather than a clock pin. Hold between them
/// is checked on that signal's own routed skew.
#[test]
fn async_block_registers_are_hold_checked() {
    let Some(db) = find_database() else {
        eprintln!("prjoxide database not found; skipping");
        return;
    };
    let netlist = ncl_hold_netlist();

    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the design should place and route");
    let hold = result
        .timing
        .expect("the real flow reports timing")
        .hold
        .expect("hold is checked");
    // The block's register-to-register shifts are the shortest paths in
    // the design, so they lead the report
    assert!(
        hold.paths
            .iter()
            .any(|p| p.destination.starts_with("top.sh.")),
        "{:?}",
        hold.paths
            .iter()
            .map(|p| (&p.source, &p.destination))
            .collect::<Vec<_>>()
    );
    assert_eq!(hold.violations, 0, "{:?}", hold.paths.first());
}

#[test]
fn distributed_ram_places_and_routes_on_the_real_device() {
    let Some(db) = find_database() else {
        eprintln!("prjoxide database not found; skipping");
        return;
    };

    let netlist = netlist_with_pads("nexus_distram.sk", "RamBlink");
    assert!(
        netlist
            .cells
            .iter()
            .any(|c| c.function == Some(skalp_lir::CellFunction::DistRam16x4)),
        "the design should use distributed RAM"
    );
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the RAM design should place and route");
    assert!(result.routing.success);
    assert_eq!(result.routing.unrouted_connections, 0);
}

/// A LUT RAM with fewer words than it holds gets its unused address pins
/// from a constant LUT, which never changes: no timed path starts there
#[test]
fn constant_lut_ram_inputs_launch_no_path() {
    let Some(db) = find_database() else {
        eprintln!("prjoxide database not found; skipping");
        return;
    };

    let netlist = netlist_with_pads("nexus_distram_eight_words.sk", "RamEightWords");
    assert!(
        netlist
            .cells
            .iter()
            .any(|c| c.function == Some(skalp_lir::CellFunction::DistRam16x4)),
        "the design should use distributed RAM"
    );
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the RAM design should place and route");
    assert!(result.routing.success);
    assert!(
        result
            .routed
            .as_ref()
            .expect("the real flow keeps its routed netlist")
            .netlist
            .cells
            .iter()
            .any(|c| c.path.starts_with("constant_lut_ram_input")),
        "the top address bit should be driven by a constant LUT"
    );
    let timing = result.timing.expect("the real flow reports timing");
    assert!(!timing.critical_paths.is_empty());
    for path in &timing.critical_paths {
        assert!(
            !path.source.starts_with("constant_"),
            "a path is timed from a constant: {path:?}"
        );
    }
}

#[test]
fn block_ram_builds_a_bitstream_for_the_real_device() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_blockram.sk", "BlockRamBlink");
    assert!(
        netlist.cells.iter().any(|c| c.ram_ports().is_some()),
        "the memory should map to block RAM"
    );
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .unwrap();
    assert!(result.routing.success);
    assert!(result.timing.is_some());
}

#[test]
fn multiplier_builds_a_bitstream_for_the_real_device() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_multiplier.sk", "MulBlink");
    assert!(
        netlist.cells.iter().any(|c| c.cell_type == "MULT18X18"),
        "the product should map to a hard multiplier"
    );
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .unwrap();
    assert!(result.routing.success);
}

#[test]
fn bus_port_pads_land_on_their_own_pins() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_bus_pins.sk", "Bus");
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the LED counter should place and route");
    assert!(result.routing.success);

    // Each of the eight LED pads sits on a different I/O site
    let sites: std::collections::HashSet<_> = netlist
        .cells
        .iter()
        .filter(|c| c.path.starts_with("top.led[") && c.path.ends_with("_obuf"))
        .map(|c| {
            let loc = result.placement.placements[&c.id];
            (loc.tile_x, loc.tile_y, loc.bel_index)
        })
        .collect();
    assert_eq!(sites.len(), 8);
}

/// A ROM preloaded from a hex file reaches the bitstream: the configuration
/// bus writes the block RAM's contents, one set bit per one-bit of the words.
#[test]
fn preloaded_block_ram_contents_reach_the_bitstream() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_rom_leds.sk", "NexusRomLeds");
    let rams: Vec<_> = netlist
        .cells
        .iter()
        .filter(|c| c.ram_ports().is_some())
        .collect();
    assert_eq!(rams.len(), 1, "the 1024 x 8 ROM takes one block RAM");
    let words = rams[0].memory_init().expect("the block RAM has contents");
    let expected: Vec<u64> = (0..1024u64).map(|a| (a ^ 0xA5) & 0xFF).collect();
    assert_eq!(words, expected);

    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .unwrap();
    assert!(result.routing.success);

    let bus = skalp_place_route::device::nexus::prjoxide_pack::read_bus_config(
        &db,
        &result.bitstream.data,
    )
    .expect("the bitstream parses");
    let written: u32 = bus.iter().map(|&(_, byte)| byte.count_ones()).sum();
    let ones: u32 = expected.iter().map(|w| w.count_ones()).sum();
    assert_eq!(written, ones, "every one-bit of the contents is written");
}

/// Registers with and without a reset never share a slice: its two
/// flip-flops share one clock, enable and set/reset input, and the bitstream
/// holds a slice without a reset user's set/reset off by inverting it.
#[test]
fn registers_with_and_without_reset_get_their_own_slices() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_mixed_resets.sk", "MixedResets");
    let sets = skalp_place_route::placer::control_sets::control_sets(&netlist);
    let resets = sets.values().filter(|s| s.reset.is_some()).count();
    assert!(resets > 0, "the counter has a reset");
    assert!(resets < sets.len(), "the shift register has none");

    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("mixed reset registers should place, route and emit");
    // The placer refuses a slice of mixed control sets, and so does emit
    assert!(result.routing.success);
}

/// A PLL instance: the blackbox `PLL_CORE` cell goes to a corner PLL site,
/// its clock output drives a counter on the clock network, and its
/// registers are written over the configuration bus at the corner's base.
#[test]
fn pll_builds_a_bitstream_for_the_real_device() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let mut netlist = netlist_with_pads("nexus_pll.sk", "NexusPll");
    // The CLI drops ports hierarchical synthesis promotes for child instances
    let names: Vec<String> = netlist.nets.iter().map(|n| n.name.clone()).collect();
    let real_port = |net: &skalp_lir::GateNetId| {
        let name = &names[net.0 as usize];
        name.starts_with("top.clk") || name.starts_with("top.led")
    };
    netlist.inputs.retain(real_port);
    netlist.outputs.retain(real_port);
    netlist.cells.retain(|c| {
        !(c.cell_type.ends_with("_OB") || c.cell_type.ends_with("_IB"))
            || c.parameters.contains_key("LOC")
    });
    let pll = netlist
        .cells
        .iter()
        .find(|c| c.cell_type == "BLACKBOX_PLL_CORE")
        .expect("the PLL instance is a blackbox cell");
    assert_eq!(pll.parameters.get("DIVA").map(String::as_str), Some("15"));
    let clkop = pll.outputs[0];
    assert!(
        netlist.cells.iter().any(|c| c.clock == Some(clkop)),
        "the counter is clocked by the PLL output"
    );

    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the PLL design should place, route and emit");
    assert!(result.routing.success);

    // Each clock is checked at the frequency its source gives it: 125 MHz
    // from the board pin, 100 MHz from the PLL (VCO 1600 MHz / 16). A
    // summary's period is its slack plus the time its worst path takes.
    let timing = result
        .timing
        .as_ref()
        .expect("the real flow reports timing");
    let mut periods: Vec<f64> = timing
        .clock_summaries
        .iter()
        .map(|c| c.worst_slack + 1000.0 / c.frequency)
        .collect();
    periods.sort_by(f64::total_cmp);
    assert_eq!(periods.len(), 2, "{:?}", timing.clock_summaries);
    assert!((periods[0] - 8.0).abs() < 1e-6, "{periods:?}");
    assert!((periods[1] - 10.0).abs() < 1e-6, "{periods:?}");
    assert_eq!(timing.target_frequency, 125.0, "the tighter clock leads");
    let hold = timing.hold.as_ref().expect("hold is checked");
    assert_eq!(hold.violations, 0, "{:?}", hold.paths.first());
    assert!(hold.worst_slack > 0.0);

    let bus = skalp_place_route::device::nexus::prjoxide_pack::read_bus_config(
        &db,
        &result.bitstream.data,
    )
    .expect("the bitstream parses");
    let pll_bytes: Vec<_> = bus
        .iter()
        .filter(|&&(address, _)| (0x0e00_0000..0x0e08_0000).contains(&address))
        .collect();
    assert!(!pll_bytes.is_empty(), "the PLL registers are written");
}

/// DDR gearing is timed against its own clocks: the slow clock comes out of
/// the edge clock divider at the PLL's frequency over the divider's ratio,
/// the gearbox's data inputs are checked against it with the setup time the
/// device data gives, and no path runs through the clock blocks as logic
#[test]
fn ddr_gearing_is_timed_against_its_divided_clock() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let dir = tempfile::TempDir::new().unwrap();
    let source =
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/nexus_ddr_timing.sk");
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_skalp"))
        .args([
            "synth",
            source.to_str().unwrap(),
            "-d",
            "nexus-lfcpnx100",
            "-f",
            "-o",
            "out",
        ])
        .env("PRJOXIDE_DB", &db)
        .current_dir(dir.path())
        .output()
        .expect("skalp runs");
    assert!(
        output.status.success(),
        "skalp synth failed:\n{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let report: skalp_place_route::timing::TimingReport = serde_json::from_str(
        &std::fs::read_to_string(dir.path().join("out/timing_report.json")).expect("report"),
    )
    .expect("the report parses");
    // Only the divided clock has registers: 100 MHz / 4. A summary's period
    // is its slack plus the time its worst path takes.
    let periods: Vec<f64> = report
        .clock_summaries
        .iter()
        .map(|c| c.worst_slack + 1000.0 / c.frequency)
        .collect();
    assert_eq!(periods.len(), 1, "{:?}", report.clock_summaries);
    assert!((periods[0] - 40.0).abs() < 1e-6, "{periods:?}");
    assert!(
        report
            .critical_paths
            .iter()
            .any(|p| p.destination.ends_with("ODDRX4")),
        "the gearbox's data inputs are endpoints: {:?}",
        report.critical_paths
    );
    for path in &report.critical_paths {
        assert!(
            path.delay < 10.0,
            "no path runs through the clock blocks: {path:?}"
        );
    }
}

/// `synth --debug` rebuilds the design with the logic analyzer added; the
/// rebuild must declare the device's primitives as the first build did, or a
/// design using them fails with "unknown entity"
#[test]
fn debug_build_keeps_the_device_primitives() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let dir = tempfile::TempDir::new().unwrap();
    let source =
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/nexus_ddr_debug.sk");
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_skalp"))
        .args([
            "synth",
            source.to_str().unwrap(),
            "-d",
            "nexus-lfcpnx100",
            "-f",
            "--debug",
            "-o",
            "out",
        ])
        .env("PRJOXIDE_DB", &db)
        .current_dir(dir.path())
        .output()
        .expect("skalp runs");
    assert!(
        output.status.success(),
        "skalp synth --debug failed:\n{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let map: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(dir.path().join("out/debug_probes.json")).expect("probe map"),
    )
    .expect("the probe map parses");
    assert_eq!(map["probes"][0]["name"], "n", "{map}");
    assert!(dir.path().join("out/design.bit").exists());
}

/// A PLL placed (LOC) in a corner whose outputs cannot reach the edge clock
/// synchronizer it drives is refused before routing, naming the corners
/// that can; placed in either corner that can, the design builds (each
/// takes a synchronizer its CLKOP reaches)
#[test]
fn a_pll_corner_must_reach_its_edge_clock() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let fixture =
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/nexus_ddr_timing.sk");
    let text = std::fs::read_to_string(&fixture).unwrap();
    assert!(
        text.contains("name = \"PLL_CORE\", "),
        "the fixture's PLL attribute moved"
    );
    let build = |loc: &str| {
        let dir = tempfile::TempDir::new().unwrap();
        let source = dir.path().join("design.sk");
        std::fs::write(
            &source,
            text.replace(
                "name = \"PLL_CORE\", ",
                &format!("name = \"PLL_CORE\", LOC = \"{loc}\", "),
            ),
        )
        .unwrap();
        let output = std::process::Command::new(env!("CARGO_BIN_EXE_skalp"))
            .args([
                "synth",
                source.to_str().unwrap(),
                "-d",
                "nexus-lfcpnx100",
                "-f",
                "-o",
                "out",
            ])
            .env("PRJOXIDE_DB", &db)
            .current_dir(dir.path())
            .output()
            .expect("skalp runs");
        let log = format!(
            "{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        (output.status.success(), log)
    };
    let (ok, log) = build("ULC");
    assert!(
        !ok,
        "an upper PLL cannot clock the bottom bank's edge clock:\n{log}"
    );
    assert!(log.contains("ULC corner (LOC)"), "{log}");
    assert!(log.contains("set its LOC to LLC or LRC"), "{log}");
    for loc in ["LLC", "LRC"] {
        let (ok, log) = build(loc);
        assert!(ok, "LOC={loc} should build:\n{log}");
    }
}

/// One edge clock for gearing in two banks: the synchronizer goes in the bank
/// of the DQS buffer it clocks, and the other bank's gearing takes that edge
/// clock through its cascade mux (the design used to be refused as clocking
/// I/O in two banks)
#[test]
fn an_edge_clock_cascades_to_the_bank_beside_its_dqs_buffer() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let dir = tempfile::TempDir::new().unwrap();
    let source = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/nexus_ddr_cascade.sk");
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_skalp"))
        .args([
            "synth",
            source.to_str().unwrap(),
            "-d",
            "nexus-lfcpnx100",
            "-f",
            "-o",
            "out",
        ])
        .env("PRJOXIDE_DB", &db)
        .current_dir(dir.path())
        .output()
        .expect("skalp runs");
    assert!(
        output.status.success(),
        "gearing in two banks on one edge clock should build:\n{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let data = std::fs::read(dir.path().join("out/design.bit")).expect("bitstream");
    // Every synchronizer in use is enabled to stop; only one of bank 3's is
    let used = |bank: u32| -> usize {
        ["A", "B", "C", "D"]
            .iter()
            .map(|s| tiles_with_option(&db, &data, &format!("ECLKSYNC{bank}{s}.STOP_EN"), "ENABLE"))
            .sum()
    };
    assert_eq!(used(3), 1, "the synchronizer sits in the DQS buffer's bank");
    assert_eq!(
        used(4),
        0,
        "the command bank has no synchronizer of its own"
    );
}

#[test]
fn wide_lut_builds_a_bitstream_for_the_real_device() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_wide_lut.sk", "WideLutBlink");
    assert!(
        netlist
            .cells
            .iter()
            .any(|c| c.function == Some(skalp_lir::CellFunction::Lut5)),
        "the five-input XOR should map to a 5-input LUT"
    );
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the wide LUT design should place and route");
    assert!(result.routing.success);
    assert_eq!(result.routing.unrouted_connections, 0);
    let timing = result.timing.expect("the real flow reports timing");
    assert!(timing.meets_timing);
}

/// Inputs that compare against their bank's reference voltage build, and the
/// pad driving that voltage is set up for them.
#[test]
fn reference_voltage_inputs_build_for_the_real_device() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_vref_input.sk", "VrefInput");
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("SSTL15 inputs should build");
    assert!(result.routing.success);
}

/// The pin driving a bank's reference voltage is the bank's: a design signal
/// placed on it is refused, naming the pin.
#[test]
fn a_signal_on_a_reference_voltage_pin_is_refused() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_vref_pin_taken.sk", "VrefPinTaken");
    let error = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect_err("the reference voltage pin is taken")
    .to_string();
    assert!(error.contains("PB50A"), "{error}");
    assert!(error.contains("reference voltage"), "{error}");
}

/// A bank has one reference voltage, so inputs needing different levels
/// cannot share it.
#[test]
fn mixed_reference_levels_in_one_bank_are_refused() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_vref_mixed_levels.sk", "VrefMixedLevels");
    let error = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect_err("SSTL15 and SSTL135 need different reference voltages")
    .to_string();
    assert!(error.contains("bank 4"), "{error}");
}

/// Every bank with a selectable voltage gets one: the voltage its pads ask
/// for, or `NONE` when no pad uses it, as Radiant writes.
#[test]
fn every_bank_gets_its_voltage_or_none() {
    use skalp_place_route::device::nexus::prjoxide_graph::load_tiletype;
    use skalp_place_route::device::nexus::prjoxide_load::load_tilegrid;

    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_bus_pins.sk", "Bus");
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the LED counter should place and route");

    // The LEDs' bank holds 3V3; every other bank with a voltage setting
    // must hold NONE, which Radiant writes and the all-zero state is not
    let variant = NexusVariant::Lfcpnx100;
    let tiles = load_tilegrid(&db, variant).unwrap();
    let mut checked = 0;
    for tile in &tiles {
        let Some(rest) = tile.tiletype.strip_prefix("BANKREF") else {
            continue;
        };
        let bank: String = rest.chars().take_while(char::is_ascii_digit).collect();
        let Some(data) = load_tiletype(&db, variant.prjoxide_family(), &tile.tiletype).unwrap()
        else {
            continue;
        };
        let setting = format!("BANK{bank}.VCC");
        let Some(none) = data.enum_option(&setting, "NONE") else {
            continue;
        };
        let state = |option: &str| -> bool {
            let bits: Vec<_> = data
                .enum_option(&setting, option)
                .unwrap()
                .iter()
                .map(|b| {
                    (
                        tile.start_frame + b.frame as u32,
                        tile.start_bit + b.bit as u32,
                    )
                })
                .collect();
            let values = skalp_place_route::device::nexus::prjoxide_pack::read_frame_bits(
                &db,
                &result.bitstream.data,
                &bits,
            )
            .unwrap();
            !bits.is_empty() && values.iter().all(|&v| v)
        };
        assert!(!none.is_empty(), "{setting}.NONE has bits of its own");
        assert!(
            state("NONE") || state("3V3"),
            "bank {bank} has neither its LED voltage nor NONE"
        );
        checked += 1;
    }
    assert_eq!(checked, 5, "banks 0, 1, 2, 6 and 7 have a voltage setting");
}

/// How many tiles of the device have `option` of the enum `setting` (a
/// setting name ending, such as `SEIO18.VREF_LVSTL`, matched on every PIO of
/// every tile) fully set in `bitstream`
fn tiles_with_option(
    db: &std::path::Path,
    bitstream: &[u8],
    setting_suffix: &str,
    option: &str,
) -> usize {
    use skalp_place_route::device::nexus::prjoxide_graph::load_tiletype;
    use skalp_place_route::device::nexus::prjoxide_load::load_tilegrid;
    let variant = NexusVariant::Lfcpnx100;
    let tiles = load_tilegrid(db, variant).unwrap();
    let mut types = std::collections::HashMap::new();
    // every (tile, setting) whose option has bits: its bits and their inversions,
    // read from one parse of the bitstream (the device has thousands of tiles).
    // Settings that share their bits (the two slices of a pair have one clock
    // mux) count once.
    let mut candidates: Vec<(usize, Vec<bool>)> = Vec::new();
    let mut bits = Vec::new();
    let mut seen = std::collections::HashSet::new();
    for tile in &tiles {
        let data = types.entry(tile.tiletype.clone()).or_insert_with(|| {
            load_tiletype(db, variant.prjoxide_family(), &tile.tiletype).unwrap()
        });
        let Some(data) = data.as_ref() else {
            continue;
        };
        for (setting, _) in data.enums() {
            if !setting.ends_with(setting_suffix) {
                continue;
            }
            let Some(option_bits) = data.enum_option(setting, option) else {
                continue;
            };
            if option_bits.is_empty() {
                continue;
            }
            let tile_bits: Vec<(u32, u32)> = option_bits
                .iter()
                .map(|b| {
                    (
                        tile.start_frame + b.frame as u32,
                        tile.start_bit + b.bit as u32,
                    )
                })
                .collect();
            if !seen.insert(tile_bits.clone()) {
                continue;
            }
            candidates.push((bits.len(), option_bits.iter().map(|b| b.invert).collect()));
            bits.extend(tile_bits);
        }
    }
    if bits.is_empty() {
        return 0;
    }
    let values =
        skalp_place_route::device::nexus::prjoxide_pack::read_frame_bits(db, bitstream, &bits)
            .unwrap();
    // an inverted bit is part of the option when it is clear
    candidates
        .iter()
        .filter(|(start, inverts)| {
            inverts
                .iter()
                .enumerate()
                .all(|(k, &invert)| values[start + k] != invert)
        })
        .count()
}

/// An LVSTL_I output and a bidirectional pad made from a vendor `BB` buffer
/// get Radiant's LVSTL settings: the 10 mA LVSTL_I drive on both, the
/// internal reference on the pad that reads, and the bank's DIFF_IO.
#[test]
fn lvstl_output_and_bidirectional_pads_get_radiants_settings() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_lvstl_bidir.sk", "LvstlBidir");
    let bidir: Vec<_> = netlist
        .cells
        .iter()
        .filter(|c| c.path == "top.dq_iobuf")
        .collect();
    assert_eq!(bidir.len(), 1, "the BB becomes the port's pad");
    assert_eq!(
        bidir[0]
            .parameters
            .get(skalp_lir::gate_netlist::OE_ACTIVE_LOW_PARAM)
            .map(String::as_str),
        Some("1"),
        "the BB's T input is a tristate control"
    );
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("LVSTL pads should build");
    assert!(result.routing.success);
    let data = &result.bitstream.data;
    assert_eq!(tiles_with_option(&db, data, "SEIO18.DRIVE_LVSTL", "10"), 2);
    assert_eq!(
        tiles_with_option(&db, data, "SEIO18.VREF_LVSTL", "VREF_INT"),
        1
    );
    assert_eq!(tiles_with_option(&db, data, "BANK3.DIFF_IO", "ON"), 1);
    assert_eq!(tiles_with_option(&db, data, "BANK3.LVSTL", "LVSTL_I"), 1);

    // The bank's input reference generator is placed in bank 3 and turned
    // on; its seven level pins are routed (a pin left unrouted would fail
    // the routing)
    let generator = netlist
        .cells
        .iter()
        .find(|c| skalp_place_route::device::nexus::ivref::is_vref_generator(c))
        .expect("the DQSBUF_IVREF instance reaches the netlist");
    assert_eq!(
        result.placement.placements[&generator.id].bel_type,
        skalp_place_route::device::BelType::VrefGen
    );
    assert_eq!(tiles_with_option(&db, data, "BANK3.IVREF", "ON"), 1);
    assert_eq!(tiles_with_option(&db, data, "BANK4.IVREF", "ON"), 0);
}

/// The vendor-neutral ways to set an LVSTL input's reference: a fixed
/// level on the pad (`vref: 49`), and the INPUT_REFERENCE primitive whose
/// level the design drives. Each puts the bank's generator in use, with its
/// level routed.
#[test]
fn vendor_neutral_input_references_build() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    for (fixture, top) in [
        ("nexus_lvstl_pad_vref.sk", "LvstlPadVref"),
        ("nexus_input_reference.sk", "LvstlTrainedVref"),
    ] {
        let netlist = netlist_with_pads(fixture, top);
        let result = skalp_place_route::pnr::place_and_route_nexus_real(
            &netlist,
            NexusVariant::Lfcpnx100,
            PnrConfig::default(),
            &db,
        )
        .unwrap_or_else(|e| panic!("{fixture}: {e}"));
        assert!(result.routing.success, "{fixture}: routing");
        let generators = result
            .placement
            .placements
            .values()
            .filter(|loc| loc.bel_type == skalp_place_route::device::BelType::VrefGen)
            .count();
        assert_eq!(generators, 1, "{fixture}: one generator placed");
        let data = &result.bitstream.data;
        assert_eq!(
            tiles_with_option(&db, data, "BANK3.IVREF", "ON"),
            1,
            "{fixture}"
        );
        assert_eq!(
            tiles_with_option(&db, data, "SEIO18.VREF_LVSTL", "VREF_INT"),
            1,
            "{fixture}"
        );
    }
}

/// The ADC: placed on its site with its settings, its converter clock from
/// the lower right PLL's CLKOS4, its fabric clock on the clock network, and
/// the ADC input switch of each pad it measures turned on.
#[test]
fn the_adc_builds_with_its_clocks_and_inputs() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let mut netlist = netlist_with_pads("nexus_adc.sk", "NexusAdc");
    // The CLI drops ports hierarchical synthesis promotes for child instances
    let names: Vec<String> = netlist.nets.iter().map(|n| n.name.clone()).collect();
    let real_port = |net: &skalp_lir::GateNetId| {
        let name = &names[net.0 as usize];
        name.starts_with("top.clk") || name.starts_with("top.led")
    };
    netlist.inputs.retain(real_port);
    netlist.outputs.retain(real_port);
    netlist.cells.retain(|c| {
        !(c.cell_type.ends_with("_OB") || c.cell_type.ends_with("_IB"))
            || c.parameters.contains_key("LOC")
    });
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the ADC design should place, route and emit");
    assert!(result.routing.success);
    let adcs = result
        .placement
        .placements
        .values()
        .filter(|loc| loc.bel_type == skalp_place_route::device::BelType::Adc)
        .count();
    assert_eq!(adcs, 1, "the ADC is placed on its site");
    let data = &result.bitstream.data;
    assert_eq!(tiles_with_option(&db, data, "ADC.OMB", "UNIPOLAR"), 1);
    assert_eq!(tiles_with_option(&db, data, "ADC.VREFBSEL", "EXTERNAL"), 1);
    assert_eq!(
        tiles_with_option(&db, data, "ADC.VREFBCFG", "1P6_TO_1P8"),
        1
    );
    assert_eq!(tiles_with_option(&db, data, "ADC.ADC_ENP", "ENABLED"), 1);
    // Y6 and AA6, the two pads of channel 6
    assert_eq!(
        tiles_with_option(&db, data, "SEIO18.ENADC_IN", "ENABLED"),
        2
    );
}

/// An ADC clocked from a PLL whose CLKOS4 does not reach it is refused.
#[test]
fn an_adc_clocked_from_the_wrong_pll_is_refused() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let mut netlist = netlist_with_pads("nexus_adc.sk", "NexusAdc");
    for cell in &mut netlist.cells {
        if cell.cell_type == "BLACKBOX_PLL_CORE" {
            cell.parameters.insert("LOC".into(), "LLC".into());
        }
    }
    let error = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .map(|_| ())
    .expect_err("only the lower right PLL reaches the ADC")
    .to_string();
    assert!(error.contains("LRC"), "{error}");
}

/// An LVSTL input in a bank whose input reference generator is unused
/// would read 1 whatever its pin does, so the build is refused.
#[test]
fn lvstl_inputs_without_a_reference_generator_are_refused() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_lvstl_no_reference.sk", "LvstlNoReference");
    let error = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect_err("an LVSTL input with no reference")
    .to_string();
    assert!(
        error.contains("nothing sets the bank's input reference"),
        "{error}"
    );
}

/// A bank has one VCCIO: pads in it that need different voltages are
/// refused, naming the bank.
#[test]
fn mixed_bank_voltages_are_refused() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_mixed_bank_voltages.sk", "MixedBankVoltages");
    let error = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect_err("LVCMOS33 and LVCMOS25 need different bank voltages")
    .to_string();
    assert!(error.contains("different bank voltages"), "{error}");
}

/// A copy of the device database (links to its files) whose base addresses
/// add a large RAM region for each CertusPro-NX large RAM site: its own
/// database has none yet.
fn database_with_large_ram_regions(db: &std::path::Path) -> tempfile::TempDir {
    let copy = tempfile::tempdir().unwrap();
    let link = |from: &std::path::Path, to: &std::path::Path| {
        #[cfg(unix)]
        std::os::unix::fs::symlink(from, to).unwrap();
        #[cfg(windows)]
        if from.is_dir() {
            std::os::windows::fs::symlink_dir(from, to).unwrap();
        } else {
            std::os::windows::fs::symlink_file(from, to).unwrap();
        }
    };
    let entries = |dir: &std::path::Path| -> Vec<std::path::PathBuf> {
        std::fs::read_dir(dir)
            .unwrap()
            .map(|e| e.unwrap().path())
            .collect()
    };
    for entry in entries(db) {
        let name = entry.file_name().unwrap();
        if name != "LFCPNX" {
            link(&entry, &copy.path().join(name));
        }
    }
    let family = copy.path().join("LFCPNX");
    let device = family.join("LFCPNX-100");
    std::fs::create_dir_all(&device).unwrap();
    for entry in entries(&db.join("LFCPNX")) {
        let name = entry.file_name().unwrap();
        if name != "LFCPNX-100" {
            link(&entry, &family.join(name));
        }
    }
    for entry in entries(&db.join("LFCPNX").join("LFCPNX-100")) {
        let name = entry.file_name().unwrap();
        if name != "baseaddr.json" {
            link(&entry, &device.join(name));
        }
    }
    let mut base: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(db.join("LFCPNX/LFCPNX-100/baseaddr.json")).unwrap(),
    )
    .unwrap();
    let sites = [
        "R21C158", "R41C158", "R57C158", "R1C90", "R1C105", "R1C110", "R1C125",
    ];
    for (slot, site) in sites.iter().enumerate() {
        base["regions"][format!("LRAM_CORE_{site}")] = serde_json::json!({
            "abits": 17,
            "addr": 0x2E20_0000u32 + slot as u32 * 0x2_0000,
        });
    }
    std::fs::write(device.join("baseaddr.json"), base.to_string()).unwrap();
    copy
}

/// A 16K x 32 memory goes into a large RAM, which places, routes, and has
/// its contents written to its site's region of the configuration bus.
#[test]
fn large_ram_builds_a_bitstream_with_its_contents() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_lram_preload_check.sk", "LramPreloadCheck");
    let rams: Vec<_> = netlist
        .cells
        .iter()
        .filter(|c| c.ram_ports().is_some())
        .collect();
    assert_eq!(rams.len(), 1, "the 16K x 32 memory takes one large RAM");
    assert_eq!(rams[0].cell_type, "PDPSC512K");

    // The device's own data has no address for the contents yet
    let refused = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    );
    if let Err(e) = refused {
        assert!(e.to_string().contains("LRAM_CORE_R"), "{e}");
    }

    let with_regions = database_with_large_ram_regions(&db);
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        with_regions.path(),
    )
    .unwrap();
    assert!(result.routing.success);

    let bus = skalp_place_route::device::nexus::prjoxide_pack::read_bus_config(
        with_regions.path(),
        &result.bitstream.data,
    )
    .expect("the bitstream parses");
    let lram: Vec<_> = bus.iter().filter(|&&(a, _)| a >> 24 == 0x2E).collect();
    assert!(!lram.is_empty(), "the contents are written");
    let first = lram.iter().map(|&&(a, _)| a).min().unwrap();
    assert_eq!(first & 0x1_FFFF, 0, "the contents start a region");
    assert!(
        (0x2E20_0000..0x2E2E_0000).contains(&first),
        "the contents go to a site's region: {first:#x}"
    );
    assert!(
        lram.iter().all(|&&(a, _)| a - first < 0x1_4000),
        "one site's contents"
    );
    assert!(lram.iter().any(|&&(_, byte)| byte != 0));
}

/// Registers on the falling edge of the oscillator: their slices take the
/// clock inverted (`CLKMUX` `INV`), no slice mixes them with rising-edge
/// ones, and the paths between the edges are timed against half a period.
#[test]
fn falling_edge_registers_build_with_the_slice_clock_inverted() {
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    let netlist = netlist_with_pads("nexus_falling_edge.sk", "NexusFallingEdge");
    let falling = netlist
        .cells
        .iter()
        .filter(|c| skalp_lir::gate_netlist::ff_clock_falling(c))
        .count();
    assert_eq!(falling, 8, "the eight `half` registers");
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("falling-edge registers should place, route and emit");
    assert!(result.routing.success);
    let data = &result.bitstream.data;
    let inverted = tiles_with_option(&db, data, "CLKMUX", "INV");
    assert!(
        (1..=8).contains(&inverted),
        "{inverted} tiles with an inverted slice clock"
    );

    let timing = result.timing.expect("the real flow reports timing");
    let period = 1000.0 / timing.target_frequency;
    // The counter's paths into the falling-edge registers have half the
    // period, so they are the worst slack of the design
    let worst = timing.critical_paths.first().expect("paths are timed");
    assert!(
        worst.required < period / 2.0 + 1e-9,
        "half a period: {worst:?}"
    );
    let hold = timing.hold.expect("hold is checked");
    assert_eq!(hold.violations, 0, "{:?}", hold.paths.first());
}

/// Placing and routing a netlist again from the run before keeps every
/// cell, every clock route and every route, so the bitstream is the same
/// and the second run skips the searches
#[test]
fn a_rerun_of_the_same_netlist_keeps_everything() {
    let Some(db) = find_database() else {
        eprintln!("prjoxide database not found; skipping");
        return;
    };
    let netlist = ncl_hold_netlist();
    let (first, rerun) = skalp_place_route::pnr::place_and_route_nexus_real_from(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
        None,
    )
    .expect("the design should place and route");
    let (second, _) = skalp_place_route::pnr::place_and_route_nexus_real_from(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
        Some(rerun),
    )
    .expect("the design should place and route again");
    assert!(second.routing.success);
    assert_eq!(first.placement.placements, second.placement.placements);
    assert_eq!(first.bitstream.data, second.bitstream.data);
    let (a, b) = (first.timing.unwrap(), second.timing.unwrap());
    assert_eq!(a.design_frequency, b.design_frequency);
}

/// A run told to leave its bitstream and routed netlist for later returns
/// its timing without them, and writing them afterwards gives what a run
/// that writes them itself gives
#[test]
fn outputs_left_for_later_are_the_outputs_of_the_run() {
    let Some(db) = find_database() else {
        eprintln!("prjoxide database not found; skipping");
        return;
    };
    let netlist = ncl_hold_netlist();
    let (whole, _) = skalp_place_route::pnr::place_and_route_nexus_real_from(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
        None,
    )
    .expect("the design should place and route");
    let config = PnrConfig {
        defer_outputs: true,
        ..PnrConfig::default()
    };
    let (mut later, mut rerun) = skalp_place_route::pnr::place_and_route_nexus_real_from(
        &netlist,
        NexusVariant::Lfcpnx100,
        config,
        &db,
        None,
    )
    .expect("the design should place and route");
    assert!(later.routing.success);
    assert!(later.bitstream.data.is_empty() && later.routed.is_none());
    let (a, b) = (
        whole.timing.as_ref().unwrap(),
        later.timing.as_ref().unwrap(),
    );
    assert_eq!(a.design_frequency, b.design_frequency);
    assert_eq!(a.bundles.len(), b.bundles.len());

    rerun.write_outputs(&mut later).expect("the outputs");
    assert!(!later.bitstream.data.is_empty());
    assert_eq!(whole.bitstream.data, later.bitstream.data);
    let (a, b) = (whole.routed.unwrap(), later.routed.take().unwrap());
    assert_eq!(a.netlist.cells.len(), b.netlist.cells.len());
    assert_eq!(
        serde_json::to_string(&a.delays).unwrap(),
        serde_json::to_string(&b.delays).unwrap()
    );
    assert_eq!(
        serde_json::to_string(&a.routes).unwrap(),
        serde_json::to_string(&b.routes).unwrap()
    );
    assert_eq!(
        serde_json::to_string(&a.placements).unwrap(),
        serde_json::to_string(&b.placements).unwrap()
    );
    // Written once: a second call leaves the result as it is
    rerun
        .write_outputs(&mut later)
        .expect("nothing left to write");
    assert!(later.routed.is_none());
    assert_eq!(whole.bitstream.data, later.bitstream.data);
}

/// The placement a run saves names every cell it placed, the copies of a
/// constant's driver it made after placing among them, so a run that starts
/// from this one's routed netlist and placement puts nothing anywhere new
#[test]
fn a_saved_placement_names_the_copies_made_after_placing() {
    use skalp_lir::gate_netlist::{Cell, CellId, GateNet, GateNetId};
    let Some(db) = find_database() else {
        eprintln!("prjoxide database not found; skipping");
        return;
    };
    // The blinker, and 80 more of its flip-flops with constant data: more
    // loads than one copy of the constant's driver serves
    let mut netlist = netlist_with_pads("nexus_blinker.sk", "Blinker");
    let flip_flop = netlist
        .cells
        .iter()
        .find(|c| c.clock.is_some() && c.inputs.len() == 1)
        .expect("the blinker has a plain flip-flop")
        .clone();
    let zero = netlist.add_net(GateNet::new(GateNetId(0), "zero".to_string()));
    let mut tie = Cell::new_comb(
        CellId(0),
        "TIE0_X1".to_string(),
        flip_flop.library.clone(),
        0.0,
        "top.tie".to_string(),
        Vec::new(),
        vec![zero],
    );
    tie.function = Some(skalp_lir::CellFunction::TieLow);
    netlist.add_cell(tie);
    for i in 0..80 {
        let q = netlist.add_net(GateNet::new(GateNetId(0), format!("held_{i}")));
        let mut cell = flip_flop.clone();
        cell.path = format!("top.held_{i}");
        cell.inputs = vec![zero];
        cell.outputs = vec![q];
        netlist.add_cell(cell);
    }

    let dir = tempfile::tempdir().unwrap();
    let saved = dir.path().join("placement.json");
    let config = PnrConfig {
        save_placement: Some(saved.clone()),
        ..PnrConfig::default()
    };
    let first = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        config,
        &db,
    )
    .expect("the design should place and route");
    let routed = first
        .routed
        .expect("a real-device run keeps its netlist")
        .netlist;
    let placed_paths: std::collections::BTreeSet<&str> = first
        .placement
        .placements
        .keys()
        .filter_map(|&id| Some(routed.get_cell(id)?.path.as_str()))
        .collect();
    let copies = placed_paths.iter().filter(|p| p.contains("__rep")).count();
    assert!(copies >= 2, "the constant's driver got {copies} copies");
    let text = std::fs::read_to_string(&saved).unwrap();
    let cells: Vec<(String, serde_json::Value)> = serde_json::from_str(&text).unwrap();
    let saved_paths: std::collections::BTreeSet<&str> =
        cells.iter().map(|(path, _)| path.as_str()).collect();
    assert_eq!(saved_paths, placed_paths);

    // From the routed netlist and that file, every cell is where it was
    let config = PnrConfig {
        load_placement: Some(saved),
        ..PnrConfig::default()
    };
    let second = skalp_place_route::pnr::place_and_route_nexus_real(
        &routed,
        NexusVariant::Lfcpnx100,
        config,
        &db,
    )
    .expect("the routed netlist should place and route");
    let again = second.routed.expect("its netlist").netlist;
    let by_path = |netlist: &GateNetlist, result: &skalp_place_route::PlacementResult| {
        result
            .placements
            .iter()
            .filter_map(|(&id, &loc)| Some((netlist.get_cell(id)?.path.clone(), loc)))
            .collect::<std::collections::BTreeMap<_, _>>()
    };
    assert_eq!(
        by_path(&routed, &first.placement),
        by_path(&again, &second.placement)
    );
}

/// The hard PCIe controller, its SERDES quad and the quad's reference clock
/// mux: each on its site, the hard-wired clocks left to their wires, the
/// serial pads straight to the ports, the controller's user clock routed to
/// the fabric, the controller's link mode in its tile and its registers on
/// the configuration bus, the quad's lanes in PCIe mode.
#[test]
fn the_pcie_controller_builds_with_its_serdes_quad() {
    use skalp_place_route::device::nexus::prjoxide_load::hard_block_base_address;
    let Some(db) = find_database() else {
        eprintln!("PRJOXIDE_DB not found — skipping");
        return;
    };
    if !db.join("LFCPNX/primitive_ports.json").exists() {
        eprintln!("no PCIe port data in this database — skipping");
        return;
    }
    let mut netlist = netlist_with_pads("nexus_pcie.sk", "NexusPcie");
    let names: Vec<String> = netlist.nets.iter().map(|n| n.name.clone()).collect();
    let real_port = |net: &skalp_lir::GateNetId| {
        let name = &names[net.0 as usize];
        ["top.clk", "top.led", "top.beat", "top.rx", "top.tx"]
            .iter()
            .any(|p| name.starts_with(p))
    };
    netlist.inputs.retain(real_port);
    netlist.outputs.retain(real_port);
    let result = skalp_place_route::pnr::place_and_route_nexus_real(
        &netlist,
        NexusVariant::Lfcpnx100,
        PnrConfig::default(),
        &db,
    )
    .expect("the PCIe design should place, route and emit");
    assert!(result.routing.success);
    let blocks = result
        .placement
        .placements
        .values()
        .filter(|loc| loc.bel_type == skalp_place_route::device::BelType::HardIp)
        .count();
    assert_eq!(blocks, 3, "controller, quad and mux each on a site");
    // The controller's user clock reaches its flip-flops
    let controller = netlist
        .cells
        .iter()
        .find(|c| c.cell_type == "BLACKBOX_PCIELL")
        .expect("the controller");
    let user_clock = (0..controller.outputs.len())
        .find(|&i| controller.blackbox_pin(true, i) == Some("LINK0_CKUSRO"))
        .map(|i| controller.outputs[i])
        .expect("the user clock output");
    let route = result
        .routing
        .routes
        .get(&user_clock)
        .expect("the user clock is routed");
    assert!(!route.sinks.is_empty() && !route.pips.is_empty());
    let data = &result.bitstream.data;
    assert_eq!(tiles_with_option(&db, data, "MODESEL", "4CH"), 1);
    // Every lane of quad 0 in PCIe mode, and used
    assert_eq!(tiles_with_option(&db, data, "MODESEL", "PCIE"), 4);
    assert_eq!(tiles_with_option(&db, data, "LANE_USED", "ENABLED"), 4);
    assert_eq!(tiles_with_option(&db, data, "QUAD_USED", "ENABLED"), 1);
    // The vendor ID: bytes 2-3 of the register at 0x4040, least significant
    // byte last
    let bus = skalp_place_route::device::nexus::prjoxide_pack::read_bus_config(&db, data)
        .expect("bus writes read back");
    let bus: std::collections::HashMap<u32, u8> = bus.into_iter().collect();
    let base = hard_block_base_address(&db, NexusVariant::Lfcpnx100, "PCIE_LL").expect("base");
    assert_eq!(bus.get(&(base + 0x4043)), Some(&0x34));
    assert_eq!(bus.get(&(base + 0x4042)), Some(&0x12));
    // Every byte of every lane's registers that the device data knows is
    // written
    let registers =
        skalp_place_route::device::nexus::prjoxide_graph::load_iptype(&db, "LFCPNX", "PCS_LANE")
            .expect("loads")
            .expect("the lane IP type");
    let mut known: std::collections::BTreeSet<u32> = registers
        .always_on()
        .iter()
        .map(|b| b.frame as u32)
        .collect();
    for name in registers.word_names() {
        known.extend(
            registers
                .word(name)
                .unwrap_or_default()
                .iter()
                .flatten()
                .map(|b| b.frame as u32),
        );
    }
    for (_, options) in registers.enums() {
        known.extend(options.values().flatten().map(|b| b.frame as u32));
    }
    for lane in 0..4 {
        let lane_base =
            hard_block_base_address(&db, NexusVariant::Lfcpnx100, &format!("PCS_LANE{lane}"))
                .expect("lane base");
        let missing: Vec<u32> = known
            .iter()
            .copied()
            .filter(|o| !bus.contains_key(&(lane_base + o)))
            .collect();
        assert!(missing.is_empty(), "lane {lane}: {missing:x?}");
    }
}
