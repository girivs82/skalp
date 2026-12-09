//! LPDDR4 DFI controller (`skalp::memory::lpddr4_dfi_controller`) with the
//! Nexus DFI PHY (`skalp::memory::dfi_lpddr4_nexus_phy`), built for a Nexus
//! device so the PHY's DDR primitives (ECLKSYNC, ECLKDIV, DDRDLL, DQSBUF,
//! x4 gearing, delays) come from the family's simulation models, and the
//! LPDDR4 channel model, run end to end at 1066 Mbps: init, training
//! through DFI (write leveling, read gate, read eye, write DQ, VREF(DQ)) and two passes
//! of traffic compared against their data. The channel model checks JEDEC
//! command timing and reports any tick where both ends drive DQ or DQS.

use skalp_testing::testbench::Testbench;

const LIB_FILES: [&str; 3] = [
    "crates/skalp-stdlib/skalp/memory/lpddr4_model.sk",
    "crates/skalp-stdlib/skalp/memory/dfi_lpddr4_nexus_phy.sk",
    "crates/skalp-stdlib/skalp/memory/lpddr4_dfi_controller.sk",
];
const FIXTURE: &str = "tests/fixtures/lpddr4_dfi_nexus_sim.sk";
pub(crate) const TOP: &str = "Lpddr4DfiNexusSim";
pub(crate) const DEVICE: &str = "lfcpnx-100";

/// Simulation ticks (117.1875 ps) per tCK at 1066 Mbps
const TICKS_PER_CK: u64 = 16;

/// Trained settings with no skew, in 12.5 ps delay steps (a tick is 9.375
/// steps) and, for the gate, eighths of a tCK from the controller's `rddata_en`.
struct Nominal {
    /// write leveling: the DQS delay starts half a tCK before CK, so the
    /// edge comes half a tCK less this many steps of the models' fixed DQS
    /// path delay ahead of CK
    wl_before_half_ck: f64,
    gate: f64,
    /// read and write DQ delays (128 = the DQS buffer's middle)
    rd: f64,
    wdq: f64,
    /// the read and write DQ sweeps (128 +- 64 steps, 1.6 ns) reach a failing
    /// delay: they do while a bit is shorter than the sweep. Where it is longer
    /// (400 Mbps) the whole sweep passes and training takes its middle
    sweep_finds_edges: bool,
}

/// [`Nominal`] at `ck_ticks` per tCK. The DQ delays come from the models'
/// eye, clipped by the sweep: measured once per rate, they pin training's
/// result against regressions.
fn nominal(ck_ticks: u64) -> Nominal {
    let (rd, wdq, sweep_finds_edges) = match ck_ticks {
        TICKS_PER_CK => (110.0, 132.0, true),
        22 => (114.0, 118.0, true),
        42 => (128.0, 128.0, false),
        _ => panic!("no nominal settings for {ck_ticks} ticks per tCK"),
    };
    Nominal {
        wl_before_half_ck: 15.0,
        gate: 31.0,
        rd,
        wdq,
        sweep_finds_edges,
    }
}

fn path(rel: &str) -> String {
    format!("{}/{}", env!("CARGO_MANIFEST_DIR"), rel)
}

/// The library files and the fixture as one source, with the fixture's top
/// generics set from `generics`
pub(crate) fn combined_source(generics: &[(&str, u64)]) -> String {
    let mut src = String::new();
    for f in LIB_FILES.iter().chain([FIXTURE].iter()) {
        let text = std::fs::read_to_string(path(f)).expect("read source");
        for line in text.lines() {
            if !line.trim_start().starts_with("use skalp::") {
                src.push_str(line);
                src.push('\n');
            }
        }
    }
    let top = src
        .find(&format!("entity {TOP}<"))
        .expect("fixture top entity");
    for (name, value) in generics {
        let key = format!("const {name}: nat = ");
        let at = top + src[top..].find(&key).expect("generic") + key.len();
        let end = at
            + src[at..]
                .find(|c: char| !c.is_ascii_digit())
                .expect("generic value");
        src.replace_range(at..end, &value.to_string());
    }
    src
}

struct Variant {
    name: &'static str,
    /// DRAM read DQS delay (tDQSCK), in ticks
    dqsck: u64,
    /// read DQ behind DQS at the DRAM, in ticks
    dq_skew: u64,
    /// board delay of each byte lane's DQS and DQ behind CK, in ticks
    wr_skew: [u64; 2],
    /// further board delay of each byte lane's DQ behind its DQS, in ticks
    wr_dq_skew: [u64; 2],
    n_bursts: u64,
    /// simulation ticks per tCK (even); TICKS_PER_CK is 1066 Mbps
    ck_ticks: u64,
    /// entities simulated at gate level (synthesized for the device, their
    /// vendor primitives running the models); none: all behavioural
    gate_level: &'static [&'static str],
    /// board delay of CK and the command pins behind the PHY's pins, in ticks
    ca_late: u64,
    /// the controller's TPHY_WRLAT_ADJ
    wr_adj: u64,
    /// ticks the DQ drivers take to turn on at the pins after the PHY's
    /// output enable (undriven DQ reads 0 at the DRAM, as its ODT pulls it low)
    dq_oe_late: u64,
    /// MR14 levels (0.4 % of VDDQ) the DRAM's write receivers work at
    vref_ok: (u64, u64),
    /// the controller's VREF training write/read-back rounds per level
    vref_reps: u64,
    /// the PHY's write per-bit deskew (BIT_DESKEW)
    bit_deskew: u64,
    /// the PHY's DQS output delay (DQS_OUT_DELAY), in steps
    dqs_out_delay: u64,
    /// the PHY's automatic DQS output delay (DQS_AUTO)
    dqs_auto: u64,
    /// the DQ pins (bit k: DQ k) whose writes reach the DRAM later than the
    /// others, and by how many ticks
    dq_late: (u64, u64),
    /// a read gate sweep miss: gate training read `gate_miss` (from 1) reaches
    /// lane 0 with DQ0 inverted; 0: none
    gate_miss: u64,
    /// the PHY's write preamble (WR_PRE_TOGGLE): 1 toggles, as JESD209-4 has it; 0 holds
    /// DQS low, which the channel model must report (39)
    wr_pre_toggle: u64,
}

const STATUS: [&str; 23] = [
    "ctrl_state",
    "gen_state",
    "dll_lock",
    "init_done",
    "train_fail",
    "wrlvl_fail",
    "gate_fail",
    "lvl_fail",
    "wdq_fail",
    "wl0",
    "wl1",
    "gate0",
    "gate1",
    "rdly0",
    "rdly1",
    "wdq0",
    "wdq1",
    "m_errors",
    "m_err_code",
    "m_err_cycle",
    "passes",
    "reads_ok",
    "phyupd_count",
];

async fn status(tb: &mut Testbench) -> String {
    let mut s = String::new();
    for name in STATUS {
        s += &format!(" {name}={}", tb.get_u64(name).await);
    }
    s
}

async fn run(v: Variant) {
    let src = combined_source(&[
        ("DQSCK_CLKS", v.dqsck),
        ("DQ_SKEW_CLKS", v.dq_skew),
        ("N_BURSTS", v.n_bursts),
        ("WR_SKEW0_CLKS", v.wr_skew[0]),
        ("WR_SKEW1_CLKS", v.wr_skew[1]),
        ("WR_DQ_SKEW0_CLKS", v.wr_dq_skew[0]),
        ("WR_DQ_SKEW1_CLKS", v.wr_dq_skew[1]),
        ("CK_TICKS", v.ck_ticks),
        ("CA_LATE_TICKS", v.ca_late),
        ("WR_ADJ", v.wr_adj),
        ("DQ_OE_LATE_TICKS", v.dq_oe_late),
        ("VREF_OK_LO", v.vref_ok.0),
        ("VREF_OK_HI", v.vref_ok.1),
        ("VREF_REPS", v.vref_reps),
        ("BIT_DESKEW", v.bit_deskew),
        ("DQS_OUT_DELAY", v.dqs_out_delay),
        ("DQS_AUTO", v.dqs_auto),
        ("DQ_LATE_MASK", v.dq_late.0),
        ("DQ_LATE_TICKS", v.dq_late.1),
        ("GATE_MISS", v.gate_miss),
        ("WR_PRE_TOGGLE", v.wr_pre_toggle),
    ]);
    let dir = std::env::temp_dir().join(format!("skalp_lpddr4_nexus_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join(format!("{}.sk", v.name));
    std::fs::write(&file, src).unwrap();

    let mut tb = if v.gate_level.is_empty() {
        Testbench::behavioral_for_device(file.to_str().unwrap(), TOP, DEVICE).await
    } else {
        Testbench::gate_level_dut_for_device(file.to_str().unwrap(), TOP, DEVICE, v.gate_level)
            .await
    }
    .expect("build testbench");
    tb.set_capture_waveforms(false);

    let verbose = std::env::var("SKALP_NEXUS_SIM_TRACE").is_ok();
    let mut ticks = 0u64;
    while tb.get_u64("done").await == 0 {
        // init and training take a fixed number of clocks: the bound scales with tCK
        if ticks >= 20_000_000 * v.ck_ticks / TICKS_PER_CK {
            panic!(
                "{}: not done after {ticks} ticks:{}",
                v.name,
                status(&mut tb).await
            );
        }
        tb.clock_signal("sim_tick", 50_000).await;
        ticks += 50_000;
        if verbose {
            eprintln!("{} @{ticks}:{}", v.name, status(&mut tb).await);
        }
    }
    let n = v.name;
    macro_rules! get {
        ($s:expr) => {
            tb.get_u64($s).await
        };
    }
    // the gate sweep's pass map (bit 63 - k: setting k); a miss is injected on the burst for
    // setting gate_miss - 1, which must fail
    let gate_map0 = get!("gate_map0");
    eprintln!("{n}: lane 0 gate map {gate_map0:016X}");
    if v.gate_miss != 0 {
        assert_eq!(
            (gate_map0 >> (64 - v.gate_miss)) & 1,
            0,
            "{n}: the injected miss, gate map {gate_map0:016X}"
        );
    }

    let errors = get!("m_errors");
    if v.wr_pre_toggle == 0 {
        // the model must catch the static preamble: the first error is 39
        assert_ne!(errors, 0, "{n}: a write preamble held low was not reported");
        assert_eq!(get!("m_err_code"), 39, "{n}: first model error");
        return;
    }
    assert_eq!(
        errors,
        0,
        "{n}: model error code {} at tick {}",
        get!("m_err_code"),
        get!("m_err_cycle")
    );
    assert_eq!(get!("m_contention"), 0, "{n}: bus contention");
    assert_eq!(get!("m_t_ck"), v.ck_ticks, "{n}: tCK");

    assert_eq!(get!("dll_lock"), 1, "{n}: DLL lock");
    assert_eq!(get!("init_done"), 1, "{n}");
    // DQS_AUTO raises a strobe's output delay in one PHY update window between leveling
    // rounds; nothing else asks for one
    let raised =
        v.dqs_auto != 0 && (get!("dqs0") > v.dqs_out_delay || get!("dqs1") > v.dqs_out_delay);
    // VREF(DQ) training: one MR14 write per code swept and one for the code chosen; a second
    // write leveling round (after a PHY update window) enters and leaves leveling with MR2
    let vx = crate::lpddr4_vref::expected(v.vref_ok.0, v.vref_ok.1);
    assert_eq!(
        get!("m_n_mrw"),
        14 + vx.n_codes + 1 + 2 * u64::from(raised),
        "{n}: MRW count"
    );
    assert_eq!(
        get!("wl_relevels"),
        u64::from(raised),
        "{n}: write leveling rounds after an update"
    );
    assert_eq!(get!("vref_map"), vx.map, "{n}: VREF codes passed");
    assert_eq!(get!("vref_win"), vx.win, "{n}: VREF passing run");
    assert_eq!(get!("vref"), vx.mr14, "{n}: MR14 after VREF training");
    assert_eq!(get!("m_n_zq"), 1, "{n}: ZQ calibrations");
    assert_eq!(get!("m_n_mrr"), 2, "{n}: MRR count");
    assert_eq!(get!("mr5"), 0xFF, "{n}: MR5 (manufacturer)");
    assert_eq!(get!("mr8"), 0x10, "{n}: MR8 (density/IO)");

    assert_eq!(get!("train_fail"), 0, "{n}: training");
    assert_eq!(get!("wrlvl_fail"), 0, "{n}: write leveling");
    assert_eq!(get!("gate_fail"), 0, "{n}: read gate");
    assert_eq!(get!("lvl_fail"), 0, "{n}: read eye");
    assert_eq!(get!("wdq_fail"), 0, "{n}: write DQ training");

    // Trained settings against the skews. The nominal settings are those of the
    // primitive models with no skew (see [`Nominal`]); a tick is 117.1875 ps, a delay step
    // 12.5 ps and a gate setting an eighth of a tCK. Write leveling and write DQ move
    // WL_STEP / WDQ_STEP = 4 steps per event.
    let nom = nominal(v.ck_ticks);
    let steps = |ticks: u64| ticks as f64 * 117.1875 / 12.5;
    let near = |got: u64, want: f64, tol: f64, what: &str| {
        assert!(
            (got as f64 - want).abs() <= tol,
            "{n}: {what} {got}, expected {want:.1} +- {tol}"
        );
    };
    for lane in 0..2 {
        // write leveling takes the board delay of the lane's DQS out, and the
        // DQS output delay (whole ticks in the model: nexus_sim_ticks)
        let wl_at = |dqs: u64| {
            steps(v.ck_ticks) / 2.0
                - nom.wl_before_half_ck
                - steps(v.wr_skew[lane])
                - steps((dqs * 109) >> 10)
        };
        // the DQS output delay: DQS_OUT_DELAY or, with DQS_AUTO, raised to half the per-bit
        // sweep (BIT_TOP 124) or 16 steps (DQS_GUARD) short of where leveling found the edge
        // with DQS_OUT_DELAY, whichever is less
        let dqs = get!(["dqs0", "dqs1"][lane]);
        if v.dqs_auto == 0 {
            assert_eq!(dqs, v.dqs_out_delay, "{n}: lane {lane} DQS output delay");
        } else {
            let room = v.dqs_out_delay as f64 + wl_at(v.dqs_out_delay) - 16.0;
            near(
                dqs,
                room.min(62.0).max(v.dqs_out_delay as f64),
                4.0,
                &format!("lane {lane} automatic DQS output delay"),
            );
        }
        let wl = get!(["wl0", "wl1"][lane]);
        near(wl, wl_at(dqs), 4.0, &format!("lane {lane} write leveling"));
        // the gate follows tDQSCK and the command delay
        let gate = get!(["gate0", "gate1"][lane]);
        near(
            gate,
            nom.gate + ((v.dqsck + v.ca_late) * 8) as f64 / v.ck_ticks as f64,
            1.0,
            &format!("lane {lane} gate"),
        );
        // the read sample point follows the read DQ lag behind DQS
        let rd = get!(["rdly0", "rdly1"][lane]);
        near(
            rd,
            nom.rd + steps(v.dq_skew),
            8.0,
            &format!("lane {lane} read delay"),
        );
        // write DQ takes the lane's board DQ delay behind its DQS out: with the
        // lane's write delay or, with per-bit deskew, with each pin's output
        // delay, the lane's write delay staying at the bottom of its sweep (64
        // steps below the middle), the DQS output delay added and each pin's
        // late board delay taken out
        let wdq = get!(["wdq0", "wdq1"][lane]);
        if v.bit_deskew == 0 {
            near(
                wdq,
                nom.wdq - steps(v.wr_dq_skew[lane]),
                4.0,
                &format!("lane {lane} write DQ delay"),
            );
        } else {
            assert_eq!(wdq, 64, "{n}: lane {lane} write DQ delay");
            assert_eq!(
                get!(["bit_fail0", "bit_fail1"][lane]),
                0,
                "{n}: lane {lane} per-bit deskew"
            );
            let pos = get!(["bit_pos0", "bit_pos1"][lane]);
            for pin in 0..8 {
                let late = (v.dq_late.0 >> (8 * lane + pin)) & 1 == 1;
                // the model delays DQS by whole ticks
                let want = nom.wdq - 64.0 + steps((dqs * 109) >> 10)
                    - steps(v.wr_dq_skew[lane])
                    - if late { steps(v.dq_late.1) } else { 0.0 };
                near(
                    (pos >> (8 * pin)) & 0xFF,
                    want,
                    6.0,
                    &format!("lane {lane} DQ {pin} output delay"),
                );
            }
        }
    }

    assert_eq!(
        get!("phyupd_count"),
        u64::from(raised),
        "{n}: PHY update windows"
    );

    // the write DQ sweep went through failing delays where a bit is shorter than it, and
    // nothing failed after it
    let viol_init = get!("m_dq_viol_init");
    assert_eq!(
        viol_init > 0,
        nom.sweep_finds_edges,
        "{n}: write DQ sweep saw a failing delay ({viol_init} DQ timing errors)"
    );
    assert_eq!(
        get!("m_dq_viol"),
        viol_init,
        "{n}: DQ timing after training"
    );

    let bursts = v.n_bursts;
    assert_eq!(get!("passes"), 2, "{n}");
    assert_eq!(get!("mismatches"), 0, "{n}: data mismatches");
    assert_eq!(get!("reads_ok"), bursts * 2 * 2, "{n}: reads");
    let train_writes = get!("m_n_wr_init");
    assert_eq!(get!("m_n_wr") - train_writes, bursts * 2 * 2, "{n}: writes");
    assert_eq!(get!("m_aliased"), 0, "{n}: aliased lines");
    assert_eq!(get!("m_unwritten"), 0, "{n}: unwritten reads");
    // every read came back through both lanes' DQS buffers: the traffic, VREF training's three
    // read-backs per round and level and the two mode register reads (MR5, MR8), two half
    // bursts each
    let halves = (bursts * 2 * 2 + vx.n_codes * 3 * v.vref_reps + 2) * 2;
    assert_eq!(get!("bursts0"), halves, "{n}: lane 0 half bursts");
    assert_eq!(get!("bursts1"), halves, "{n}: lane 1 half bursts");

    let _ = std::fs::remove_file(&file);
}

#[tokio::test]
async fn lpddr4_dfi_nexus_nominal() {
    run(Variant {
        name: "nominal",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [0, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// Read DQS 2.3 ns late (tDQSCK) with DQ a tick behind it, and each lane's
/// write path delayed on the board, lane 0 more than lane 1, with lane 0's DQ
/// later again than its DQS
#[tokio::test]
async fn lpddr4_dfi_nexus_dqsck_and_board_skew() {
    run(Variant {
        name: "skewed",
        dqsck: 20,
        dq_skew: 1,
        wr_skew: [5, 2],
        wr_dq_skew: [2, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// The PHY and the controller as they are built for the device: their
/// synthesized netlists, with the PHY's DDR primitives running their models
const GATE_LEVEL: &[&str] = &["DfiLpddr4NexusPhy", "Lpddr4DfiController"];

/// [`lpddr4_dfi_nexus_nominal`] with the PHY and controller at gate level
#[tokio::test]
async fn lpddr4_dfi_nexus_gate_level_nominal() {
    run(Variant {
        name: "gate_level_nominal",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [0, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: GATE_LEVEL,
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// [`lpddr4_dfi_nexus_dqsck_and_board_skew`] with the PHY and controller at
/// gate level
#[tokio::test]
async fn lpddr4_dfi_nexus_gate_level_dqsck_and_board_skew() {
    run(Variant {
        name: "gate_level_skewed",
        dqsck: 20,
        dq_skew: 1,
        wr_skew: [5, 2],
        wr_dq_skew: [2, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: GATE_LEVEL,
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// [`lpddr4_dfi_nexus_nominal`] at about 800 Mbps (tCK 22 ticks, 2.58 ns:
/// 776 Mbps), the second step of the board ladder
#[tokio::test]
async fn lpddr4_dfi_nexus_nominal_800() {
    run(Variant {
        name: "nominal_800",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [0, 0],
        n_bursts: 16,
        ck_ticks: 22,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// [`lpddr4_dfi_nexus_nominal`] at about 400 Mbps (tCK 42 ticks, 4.92 ns:
/// 406 Mbps), the first step of the board ladder
#[tokio::test]
async fn lpddr4_dfi_nexus_nominal_400() {
    run(Variant {
        name: "nominal_400",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [0, 0],
        n_bursts: 16,
        ck_ticks: 42,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// CK and the command pins a whole tCK late on the board (as the FPGA's
/// output paths make them on the device, relative to the models), so the
/// controller sends write data a slot later (TPHY_WRLAT_ADJ = 4) and the
/// read data comes a tCK later: writes on their own (the rewrite phase) and
/// in runs must land the same as with no delay
#[tokio::test]
async fn lpddr4_dfi_nexus_command_tck_late() {
    run(Variant {
        name: "command_late",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [0, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: TICKS_PER_CK,
        wr_adj: 4,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// The DQ drivers turning on most of a tCK after the PHY's output enable (as
/// on a CertusPro-NX, where a lone write's first beat reached the DRAM
/// undriven): the PHY turns them on a slot ahead of the first beat, so writes
/// on their own (the rewrite phase) store every beat
#[tokio::test]
async fn lpddr4_dfi_nexus_dq_enable_late() {
    run(Variant {
        name: "dq_enable_late",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [0, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: TICKS_PER_CK * 3 / 4,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// The DRAM's write receivers work only at MR14 levels 70 to 95 (28 to 38 %
/// of VDDQ), and MR14 as configured (42 %) is above them (two rounds per
/// level): write DQ training
/// fails at it, VREF training finds the window and sets its middle, and write
/// DQ training passes when it runs again there
#[tokio::test]
async fn lpddr4_dfi_nexus_vref_training() {
    run(Variant {
        name: "vref",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [0, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (70, 95),
        vref_reps: 2,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// Write per-bit deskew: DQ0, DQ3 and DQ12 reach the DRAM 3 ticks (28 steps)
/// after the other DQ on writes, and lane 0's DQ are a tick behind its
/// DQS, which leaves 32 steps late (DQS_OUT_DELAY). DQ0 and DQ12 are pins 0
/// and 4 of their lanes, which held still in the old training pattern and so
/// passed at every delay. The write DQ training sweeps each pin's output delay and gives the
/// late pins that much less than the others, so the traffic passes
#[tokio::test]
async fn lpddr4_dfi_nexus_write_bit_deskew() {
    run(Variant {
        name: "bit_deskew",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [1, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 1,
        dqs_out_delay: 32,
        dqs_auto: 0,
        dq_late: (0x1009, 3),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// A write preamble held low (WR_PRE_TOGGLE = 0, against JESD209-4 tWPRE: on a
/// CertusPro-NX at 1066 Mbps with differential DQS lone writes then lost bits): the
/// channel model reports it (39) on the first write. Every other test runs the
/// toggling preamble through training (DQS_AUTO, per-bit deskew here) and traffic.
#[tokio::test]
async fn lpddr4_dfi_nexus_static_write_preamble_is_caught() {
    run(Variant {
        name: "static_write_preamble",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [1, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 1,
        dqs_out_delay: 0,
        dqs_auto: 1,
        dq_late: (0x1009, 3),
        gate_miss: 0,
        wr_pre_toggle: 0,
    })
    .await;
}

/// Per-bit write deskew with the DQS output delay picked by the PHY (DQS_AUTO): at
/// 1066 Mbps write leveling finds the edge 60 steps in, so the strobe goes 16 steps
/// short of it (44) rather than to the middle of the sweep (62), and is leveled again
#[tokio::test]
async fn lpddr4_dfi_nexus_write_bit_deskew_dqs_auto() {
    run(Variant {
        name: "bit_deskew_dqs_auto",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [1, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 1,
        dqs_out_delay: 0,
        dqs_auto: 1,
        dq_late: (0x1009, 3),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// DQS_AUTO with a longer tCK (22 ticks): the edge is 88 steps in, so the strobe
/// goes to the middle of the per-bit sweep (62); the DQ come 5 ticks late on the
/// board, so the pins' eyes (wider than the sweep at this rate) end inside it
#[tokio::test]
async fn lpddr4_dfi_nexus_write_bit_deskew_dqs_auto_slow() {
    run(Variant {
        name: "bit_deskew_dqs_auto_slow",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [5, 5],
        n_bursts: 16,
        ck_ticks: 22,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 1,
        dqs_out_delay: 0,
        dqs_auto: 1,
        dq_late: (0x0410, 2),
        gate_miss: 0,
        wr_pre_toggle: 1,
    })
    .await;
}

/// [`lpddr4_dfi_nexus_nominal`] with one burst of lane 0's read gate sweep
/// corrupted: setting 32, inside the preamble (settings 28 to 35 pass), fails.
/// That splits the passing run into 28-31 and 33-35; the gate must still be
/// placed from the late end of the whole run (the first DQS rise), not from the
/// longer, earlier piece, as a single miss on silicon did
#[tokio::test]
async fn lpddr4_dfi_nexus_gate_sweep_miss() {
    run(Variant {
        name: "gate_sweep_miss",
        dqsck: 0,
        dq_skew: 0,
        wr_skew: [0, 0],
        wr_dq_skew: [0, 0],
        n_bursts: 16,
        ck_ticks: TICKS_PER_CK,
        gate_level: &[],
        ca_late: 0,
        wr_adj: 3,
        dq_oe_late: 0,
        vref_ok: (0, 255),
        vref_reps: 1,
        bit_deskew: 0,
        dqs_out_delay: 0,
        dqs_auto: 0,
        dq_late: (0, 0),
        gate_miss: 33,
        wr_pre_toggle: 1,
    })
    .await;
}
