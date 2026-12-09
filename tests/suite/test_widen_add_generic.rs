//! `a +: b` on a generic width is one bit wider than its operands, so a
//! following `+` keeps the carry (it was typed `bit[WIDTH]` and routed
//! through an N-bit adder, dropping it).

use skalp_testing::testbench::Testbench;

const FIXTURE: &str = "tests/fixtures/widen_add_generic.sk";

async fn run(mut tb: Testbench) {
    for (a, b, cin) in [
        (0xF0u8, 0x20u8, 0u8),
        (0xFF, 0x00, 1),
        (0x12, 0x34, 1),
        (0x80, 0x80, 0),
    ] {
        tb.set("a", a);
        tb.set("b", b);
        tb.set("cin", cin);
        tb.clock(1).await;
        let total = a as u32 + b as u32 + cin as u32;
        assert_eq!(
            tb.get_u32("sum").await,
            total & 0xFF,
            "sum of {a}+{b}+{cin}"
        );
        assert_eq!(
            tb.get_u32("cout").await,
            total >> 8,
            "carry of {a}+{b}+{cin}"
        );
    }
}

#[tokio::test]
async fn widen_add_generic_behavioural() {
    let tb = Testbench::behavioral_with_top(FIXTURE, "WidenAddTop")
        .await
        .expect("build behavioural testbench");
    run(tb).await;
}

#[tokio::test]
async fn widen_add_generic_gate_level() {
    let tb = Testbench::gate_level_with_top(FIXTURE, "WidenAddTop")
        .await
        .expect("build gate-level testbench");
    run(tb).await;
}

async fn run_narrow(mut tb: Testbench) {
    for (a, cin) in [(0x10u8, 1u8), (0xFF, 1), (0x7F, 0), (0x00, 1)] {
        tb.set("a", a);
        tb.set("b", 0u8);
        tb.set("cin", cin);
        tb.clock(1).await;
        let total = a as u32 + cin as u32;
        assert_eq!(tb.get_u32("sum").await, total & 0xFF, "{a}+{cin}");
    }
}

#[tokio::test]
async fn narrow_operand_add_behavioural() {
    let tb = Testbench::behavioral_with_top(FIXTURE, "NarrowAddTop")
        .await
        .expect("build behavioural testbench");
    run_narrow(tb).await;
}

#[tokio::test]
async fn narrow_operand_add_gate_level() {
    let tb = Testbench::gate_level_with_top(FIXTURE, "NarrowAddTop")
        .await
        .expect("build gate-level testbench");
    run_narrow(tb).await;
}
