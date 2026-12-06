//! Continuous reads of fixed elements of an array register pick the right
//! element in every simulator (gate level used to read the wrong element
//! for some indexes of arrays with 8 or more entries).

use skalp_testing::testbench::Testbench;

const FIXTURE: &str = "tests/fixtures/array_const_read.sk";

async fn run(mut tb: Testbench) {
    tb.set("i", 0x40u8);
    tb.clock(2).await;
    for (port, n) in [
        ("r1", 1u32),
        ("r2", 2),
        ("r3", 3),
        ("r5", 5),
        ("r9", 9),
        ("r14", 14),
    ] {
        assert_eq!(tb.get_u32(port).await, 0x40 + n, "{port}");
    }
}

#[tokio::test]
async fn array_const_read_behavioural() {
    let tb = Testbench::behavioral_with_top(FIXTURE, "ArrConstRead")
        .await
        .expect("build behavioural testbench");
    run(tb).await;
}

#[tokio::test]
async fn array_const_read_gate_level() {
    let tb = Testbench::gate_level_with_top(FIXTURE, "ArrConstRead")
        .await
        .expect("build gate-level testbench");
    run(tb).await;
}
