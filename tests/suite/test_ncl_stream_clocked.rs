//! Clocked endpoints of `stream<T>` channels: a clocked source sends to a
//! self-timed block, whose results go to a clocked sink, simulated
//! behaviourally and at gate level.

use skalp_testing::testbench::Testbench;

const FIXTURE: &str = "tests/fixtures/ncl_stream_clocked.sk";

/// Most clock cycles the last values may take to arrive after the source
/// stops
const DRAIN_LIMIT: usize = 64;

/// Send for `cycles` clocks, stop, and check that every value sent came back
/// doubled, once each, in order
async fn run(mut tb: Testbench, cycles: usize) {
    tb.set("run", 0u8);
    tb.clock(8).await;
    assert_eq!(tb.get_u32("sent").await, 0, "sent while stopped");
    assert_eq!(tb.get_u32("received").await, 0, "received while stopped");

    tb.set("run", 1u8);
    tb.clock(cycles).await;
    tb.set("run", 0u8);
    let sent = tb.get_u32("sent").await;
    let mut waited = 0;
    while tb.get_u32("received").await != sent {
        tb.clock(1).await;
        waited += 1;
        assert!(
            waited < DRAIN_LIMIT,
            "only {} of {sent} values came back",
            tb.get_u32("received").await
        );
    }
    tb.clock(16).await;
    let received = tb.get_u32("received").await;
    assert_eq!(received, sent, "values arrived after the drain");
    assert_eq!(
        tb.get_u32("sent").await,
        sent,
        "the source sent while stopped"
    );
    // the source sends 1, 2, 3, ... (8 bits); the sink sums twice each
    assert!(sent > 2, "only {sent} values in {cycles} clocks");
    let expected: u32 = (1..=sent).map(|k| 2 * (k & 0xff)).sum::<u32>() & 0xffff;
    assert_eq!(
        tb.get_u32("sum").await,
        expected,
        "sum of {sent} doubled values"
    );
}

#[tokio::test]
async fn clocked_endpoints_behavioural() {
    let tb = Testbench::behavioral_with_top(FIXTURE, "ClkTop")
        .await
        .expect("build behavioural testbench");
    run(tb, 80).await;
}

#[tokio::test]
async fn clocked_endpoints_gate_level() {
    let tb = Testbench::gate_level_with_top(FIXTURE, "ClkTop")
        .await
        .expect("build gate-level testbench");
    run(tb, 80).await;
}

#[tokio::test]
async fn clocked_send_and_recv_need_ready() {
    let error =
        match Testbench::behavioral_with_top("tests/fixtures/ncl_stream_clocked_bad.sk", "BadTop")
            .await
        {
            Ok(_) => panic!("built, but its clocked endpoints use streams without `ready`"),
            Err(e) => format!("{e:#}"),
        };
    assert!(
        error.contains("`o.send(..)` in clocked entity `BadSource` must be under `if ready(o)`"),
        "{error}"
    );
    assert!(
        error.contains("`i.recv()` in clocked entity `BadSink` must be under `if ready(i)`"),
        "{error}"
    );
    assert!(!error.contains("BadPass"), "{error}");
}
