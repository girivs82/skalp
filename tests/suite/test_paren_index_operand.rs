//! An index or slice on a parenthesized expression used as an operand
//! (`(m >> i)[0] == 1`). The frontend dropped the whole assignment, and the
//! SystemVerilog emitter wrote `(m >> i)[0]`, which is not SystemVerilog.

use skalp_testing::Testbench;

fn fixture_path(name: &str) -> String {
    format!("{}/tests/fixtures/{}", env!("CARGO_MANIFEST_DIR"), name)
}

const FIXTURE: &str = "paren_index_operand.sk";

async fn check(mut tb: Testbench, level: &str) {
    let mut seed = 0x1234_5678u64;
    let mut next = || {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        seed
    };
    for _ in 0..40 {
        let m = next() & 0xFFFF_FFFF;
        let i = next() & 0x1F;
        let z = next() & 1;
        tb.set("m", m);
        tb.set("i", i);
        tb.set("z", z);
        tb.clock(1).await;
        let s = m >> i;
        let b0 = s & 1;
        let b1 = (s >> 1) & 1;
        let ctx = format!("{level}: m={m:#x} i={i} z={z}");
        for (port, expected) in [
            ("eq_l", b0),
            ("eq_r", b0),
            ("xor_l", b0 ^ z),
            ("xor_r", z ^ b0),
            ("chain", (b0 & b1) | z),
            ("slice", (s & 0xF) ^ 1),
            ("logic_and", b0 & z),
            ("plain", b0),
            ("via_signal", b0),
            ("registered", b1 ^ z),
        ] {
            assert_eq!(tb.get_u64(port).await, expected, "{port}, {ctx}");
        }
    }
}

#[tokio::test]
async fn test_paren_index_operand_behavioral() {
    let tb = Testbench::behavioral(&fixture_path(FIXTURE))
        .await
        .expect("behavioral testbench");
    check(tb, "behavioral").await;
}

#[tokio::test]
async fn test_paren_index_operand_gate_level() {
    let tb = Testbench::gate_level(&fixture_path(FIXTURE))
        .await
        .expect("gate-level testbench");
    check(tb, "gate level").await;
}

#[test]
fn test_paren_index_operand_systemverilog_selects_only_names() {
    let source = std::fs::read_to_string(fixture_path(FIXTURE)).unwrap();
    let hir = skalp_frontend::parse_and_build_hir(&source).expect("HIR");
    let sv = skalp_hir_codegen::generate_systemverilog(&hir).expect("SystemVerilog");
    // The fixture's comments are carried into the output; check the code
    let code: String = sv
        .lines()
        .filter(|l| !l.trim_start().starts_with("//"))
        .collect();
    let squashed: String = code.chars().filter(|c| !c.is_whitespace()).collect();
    assert!(
        !squashed.contains(")["),
        "SystemVerilog cannot select from a parenthesized expression:\n{sv}"
    );
    for expected in [
        "assignx=((1'(((m>>i))>>(0))==1)?1'b1:1'b0);",
        "assignslice=(4'(((m>>i))>>(0))^4'b0001);",
        "assignplain=1'(((m>>i))>>(0));",
    ] {
        assert!(squashed.contains(expected), "missing `{expected}`:\n{sv}");
    }
}
