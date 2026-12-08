//! Associated constants (`Type::NAME`).
//!
//! Every associated constant used to lower to a placeholder: `ZERO` to 0,
//! `ONE` to the integer 1 (also for `fp32`, whose 1.0 is `0x3F800000`),
//! `MAX_VALUE` and `MIN_VALUE` to `i64::MAX` / `i64::MIN` truncated to the
//! port, and every other name, including constants defined in a trait
//! implementation, to 0. `T::NAME` with a type parameter `T` read as a variant
//! of a nonexistent enum `T`, which also lowered to 0. None of this was an
//! error, so the hardware silently computed with 0.
//!
//! The design below also has several instances of one generic entity whose
//! only parameter is a type. Instances were matched to specializations by
//! their const arguments alone, so `Reader<Wide>` and `Reader<nat[8]>` both
//! became `Reader_Wide`; and `nat[8]` and `nat[4]` both mangled to `nat`.

use skalp_frontend::hir_builder::build_hir;
use skalp_frontend::monomorphization::MonomorphizationEngine;
use skalp_frontend::parse::parse;
use skalp_mir::MirCompiler;
use skalp_testing::Testbench;

/// The values of every case below, read from one top-level design.
const DESIGN: &str = r#"
trait Limits {
    const TOP: nat[8];
    const INC: nat[8] = 9;
}

struct Wide { x: bit[8] }

impl Limits for Wide {
    const TOP: nat[8] = 5;
}

impl Limits for nat[8] {
    const TOP: nat[8] = 7;
    const INC: nat[8] = 3;
}

entity Reader<T> {
    out top: bit[8]
    out inc: bit[8]
}

impl Reader<T> {
    top = T::TOP
    inc = T::INC
}

entity Bounds<T> {
    out hi: bit[8]
    out lo: bit[8]
}

impl Bounds<T> {
    hi = T::MAX_VALUE
    lo = T::MIN_VALUE
}

entity AssocTop {
    out from_impl: bit[8]
    out from_default: bit[8]
    out generic_top: bit[8]
    out generic_inc: bit[8]
    out nat_top: bit[8]
    out nat_inc: bit[8]
    out nat_hi: bit[8]
    out nat_lo: bit[8]
    out int_hi: bit[8]
    out int_lo: bit[8]
    out nat4_hi: bit[8]
    out one: bit[32]
    out max: bit[32]
    out inf: bit[16]
}

impl AssocTop {
    inst rw = Reader<Wide> { }
    inst rn = Reader<nat[8]> { }
    inst bn = Bounds<nat[8]> { }
    inst bi = Bounds<int[8]> { }
    inst b4 = Bounds<nat[4]> { }

    from_impl = Wide::TOP
    from_default = Wide::INC
    generic_top = rw.top
    generic_inc = rw.inc
    nat_top = rn.top
    nat_inc = rn.inc
    nat_hi = bn.hi
    nat_lo = bn.lo
    int_hi = bi.hi
    int_lo = bi.lo
    nat4_hi = b4.hi
    one = fp32::ONE
    max = fp32::MAX_VALUE
    inf = fp16::INFINITY
}
"#;

const EXPECTED: &[(&str, u64)] = &[
    ("from_impl", 5),
    ("from_default", 9),
    ("generic_top", 5),
    ("generic_inc", 9),
    ("nat_top", 7),
    ("nat_inc", 3),
    ("nat_hi", 0xFF),
    ("nat_lo", 0),
    ("int_hi", 0x7F),
    ("int_lo", 0x80),
    ("nat4_hi", 0x0F),
    ("one", 0x3F80_0000),
    ("max", 0x7F7F_FFFF),
    ("inf", 0x7C00),
];

fn write_design() -> String {
    std::env::set_var(
        "SKALP_STDLIB_PATH",
        concat!(env!("CARGO_MANIFEST_DIR"), "/crates/skalp-stdlib"),
    );
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("assoc.sk");
    std::fs::write(&path, DESIGN).unwrap();
    // Leaked so the file outlives the testbench; the test process is short-lived.
    std::mem::forget(dir);
    path.to_string_lossy().into_owned()
}

async fn check(mut tb: Testbench, what: &str) {
    tb.step().await;
    for (port, expected) in EXPECTED {
        assert_eq!(
            tb.get_u64(port).await,
            *expected,
            "{what}: `{port}` must be {expected:#x}"
        );
    }
}

#[tokio::test]
async fn associated_constants_behavioral() {
    let tb = Testbench::behavioral(&write_design()).await.unwrap();
    check(tb, "behavioral").await;
}

#[tokio::test]
async fn associated_constants_gate_level() {
    let tb = Testbench::gate_level(&write_design()).await.unwrap();
    check(tb, "gate level").await;
}

fn lower(source: &str) -> Result<skalp_mir::Mir, String> {
    let tree = parse(source);
    let hir = build_hir(&tree).map_err(|e| format!("{e:?}"))?;
    let hir = MonomorphizationEngine::new().monomorphize(&hir);
    MirCompiler::new().compile_to_mir(&hir)
}

#[test]
fn an_undefined_associated_constant_is_an_error() {
    let err = lower(
        r#"
struct W { x: bit[8] }
entity A { out y: bit[8] }
impl A { y = W::NOPE }
"#,
    )
    .expect_err("an undefined constant must fail the build, not read 0");
    assert!(
        err.contains("no associated constant `NOPE` on type `W`"),
        "{err}"
    );
}

#[test]
fn an_undefined_constant_of_a_type_parameter_names_the_bound_type() {
    let err = lower(
        r#"
struct W { x: bit[8] }
entity G<T> { out y: bit[8] }
impl G<T> { y = T::NOPE }
entity A { out y: bit[8] }
impl A {
    inst g = G<W> { }
    y = g.y
}
"#,
    )
    .expect_err("an undefined constant must fail the build, not read 0");
    assert!(
        err.contains("no associated constant `NOPE` on type `T` (bound to `W`)"),
        "{err}"
    );
}

#[test]
fn a_constant_from_two_traits_is_ambiguous() {
    let err = lower(
        r#"
trait P { const K: nat[8]; }
trait Q { const K: nat[8]; }
struct W { x: bit[8] }
impl P for W { const K: nat[8] = 1; }
impl Q for W { const K: nat[8] = 2; }
entity A { out y: bit[8] }
impl A { y = W::K }
"#,
    )
    .expect_err("two definitions must not silently pick one");
    assert!(err.contains("`W::K` is ambiguous"), "{err}");
}

#[test]
fn a_constant_without_value_or_default_is_an_error() {
    let err = lower(
        r#"
trait P { const K: nat[8]; }
struct W { x: bit[8] }
impl P for W { }
entity A { out y: bit[8] }
impl A { y = W::K }
"#,
    )
    .expect_err("a constant with no value must not read 0");
    assert!(err.contains("gives no value for the constant"), "{err}");
}
