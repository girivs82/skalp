//! Trait methods called by name rather than through their operator.
//!
//! `x * y` and `x.mul(y)` should reach the same `impl Mul for fp32`. They took
//! different resolution paths, and only the operator path worked.

/// `function_name_to_trait_name` mapped `add`/`sub`/`mul`/`div` to
/// `Addable`/`Subtractable`/`Multipliable`/`Divisible` — names that exist
/// nowhere in the tree, stdlib included. Resolution could never match, so
/// `x.mul(y)` failed to lower while `x * y` worked. The stdlib declares
/// `trait Mul { fn mul(..) }`, so the trait name is the method name
/// capitalised.
#[test]
fn arithmetic_trait_methods_lower() {
    std::env::set_var(
        "SKALP_STDLIB_PATH",
        concat!(env!("CARGO_MANIFEST_DIR"), "/crates/skalp-stdlib"),
    );

    // `abs` is deliberately absent: it collides with the free functions
    // `fn abs<T: Numeric>` in vector.sk and `fn abs(x: int)` in fixed.sk and
    // resolves to those instead of the trait method. Separate defect.
    for expr in [
        "k.add(k)", "k.sub(k)", "k.mul(k)", "k.div(k)", "k.neg()", "k.sqrt()",
    ] {
        let src = format!(
            r#"
use skalp::numeric::fp::{{fp32}};

entity T1 {{
    in k: fp32
    out o: fp32
}}

impl T1 {{
    signal p: fp32
    p = {expr}
    o = p
}}
"#
        );
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("m.sk");
        std::fs::write(&path, src).unwrap();

        let ctx = skalp_frontend::parse_and_build_compilation_context(&path)
            .unwrap_or_else(|e| panic!("`{expr}` must parse: {e}"));
        skalp_mir::MirCompiler::new()
            .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
            .unwrap_or_else(|e| panic!("`{expr}` must lower: {e}"));
    }
}

/// The operator and the method spelling must agree. This is the control for
/// the test above: `*` kept working throughout, which is precisely why the
/// broken method path went unnoticed.
#[test]
fn the_operator_and_the_method_agree() {
    std::env::set_var(
        "SKALP_STDLIB_PATH",
        concat!(env!("CARGO_MANIFEST_DIR"), "/crates/skalp-stdlib"),
    );

    let build = |expr: &str| {
        let src = format!(
            r#"
use skalp::numeric::fp::{{fp32}};

entity T1 {{
    in k: fp32
    out o: fp32
}}

impl T1 {{
    signal p: fp32
    p = {expr}
    o = p
}}
"#
        );
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("m.sk");
        std::fs::write(&path, src).unwrap();
        let ctx = skalp_frontend::parse_and_build_compilation_context(&path)
            .unwrap_or_else(|e| panic!("`{expr}` must parse: {e}"));
        skalp_mir::MirCompiler::new()
            .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
            .unwrap_or_else(|e| panic!("`{expr}` must lower: {e}"));
    };

    build("k * k");
    build("k.mul(k)");
}

/// `vec3<fp32>` was stored as `HirType::Custom("vec3")`, dropping the element
/// type. convert_type then had to guess it (defaulting to fp32, with a TODO
/// saying so), and infer_hir_type had nothing to return for `v[i]`, so indexing
/// fell to its `_ => Bit(1)` case and `v[i].mul(k)` looked for
/// `impl Mul for bit[1]`. The Vec2/3/4 variants already carry an element type
/// and MIR already converts them; the builder just was not producing them.
#[test]
fn a_vector_element_keeps_its_type() {
    std::env::set_var(
        "SKALP_STDLIB_PATH",
        concat!(env!("CARGO_MANIFEST_DIR"), "/crates/skalp-stdlib"),
    );

    let src = r#"
use skalp::numeric::fp::{fp32};
use skalp::numeric::vector::{vec3};

entity ScaleC {
    in v: vec3<fp32>
    in k: fp32
    out o: vec3<fp32>
}

impl ScaleC {
    signal out_v: vec3<fp32>
    generate for i in 0..3 {
        out_v[i] = v[i].mul(k)
    }
    o = out_v
}
"#;
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("m.sk");
    std::fs::write(&path, src).unwrap();

    let ctx = skalp_frontend::parse_and_build_compilation_context(&path).expect("parse");
    let compiler = skalp_mir::MirCompiler::new();
    let mir = compiler
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .expect("`v[i].mul(k)` must lower");
    let sv = crate::sv_output::systemverilog(&compiler, &mir).expect("sv");

    // Each element must reach its own multiplier WHOLE, and each result must
    // come back out. Both halves have been wrong at some point: an early cut
    // lowered `v[0]` as a bit-select (bit 0 of the element), and later
    // `o = out_v` drove the whole array port from `out_v_0` alone, dropping two
    // of three elements. Both built cleanly, which is why this asserts the
    // wiring rather than that the build succeeded.
    for i in 0..3 {
        assert!(
            sv.contains(&format!(".a(v[{i}])")),
            "element {i} must feed its multiplier whole:\n{sv}"
        );
        assert!(
            !sv.contains(&format!(".a(v[{i}][0])")),
            "element {i} must not be bit-selected:\n{sv}"
        );
        assert!(
            sv.contains(&format!("assign out_v[{i}] = __mul{i}_result;")),
            "element {i} must be driven from its multiplier:\n{sv}"
        );
    }
    assert!(
        sv.contains("assign o = out_v;"),
        "the whole array must reach the output:\n{sv}"
    );
}

/// Reading a whole vector output off an instance into an output PORT. Only a
/// signal destination was handled, so this was dropped; ports became the
/// common case once vectors started flattening into x/y/z like any other
/// aggregate. Failed before this change too, for the same reason.
#[test]
fn a_whole_vector_instance_output_reaches_a_port() {
    std::env::set_var(
        "SKALP_STDLIB_PATH",
        concat!(env!("CARGO_MANIFEST_DIR"), "/crates/skalp-stdlib"),
    );

    let src = r#"
use skalp::numeric::fp::{fp32};
use skalp::numeric::vector::{vec3};

entity Child { in v: vec3<fp32> out o: vec3<fp32> }
impl Child { o = v }

entity Par { in v: vec3<fp32> out o: vec3<fp32> }
impl Par {
    inst c = Child { v: v }
    o = c.o
}
"#;
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("m.sk");
    std::fs::write(&path, src).unwrap();

    let ctx = skalp_frontend::parse_and_build_compilation_context(&path).expect("parse");
    let compiler = skalp_mir::MirCompiler::new();
    let mir = compiler
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .expect("`o = c.o` must lower");
    let sv = crate::sv_output::systemverilog(&compiler, &mir).expect("sv");

    // The child's whole output arrives as one unpacked array and is driven
    // onto the port whole, so no element can be dropped.
    assert!(
        sv.contains("logic [31:0] c_o [0:2];"),
        "the instance output must be a whole array:\n{sv}"
    );
    assert!(
        sv.contains(".o(c_o)"),
        "the child's output must be connected whole:\n{sv}"
    );
    assert!(
        sv.contains("assign o = c_o;"),
        "every element must be wired through:\n{sv}"
    );
}

/// Reading a whole ARRAY output off an instance, with no vectors involved.
/// The flattener PRESERVES an array of scalars as one array port (see
/// should_preserve_array) while flattening the same array in a signal, so the
/// child's output arrives as `o__0..o__n` and nothing matched it against the
/// single destination port — the assignment was dropped. Vectors dodged this
/// by being a different kind that flattens; plain arrays did not.
#[test]
fn a_whole_array_instance_output_reaches_an_array_port() {
    let src = r#"
entity AChild { in v: bit[8][4] out o: bit[8][4] }
impl AChild { o = v }

entity APar { in v: bit[8][4] out o: bit[8][4] }
impl APar {
    inst c = AChild { v: v }
    o = c.o
}
"#;
    let hir = skalp_frontend::parse_and_build_hir(src).expect("parse");
    let compiler = skalp_mir::MirCompiler::new();
    let mir = compiler
        .compile_to_mir(&hir)
        .expect("`o = c.o` between array ports must lower");
    let sv = crate::sv_output::systemverilog(&compiler, &mir).expect("sv");

    // The child's whole output arrives as one unpacked array and is driven
    // onto the port whole, so no element can be dropped.
    assert!(
        sv.contains("logic [7:0] c_o [0:3];"),
        "the instance output must be a whole array:\n{sv}"
    );
    assert!(
        sv.contains(".o(c_o)"),
        "the child's output must be connected whole:\n{sv}"
    );
    assert!(
        sv.contains("assign o = c_o;"),
        "every element must be wired through:\n{sv}"
    );
}

/// A child with TWO aggregate outputs, reading the second. The element-wise
/// expansion compared the indices it found under one port's prefix against
/// EVERY output the child exposes, so a child with two vector outputs had six
/// keys where three were wanted, the count never matched, and reading either
/// output was dropped. One aggregate output worked, which is why it took a
/// second one to show up.
#[test]
fn one_of_two_aggregate_outputs_can_be_read() {
    std::env::set_var(
        "SKALP_STDLIB_PATH",
        concat!(env!("CARGO_MANIFEST_DIR"), "/crates/skalp-stdlib"),
    );

    let src = r#"
use skalp::numeric::fp::{fp32};
use skalp::numeric::vector::{vec3};

entity Two<T: Numeric> {
    in clk: clock
    in v: vec3<T>
    out o: vec3<T>
    out p: vec3<T>
}

impl Two<T: Numeric> {
    signal s: vec3<T>
    signal r: vec3<T>
    on(clk.rise) {
        s = v
        r = v
    }
    o = s
    p = r
}

entity TwoPar {
    in clk: clock
    in v: vec3<fp32>
    out o: vec3<fp32>
}

impl TwoPar {
    inst c = Two<fp32> { clk: clk, v: v }
    o = c.p
}
"#;
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("m.sk");
    std::fs::write(&path, src).unwrap();

    let ctx = skalp_frontend::parse_and_build_compilation_context(&path).expect("parse");
    let compiler = skalp_mir::MirCompiler::new();
    let mir = compiler
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .expect("reading the second aggregate output must lower");
    let sv = crate::sv_output::systemverilog(&compiler, &mir).expect("sv");
    // The child's whole output arrives as one unpacked array and is driven
    // onto the port whole, so no element can be dropped.
    assert!(
        sv.contains("logic [31:0] c_p [0:2];"),
        "the instance output must be a whole array:\n{sv}"
    );
    assert!(
        sv.contains(".p(c_p)"),
        "the child's output must be connected whole:\n{sv}"
    );
    assert!(
        sv.contains("assign o = c_p;"),
        "every element must be wired through:\n{sv}"
    );
    assert!(
        !sv.contains("assign o = c_o;"),
        "the output must come from the SECOND child output:\n{sv}"
    );
}
