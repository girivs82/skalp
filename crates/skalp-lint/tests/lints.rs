//! Each lint on small designs: what it reports, and what it must not

use skalp_lint::{run_lints, LintContext, LintLevel, LintOptions};

/// The diagnostics for `source`, as (lint name, message)
fn lint(source: &str) -> Vec<(&'static str, String)> {
    lint_with(source, &[])
}

fn lint_with(source: &str, levels: &[(&str, LintLevel)]) -> Vec<(&'static str, String)> {
    let hir = skalp_frontend::parse_and_build_hir(source).expect("design builds");
    let mut ctx = LintContext::new();
    for (name, level) in levels {
        ctx.set_lint_level(name.to_string(), *level);
    }
    run_lints(&hir, &LintOptions::default(), &mut ctx);
    ctx.diagnostics()
        .iter()
        .map(|d| (d.lint.name, d.message.clone()))
        .collect()
}

fn names(found: &[(&'static str, String)]) -> Vec<&'static str> {
    let mut n: Vec<_> = found.iter().map(|(l, _)| *l).collect();
    n.sort();
    n
}

fn has(found: &[(&'static str, String)], lint: &str, text: &str) -> bool {
    found.iter().any(|(l, m)| *l == lint && m.contains(text))
}

#[test]
fn a_clean_design_has_no_findings() {
    let found = lint(
        r#"
entity Counter {
    in clk: clock
    in rst: bit
    in en: bit
    out count: bit[8]
}
impl Counter {
    signal value: bit[8] = 0
    on(clk.rise) {
        if (rst) {
            value = 0
        } else if (en) {
            value = value + 1
        }
    }
    count = value
}
"#,
    );
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn unused_and_undriven_declarations() {
    let found = lint(
        r#"
entity U {
    in clk: clock
    in a: bit[8]
    in b: bit[8]
    in spare: bit[8]
    in _reserved: bit
    out z: bit[8]
}
impl U {
    signal never_read: bit[8]
    signal never_written: bit[8]
    signal _kept: bit[8]
    signal r: bit[8] = 0
    let t = a + b
    let unused_t = a ^ b
    never_read = a
    on(clk.rise) {
        r = r + never_written
    }
    z = t + r
}
"#,
    );
    assert!(has(&found, "unused_input", "`spare`"), "{found:?}");
    assert!(has(&found, "unused_signal", "`never_read`"), "{found:?}");
    assert!(
        has(&found, "undriven_signal", "`never_written`"),
        "{found:?}"
    );
    assert!(has(&found, "unused_variable", "`unused_t`"), "{found:?}");
    // `_` names, read values and registers with an initial value are fine
    assert_eq!(
        names(&found),
        [
            "undriven_signal",
            "unused_input",
            "unused_signal",
            "unused_variable"
        ],
        "{found:?}"
    );
}

#[test]
fn instance_outputs_drive_and_instance_inputs_read() {
    let found = lint(
        r#"
entity Inc {
    in x: bit[8]
    out y: bit[8]
}
impl Inc {
    y = x + 1
}

entity Top {
    in a: bit[8]
    out z: bit[8]
}
impl Top {
    signal result: bit[8]
    let inc = Inc { x: a, y: result }
    z = result
}
"#,
    );
    // `a` is read through the instance's input, `result` driven by its
    // output
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn two_drivers_of_one_value_are_errors() {
    let found = lint(
        r#"
entity M {
    in clk: clock
    in a: bit[8]
    in b: bit[8]
    in sel: bit
    out y: bit[8]
    out w: bit[8]
}
impl M {
    signal s: bit[8] = 0
    y = a
    y = b
    s = a
    on(clk.rise) {
        s = b
    }
    w = 0
    if (sel) {
        w = s
    }
}
"#,
    );
    assert!(
        has(
            &found,
            "multiple_drivers",
            "`y` in `M` is driven from 2 places: 2 continuous assignments"
        ),
        "{found:?}"
    );
    assert!(
        has(
            &found,
            "multiple_drivers",
            "`s` in `M` is driven from 2 places: a continuous assignment, a clocked block"
        ),
        "{found:?}"
    );
    assert!(
        has(
            &found,
            "multiple_drivers",
            "`w` in `M` is driven from 2 places: a continuous assignment, a combinational block"
        ),
        "{found:?}"
    );
    let hir = skalp_frontend::parse_and_build_hir(
        "entity E { in a: bit out y: bit } impl E { y = a y = a }",
    )
    .unwrap();
    let mut ctx = LintContext::new();
    run_lints(&hir, &LintOptions::default(), &mut ctx);
    assert!(ctx.has_errors(), "multiple_drivers is an error by default");
}

#[test]
fn one_driver_per_value_is_fine() {
    let found = lint(
        r#"
entity D {
    in clk: clock
    in a: bit[4]
    in b: bit[4]
    in sel: bit
    out y: bit[8]
    out q: bit[8]
}
impl D {
    signal r: bit[8] = 0
    // Different bits from different places
    y[3:0] = a
    y[7:4] = b
    // One clocked block writing a register on several paths
    on(clk.rise) {
        if (sel) {
            r = r + 1
        } else {
            r = 0
        }
    }
    q = r
}
"#,
    );
    assert!(
        !found.iter().any(|(l, _)| *l == "multiple_drivers"),
        "{found:?}"
    );
}

#[test]
fn silent_truncation() {
    let found = lint(
        r#"
entity W {
    in a: bit[8]
    in b: bit[8]
    out narrow: bit[4]
    out sum: bit[4]
    out slice: bit[4]
    out shifted: bit[4]
    out top: bit
    out wide: bit[8]
    out cmp: bit
}
impl W {
    narrow = a
    sum = a + b
    slice = a[3:0]
    shifted = a >> 4
    top = a / 128
    wide = a + b
    cmp = a < b
}
"#,
    );
    assert!(
        has(&found, "implicit_truncation", "to `narrow` (4 bits)"),
        "{found:?}"
    );
    assert!(
        has(&found, "implicit_truncation", "to `sum` (4 bits)"),
        "{found:?}"
    );
    let truncations: Vec<_> = found
        .iter()
        .filter(|(l, _)| *l == "implicit_truncation")
        .collect();
    assert_eq!(truncations.len(), 2, "{found:?}");
}

#[test]
fn deep_logic_to_an_output_or_register() {
    let chain = |n: usize| {
        let mut e = "a".to_string();
        for _ in 0..n {
            e = format!("({e} ^ b)");
        }
        e
    };
    let design = |n: usize| {
        format!(
            r#"
entity Deep {{
    in clk: clock
    in a: bit[8]
    in b: bit[8]
    out y: bit[8]
    out q: bit[8]
}}
impl Deep {{
    signal r: bit[8] = 0
    let half = {}
    y = half ^ b
    on(clk.rise) {{
        r = {}
    }}
    // A register starts a new path
    q = r ^ a
}}
"#,
            chain(n),
            chain(n)
        )
    };
    let found = lint(&design(40));
    // The path to `y` runs through `half`: 41 levels
    assert!(
        has(
            &found,
            "deep_combinational",
            "output `y` in `Deep` is computed through 41 levels"
        ),
        "{found:?}"
    );
    assert!(
        has(
            &found,
            "deep_combinational",
            "register `r` in `Deep` is computed through 40 levels"
        ),
        "{found:?}"
    );
    assert!(!has(&found, "deep_combinational", "`q`"), "{found:?}");

    let found = lint(&design(10));
    assert!(
        !found.iter().any(|(l, _)| *l == "deep_combinational"),
        "{found:?}"
    );
}

#[test]
fn unused_functions_and_parameters() {
    let found = lint(
        r#"
fn add3(x: bit[8], y: bit[8], unused_p: bit[8]) -> bit[8] {
    return x + y
}
fn never_called(x: bit[8]) -> bit[8] {
    return x
}
fn _spare(x: bit[8]) -> bit[8] {
    return x
}
entity F {
    in a: bit[8]
    out y: bit[8]
}
impl F {
    y = add3(a, a, a)
}
"#,
    );
    assert_eq!(
        names(&found),
        ["unused_function", "unused_parameter"],
        "{found:?}"
    );
    assert!(
        has(&found, "unused_function", "`never_called`"),
        "{found:?}"
    );
    assert!(
        has(&found, "unused_parameter", "`unused_p` of function `add3`"),
        "{found:?}"
    );
}

#[test]
fn a_library_file_keeps_its_functions() {
    let found = lint(
        r#"
fn helper(x: bit[8]) -> bit[8] {
    return x + 1
}
"#,
    );
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn async_entities_need_not_read_their_request() {
    let found = lint(
        r#"
async entity Inv {
    in a: bit[8]
    out y: bit[8]
}
impl Inv {
    y = ~a
}
"#,
    );
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn levels_change_what_is_reported() {
    let source = r#"
entity L {
    in a: bit[8]
    in spare: bit
    out y: bit[8]
}
impl L {
    y = a
}
"#;
    assert_eq!(names(&lint(source)), ["unused_input"]);
    assert!(lint_with(source, &[("unused_input", LintLevel::Allow)]).is_empty());

    let hir = skalp_frontend::parse_and_build_hir(source).unwrap();
    let mut ctx = LintContext::new();
    ctx.set_lint_level("unused_input".to_string(), LintLevel::Deny);
    run_lints(&hir, &LintOptions::default(), &mut ctx);
    assert_eq!(ctx.error_count(), 1);
}
