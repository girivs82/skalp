//! `use module::Name as Alias`: the importing file names the imported entity,
//! function, type or constant `Alias`, and it is the same thing it was in
//! its module.
//!
//! The parser accepted `as`, but the HIR builder never built a renamed
//! import: `use lib::Adder as Add` imported `Adder` under its own name and
//! the instance of `Add` failed as an unknown entity; in a `{...}` list the
//! alias became a second import of a symbol named after the alias.
//!
//! An imported constant, renamed or not, was also lost when the importing
//! file was rebuilt: it went into the implementation of the file's first
//! entity, which the rebuild replaces. A plain import still worked through
//! a fallback that looks the constant up in its module; a renamed one
//! failed to lower.

use skalp_testing::Testbench;
use std::path::{Path, PathBuf};

const LIB: &str = r#"
pub struct Pair {
    lo: bit[4],
    hi: bit[4]
}

pub entity Adder {
    in a: bit[8]
    in b: bit[8]
    out y: bit[8]
}
impl Adder {
    y = a + b
}

pub entity Swap {
    in p: Pair
    out q: Pair
}
impl Swap {
    q = Pair { lo: p.hi, hi: p.lo }
}

pub const LIMIT: nat[8] = 7;
pub const STEP: nat[8] = 2;

pub fn double(x: bit[8]) -> bit[8] {
    return x + x
}

pub fn quad(x: bit[8]) -> bit[8] {
    return double(double(x))
}
"#;

/// A directory holding `lib.sk` and `top.sk`
fn design(top: &str) -> (tempfile::TempDir, PathBuf) {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("lib.sk"), LIB).unwrap();
    let top_path = dir.path().join("top.sk");
    std::fs::write(&top_path, top).unwrap();
    (dir, top_path)
}

async fn testbench(path: &Path) -> Testbench {
    Testbench::behavioral(path.to_str().unwrap())
        .await
        .unwrap_or_else(|e| panic!("design builds: {e:#}"))
}

#[tokio::test]
async fn an_entity_and_a_function_imported_under_other_names() {
    let (_dir, path) = design(
        r#"
use lib::Adder as Add;
use lib::double as twice;

entity Top {
    in a: bit[8]
    in b: bit[8]
    out sum: bit[8]
    out doubled: bit[8]
}
impl Top {
    inst add = Add { a: a, b: b }
    sum = add.y
    doubled = twice(a)
}
"#,
    );
    let mut tb = testbench(&path).await;
    tb.set("a", 20u64).set("b", 3u64);
    tb.step().await;
    assert_eq!(tb.get_u64("sum").await, 23);
    assert_eq!(tb.get_u64("doubled").await, 40);
}

#[tokio::test]
async fn renamed_items_of_an_import_list() {
    let (_dir, path) = design(
        r#"
use lib::{Adder as Add, double, quad as times4};

entity Top {
    in a: bit[8]
    out sum: bit[8]
    out doubled: bit[8]
    out quadrupled: bit[8]
}
impl Top {
    inst add = Add { a: a, b: 1 }
    sum = add.y
    doubled = double(a)
    quadrupled = times4(a)
}
"#,
    );
    let mut tb = testbench(&path).await;
    tb.set("a", 5u64);
    tb.step().await;
    assert_eq!(tb.get_u64("sum").await, 6);
    assert_eq!(tb.get_u64("doubled").await, 10);
    // `quad` calls `double`, which comes along although it isn't renamed
    assert_eq!(tb.get_u64("quadrupled").await, 20);
}

#[tokio::test]
async fn a_renamed_type_is_the_same_type() {
    // `P` and the `Pair` of `Swap`'s ports are one type: a `P` connects to
    // them
    let (_dir, path) = design(
        r#"
use lib::{Swap, Pair as P};

entity Top {
    in x: bit[8]
    out y: bit[8]
}
impl Top {
    signal p: P
    p = P { lo: x[3:0], hi: x[7:4] }
    inst swap = Swap { p: p }
    signal q: P
    q = swap.q
    y = {q.hi, q.lo}
}
"#,
    );
    let mut tb = testbench(&path).await;
    tb.set("x", 0x12u64);
    tb.step().await;
    assert_eq!(tb.get_u64("y").await, 0x21);
}

#[tokio::test]
async fn an_alias_next_to_an_entity_of_the_same_original_name() {
    // The file defines its own `Adder` and imports the library's as
    // `LibAdder`: both are in the design, each where it is named
    let (_dir, path) = design(
        r#"
use lib::Adder as LibAdder;

entity Adder {
    in a: bit[8]
    in b: bit[8]
    out y: bit[8]
}
impl Adder {
    y = a - b
}

entity Top {
    in a: bit[8]
    in b: bit[8]
    out lib_sum: bit[8]
    out own_diff: bit[8]
}
impl Top {
    inst lib = LibAdder { a: a, b: b }
    inst own = Adder { a: a, b: b }
    lib_sum = lib.y
    own_diff = own.y
}
"#,
    );
    let mut tb = testbench(&path).await;
    tb.set("a", 9u64).set("b", 4u64);
    tb.step().await;
    assert_eq!(tb.get_u64("lib_sum").await, 13);
    assert_eq!(tb.get_u64("own_diff").await, 5);
}

#[tokio::test]
async fn a_renamed_constant() {
    let (_dir, path) = design(
        r#"
use lib::LIMIT as MAX;
use lib::{STEP as INC};

entity Top {
    in a: bit[8]
    out y: bit[8]
    out z: bit[8]
}
impl Top {
    y = a + MAX
    z = a + INC
}
"#,
    );
    let mut tb = testbench(&path).await;
    tb.set("a", 10u64);
    tb.step().await;
    assert_eq!(tb.get_u64("y").await, 17);
    assert_eq!(tb.get_u64("z").await, 12);
}

#[test]
fn imported_constants_are_in_the_design() {
    // Both the constant imported under its own name and the renamed one
    // are in the design's global block, not only in their module
    let (_dir, path) = design(
        r#"
use lib::{LIMIT, STEP as INC};

entity Top {
    in a: bit[8]
    out y: bit[8]
}
impl Top {
    y = a + LIMIT + INC
}
"#,
    );
    let hir = skalp_frontend::parse_and_build_hir_from_file(&path).expect("design builds");
    let mut names: Vec<_> = hir
        .implementations
        .iter()
        .filter(|i| i.entity == skalp_frontend::hir::EntityId::GLOBAL_IMPL)
        .flat_map(|i| i.constants.iter().map(|c| c.name.as_str()))
        .collect();
    names.sort_unstable();
    assert_eq!(names, ["INC", "LIMIT"]);
}

#[test]
fn an_alias_that_names_an_entity_of_the_file_is_an_error() {
    let (_dir, path) = design(
        r#"
use lib::Adder as Add;

entity Add {
    in a: bit[8]
    out y: bit[8]
}
impl Add {
    y = a
}
"#,
    );
    let err = skalp_frontend::parse_and_build_compilation_context(&path)
        .err()
        .expect("an alias that clashes with a definition is refused");
    let msg = format!("{err:#}");
    assert!(
        msg.contains("`Add`") && msg.contains("both defined there and imported"),
        "{msg}"
    );
}
