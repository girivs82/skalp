//! Dependencies in `skalp.toml`: building a project fetches its git
//! dependencies (and theirs), pins them in `skalp.lock`, and `use dep::Name`
//! imports from them.
//!
//! Before, `[dependencies]` was read by `skalp add` and nothing else: no
//! build resolved or fetched a dependency (path ones included), and git
//! dependencies failed with "not yet implemented".

use skalp_testing::Testbench;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::Once;

/// Keep the package cache of these tests out of the user's cache
fn use_test_cache() {
    static CACHE: Once = Once::new();
    CACHE.call_once(|| {
        let dir = std::env::temp_dir().join(format!("skalp-test-cache-{}", std::process::id()));
        std::env::set_var("SKALP_CACHE_DIR", dir);
    });
}

fn git(dir: &Path, args: &[&str]) {
    let output = Command::new("git")
        .current_dir(dir)
        .args(["-c", "user.name=Test", "-c", "user.email=test@example.com"])
        .args(["-c", "commit.gpgsign=false"])
        .args(args)
        .output()
        .expect("git runs");
    assert!(
        output.status.success(),
        "git {args:?}: {}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// Write `files` under `dir`
fn write(dir: &Path, files: &[(&str, &str)]) {
    for (path, text) in files {
        let path = dir.join(path);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
}

/// A git repository at `dir` holding `files`
fn repo(dir: &Path, files: &[(&str, &str)]) {
    write(dir, files);
    git(dir, &["init", "--quiet", "-b", "main"]);
    git(dir, &["add", "-A"]);
    git(dir, &["commit", "--quiet", "-m", "initial"]);
}

fn url(path: &Path) -> String {
    format!("file://{}", path.display())
}

/// `bitops`: a git package with a library file and a module directory. Its
/// module imports its own dependency `cells` (another git package) and its
/// own library file through `crate::`
fn packages(root: &Path) -> PathBuf {
    let cells = root.join("cells");
    repo(
        &cells,
        &[
            (
                "skalp.toml",
                "[package]\nname = \"cells\"\nversion = \"0.1.0\"\n",
            ),
            (
                "src/lib.sk",
                r#"
pub entity Xor2 {
    in a: bit[8]
    in b: bit[8]
    out y: bit[8]
}
impl Xor2 {
    y = a ^ b
}
"#,
            ),
        ],
    );
    let bitops = root.join("bitops");
    repo(
        &bitops,
        &[
            (
                "skalp.toml",
                &format!(
                    "[package]\nname = \"bit-ops\"\nversion = \"0.1.0\"\n\n[dependencies]\ncells = {{ git = \"{}\" }}\n",
                    url(&cells)
                ),
            ),
            (
                "src/lib.sk",
                r#"
pub entity Invert {
    in a: bit[8]
    out y: bit[8]
}
impl Invert {
    y = ~a
}
"#,
            ),
            (
                "src/mix.sk",
                r#"
use cells::Xor2;
use crate::src::lib::Invert;

// a ^ ~b
pub entity XorNot {
    in a: bit[8]
    in b: bit[8]
    out y: bit[8]
}
impl XorNot {
    inst inv = Invert { a: b }
    inst x = Xor2 { a: a, b: inv.y }
    y = x.y
}
"#,
            ),
        ],
    );
    bitops
}

/// A project depending on `bit-ops` by `spec`, whose main file is `top`
fn project(root: &Path, spec: &str, top: &str) -> PathBuf {
    let app = root.join("app");
    write(
        &app,
        &[
            (
                "skalp.toml",
                &format!(
                    "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nbit-ops = {spec}\n"
                ),
            ),
            ("src/main.sk", top),
        ],
    );
    app
}

const TOP: &str = r#"
use bit_ops::Invert;
use bit_ops::mix::XorNot;

entity Top {
    in a: bit[8]
    in b: bit[8]
    out inverted: bit[8]
    out mixed: bit[8]
}
impl Top {
    inst inv = Invert { a: a }
    inst mix = XorNot { a: a, b: b }
    inverted = inv.y
    mixed = mix.y
}
"#;

async fn run(main: &Path) -> (u64, u64) {
    let mut tb = Testbench::behavioral(main.to_str().unwrap())
        .await
        .unwrap_or_else(|e| panic!("design builds: {e:#}"));
    tb.set("a", 0x0Fu64).set("b", 0x3Cu64);
    tb.step().await;
    (tb.get_u64("inverted").await, tb.get_u64("mixed").await)
}

#[tokio::test]
async fn a_git_dependency_and_its_own_dependency() {
    use_test_cache();
    let temp = tempfile::tempdir().unwrap();
    let bitops = packages(temp.path());
    let app = project(
        temp.path(),
        &format!("{{ git = \"{}\", branch = \"main\" }}", url(&bitops)),
        TOP,
    );

    let (inverted, mixed) = run(&app.join("src/main.sk")).await;
    assert_eq!(inverted, 0xF0);
    assert_eq!(mixed, 0x0F ^ !0x3Cu64 & 0xFF);

    let lock = std::fs::read_to_string(app.join("skalp.lock")).unwrap();
    assert!(lock.contains("name = \"bit-ops\""), "{lock}");
    assert!(lock.contains("name = \"cells\""), "{lock}");
    assert!(lock.contains("commit = "), "{lock}");
}

#[tokio::test]
async fn a_path_dependency() {
    use_test_cache();
    let temp = tempfile::tempdir().unwrap();
    packages(temp.path());
    let app = project(temp.path(), "{ path = \"../bitops\" }", TOP);

    let (inverted, mixed) = run(&app.join("src/main.sk")).await;
    assert_eq!(inverted, 0xF0);
    assert_eq!(mixed, 0x0F ^ !0x3Cu64 & 0xFF);
}

#[tokio::test]
async fn code_sees_only_its_own_dependencies() {
    use_test_cache();
    let temp = tempfile::tempdir().unwrap();
    let bitops = packages(temp.path());
    // `cells` is a dependency of `bit-ops`, not of the project
    let app = project(
        temp.path(),
        &format!("{{ git = \"{}\" }}", url(&bitops)),
        r#"
use cells::Xor2;

entity Top {
    in a: bit[8]
    out y: bit[8]
}
impl Top {
    inst x = Xor2 { a: a, b: a }
    y = x.y
}
"#,
    );
    let err = match skalp_frontend::parse_and_build_compilation_context(&app.join("src/main.sk")) {
        Ok(_) => panic!("`cells` is not a dependency of the project"),
        Err(e) => format!("{e:#}"),
    };
    assert!(err.contains("cells"), "{err}");
}

#[tokio::test]
async fn a_bad_dependency_is_reported() {
    use_test_cache();
    let temp = tempfile::tempdir().unwrap();
    let app = project(
        temp.path(),
        &format!("{{ git = \"{}\" }}", url(&temp.path().join("missing"))),
        TOP,
    );
    let err = match skalp_frontend::parse_and_build_compilation_context(&app.join("src/main.sk")) {
        Ok(_) => panic!("the repository does not exist"),
        Err(e) => format!("{e:#}"),
    };
    assert!(err.contains("resolving the dependencies"), "{err}");
    assert!(err.contains("missing"), "{err}");
}
