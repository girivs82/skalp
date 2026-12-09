//! Git dependencies end to end, against local repositories made with the
//! `git` client: fetching branches, tags, revisions and the default branch,
//! pinning in `skalp.lock`, updating, transitive and path dependencies, and
//! the errors a dependency graph can have

use skalp_package::lockfile::Lockfile;
use skalp_package::source::SourceKind;
use skalp_package::{resolve_project, PackageError, ResolveOptions, Update};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use tempfile::TempDir;

/// Run git in `dir`, with a fixed identity, and return its output
fn git(dir: &Path, args: &[&str]) -> String {
    let output = Command::new("git")
        .current_dir(dir)
        .args(["-c", "user.name=Test", "-c", "user.email=test@example.com"])
        .args(["-c", "commit.gpgsign=false", "-c", "tag.gpgsign=false"])
        .args(args)
        .output()
        .expect("git runs");
    assert!(
        output.status.success(),
        "git {args:?} failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8_lossy(&output.stdout).trim().to_string()
}

/// A git repository at `dir` on branch `branch`, holding `files`, in one
/// commit; returns the commit id
fn repo(dir: &Path, branch: &str, files: &[(&str, &str)]) -> String {
    fs::create_dir_all(dir).unwrap();
    git(dir, &["init", "--quiet", "-b", branch]);
    commit(dir, files, "initial")
}

/// Commit `files` to the repository at `dir`; returns the commit id
fn commit(dir: &Path, files: &[(&str, &str)], message: &str) -> String {
    for (path, text) in files {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    git(dir, &["add", "-A"]);
    git(dir, &["commit", "--quiet", "-m", message]);
    git(dir, &["rev-parse", "HEAD"])
}

fn package_manifest(name: &str, deps: &str) -> String {
    format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\n{deps}")
}

/// A project at `<temp>/app` whose manifest has `deps`
fn project(temp: &TempDir, deps: &str) -> PathBuf {
    let app = temp.path().join("app");
    fs::create_dir_all(&app).unwrap();
    fs::write(app.join("skalp.toml"), package_manifest("app", deps)).unwrap();
    app
}

fn options(temp: &TempDir) -> ResolveOptions {
    ResolveOptions {
        offline: false,
        update: Update::None,
        cache_dir: Some(temp.path().join("cache")),
    }
}

fn url(path: &Path) -> String {
    format!("file://{}", path.display())
}

fn locked_commit(app: &Path, name: &str) -> String {
    let lock = Lockfile::load(app.join("skalp.lock")).unwrap();
    match &lock.get_package(name).unwrap().source_kind {
        SourceKind::Git {
            commit: Some(commit),
            ..
        } => commit.clone(),
        other => panic!("`{name}` is not locked to a commit: {other:?}"),
    }
}

const LIB_SK: &str =
    "pub entity Inv {\n    in a: bit\n    out y: bit\n}\nimpl Inv {\n    y = !a\n}\n";

#[test]
fn fetches_branch_tag_rev_and_default_branch() {
    let temp = TempDir::new().unwrap();
    let lib = temp.path().join("lib");
    let first = repo(
        &lib,
        "trunk",
        &[
            ("skalp.toml", &package_manifest("lib", "")),
            ("src/lib.sk", LIB_SK),
        ],
    );
    git(&lib, &["tag", "v1"]);
    let second = commit(&lib, &[("src/extra.sk", "// two\n")], "second");
    git(&lib, &["branch", "dev", &first]);

    let cases = [
        (format!("{{ git = \"{}\" }}", url(&lib)), &second),
        (
            format!("{{ git = \"{}\", branch = \"dev\" }}", url(&lib)),
            &first,
        ),
        (
            format!("{{ git = \"{}\", tag = \"v1\" }}", url(&lib)),
            &first,
        ),
        (
            format!("{{ git = \"{}\", rev = \"{}\" }}", url(&lib), &first[..10]),
            &first,
        ),
    ];
    for (spec, expected) in cases {
        let temp_app = TempDir::new().unwrap();
        let app = project(&temp_app, &format!("lib = {spec}\n"));
        let resolved = resolve_project(&app, &options(&temp)).unwrap();

        assert_eq!(locked_commit(&app, "lib"), *expected, "{spec}");
        let package = &resolved.packages["lib"];
        assert!(package.root.join("src/lib.sk").exists(), "{spec}");
        assert!(
            !package.root.join(".git").exists(),
            "a checkout has no .git"
        );
        assert_eq!(package.module_dir, package.root.join("src"));
        assert_eq!(package.lib_file, Some(package.root.join("src/lib.sk")));
        assert_eq!(
            package.root.join("src/extra.sk").exists(),
            *expected == second,
            "{spec}"
        );
        assert_eq!(resolved.dependencies["lib"], "lib");
    }
}

#[test]
fn the_lockfile_pins_a_branch_until_updated() {
    let temp = TempDir::new().unwrap();
    let lib = temp.path().join("lib");
    let first = repo(
        &lib,
        "main",
        &[
            ("skalp.toml", &package_manifest("lib", "")),
            ("src/lib.sk", LIB_SK),
        ],
    );
    let app = project(
        &temp,
        &format!("lib = {{ git = \"{}\", branch = \"main\" }}\n", url(&lib)),
    );
    resolve_project(&app, &options(&temp)).unwrap();
    assert_eq!(locked_commit(&app, "lib"), first);
    let lock_text = fs::read_to_string(app.join("skalp.lock")).unwrap();

    // The branch moves on; the lockfile keeps the build where it was, and
    // is not rewritten
    let second = commit(&lib, &[("src/lib.sk", "// changed\n")], "second");
    let resolved = resolve_project(&app, &options(&temp)).unwrap();
    assert_eq!(locked_commit(&app, "lib"), first);
    assert_eq!(
        fs::read_to_string(app.join("skalp.lock")).unwrap(),
        lock_text
    );
    assert_eq!(
        fs::read_to_string(resolved.packages["lib"].root.join("src/lib.sk")).unwrap(),
        LIB_SK
    );

    // Updating moves it to the branch's new commit
    let update = ResolveOptions {
        update: Update::Packages(vec!["lib".to_string()]),
        ..options(&temp)
    };
    let resolved = resolve_project(&app, &update).unwrap();
    assert_eq!(locked_commit(&app, "lib"), second);
    assert_eq!(
        fs::read_to_string(resolved.packages["lib"].root.join("src/lib.sk")).unwrap(),
        "// changed\n"
    );
}

#[test]
fn a_locked_project_resolves_offline_from_the_cache() {
    let temp = TempDir::new().unwrap();
    let lib = temp.path().join("lib");
    repo(
        &lib,
        "main",
        &[
            ("skalp.toml", &package_manifest("lib", "")),
            ("src/lib.sk", LIB_SK),
        ],
    );
    let app = project(&temp, &format!("lib = {{ git = \"{}\" }}\n", url(&lib)));
    resolve_project(&app, &options(&temp)).unwrap();

    // The repository goes away: the cache and the lockfile are enough
    fs::rename(&lib, temp.path().join("gone")).unwrap();
    let offline = ResolveOptions {
        offline: true,
        ..options(&temp)
    };
    let resolved = resolve_project(&app, &offline).unwrap();
    assert!(resolved.packages["lib"].root.join("src/lib.sk").exists());

    // Without a lockfile entry, offline resolution has nothing to go on
    fs::remove_file(app.join("skalp.lock")).unwrap();
    let err = resolve_project(&app, &offline).unwrap_err();
    assert!(err.to_string().contains("offline"), "{err}");
}

#[test]
fn transitive_git_and_path_dependencies() {
    let temp = TempDir::new().unwrap();
    // `base` is a git repository; `mid` depends on it, and on `helpers`, a
    // path dependency inside mid's own repository
    let base = temp.path().join("base");
    repo(
        &base,
        "main",
        &[
            ("skalp.toml", &package_manifest("base", "")),
            ("src/lib.sk", LIB_SK),
        ],
    );
    let mid = temp.path().join("mid");
    repo(
        &mid,
        "main",
        &[
            (
                "skalp.toml",
                &format!(
                    "[package]\nname = \"mid-core\"\nversion = \"0.1.0\"\n\n[lib]\nname = \"midlib\"\npath = \"rtl/top.sk\"\n\n[dependencies]\nbase = {{ git = \"{}\" }}\nhelpers = {{ path = \"helpers\" }}\n",
                    url(&base)
                ),
            ),
            ("rtl/top.sk", LIB_SK),
            ("helpers/skalp.toml", &package_manifest("helpers", "")),
            ("helpers/lib.sk", LIB_SK),
        ],
    );
    let app = project(
        &temp,
        &format!("mid-core = {{ git = \"{}\" }}\n", url(&mid)),
    );
    let resolved = resolve_project(&app, &options(&temp)).unwrap();

    let names: Vec<_> = resolved.packages.keys().cloned().collect();
    assert_eq!(names, ["mid-core", "base", "helpers"]);
    // Imported by its [lib] name
    assert_eq!(resolved.dependencies["midlib"], "mid-core");
    let mid_pkg = &resolved.packages["mid-core"];
    assert_eq!(mid_pkg.module_dir, mid_pkg.root.join("rtl"));
    assert_eq!(mid_pkg.lib_file, Some(mid_pkg.root.join("rtl/top.sk")));
    assert_eq!(mid_pkg.dependencies["base"], "base");
    assert_eq!(mid_pkg.dependencies["helpers"], "helpers");
    let helpers = &resolved.packages["helpers"];
    assert_eq!(helpers.root, mid_pkg.root.join("helpers"));
    assert_eq!(helpers.lib_file, Some(helpers.root.join("lib.sk")));
    // A file of `helpers` belongs to it, not to `mid-core`
    assert_eq!(
        resolved
            .package_containing(&helpers.root.join("lib.sk"))
            .map(|p| p.name.as_str()),
        Some("helpers")
    );

    let lock = Lockfile::load(app.join("skalp.lock")).unwrap();
    let locked: Vec<_> = lock.packages.iter().map(|p| p.name.as_str()).collect();
    assert_eq!(locked, ["base", "helpers", "mid-core"]);
    assert_eq!(
        lock.get_package("mid-core").unwrap().dependencies,
        ["base", "helpers"]
    );
}

#[test]
fn a_renamed_dependency_is_imported_by_its_key() {
    let temp = TempDir::new().unwrap();
    let lib = temp.path().join("lib");
    repo(
        &lib,
        "main",
        &[
            (
                "skalp.toml",
                "[package]\nname = \"dsp-core\"\nversion = \"0.1.0\"\n[lib]\nname = \"dsp\"\n",
            ),
            ("src/lib.sk", LIB_SK),
        ],
    );
    let app = project(
        &temp,
        &format!(
            "filters = {{ git = \"{}\", package = \"dsp-core\" }}\n",
            url(&lib)
        ),
    );
    let resolved = resolve_project(&app, &options(&temp)).unwrap();
    assert_eq!(resolved.dependencies["filters"], "dsp-core");
}

#[test]
fn graph_errors() {
    let temp = TempDir::new().unwrap();

    // The repository holds another package than the dependency names
    let other = temp.path().join("other");
    repo(
        &other,
        "main",
        &[("skalp.toml", &package_manifest("other", ""))],
    );
    let app = project(&temp, &format!("lib = {{ git = \"{}\" }}\n", url(&other)));
    let err = resolve_project(&app, &options(&temp)).unwrap_err();
    assert!(err.to_string().contains("is package `other`"), "{err}");

    // A branch that does not exist
    let app = project(
        &temp,
        &format!(
            "other = {{ git = \"{}\", branch = \"nope\" }}\n",
            url(&other)
        ),
    );
    let err = resolve_project(&app, &options(&temp)).unwrap_err();
    assert!(err.to_string().contains("branch `nope`"), "{err}");

    // Packages depending on each other
    let a = temp.path().join("a");
    let b = temp.path().join("b");
    repo(
        &a,
        "main",
        &[(
            "skalp.toml",
            &package_manifest("a", &format!("b = {{ git = \"{}\" }}\n", url(&b))),
        )],
    );
    repo(
        &b,
        "main",
        &[(
            "skalp.toml",
            &package_manifest("b", &format!("a = {{ git = \"{}\" }}\n", url(&a))),
        )],
    );
    let app = project(&temp, &format!("a = {{ git = \"{}\" }}\n", url(&a)));
    let err = resolve_project(&app, &options(&temp)).unwrap_err();
    assert!(matches!(err, PackageError::CircularDependency(_)), "{err}");
    assert!(err.to_string().contains("a -> b -> a"), "{err}");

    // One package from two places
    let c = temp.path().join("c");
    repo(
        &c,
        "main",
        &[(
            "skalp.toml",
            &package_manifest("c", "other = { path = \"../somewhere\" }\n"),
        )],
    );
    fs::create_dir_all(temp.path().join("somewhere")).unwrap();
    fs::write(
        temp.path().join("somewhere/skalp.toml"),
        package_manifest("other", ""),
    )
    .unwrap();
    let app = project(
        &temp,
        &format!(
            "other = {{ git = \"{}\" }}\nc = {{ path = \"../c\" }}\n",
            url(&other)
        ),
    );
    let err = resolve_project(&app, &options(&temp)).unwrap_err();
    assert!(err.to_string().contains("from two sources"), "{err}");
}
