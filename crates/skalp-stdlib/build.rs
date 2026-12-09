//! Embed the standard library's source files in the crate.
//!
//! A `skalp` binary that cannot find the standard library on disk (a release
//! download, `cargo install`) uses this copy, written out to a cache
//! directory. Without the standard library every floating-point operator
//! lacks its trait implementation.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

/// Directories of the crate whose files are not part of the library.
const SKIPPED_DIRS: &[&str] = &["src", "examples", "target"];

/// Extensions of the files the module resolver reads.
const EMBEDDED_EXTENSIONS: &[&str] = &["sk", "skh", "toml"];

fn collect(root: &Path, dir: &Path, files: &mut Vec<PathBuf>) {
    let mut entries: Vec<_> = std::fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("reading {}: {e}", dir.display()))
        .map(|e| e.expect("directory entry").path())
        .collect();
    entries.sort();
    for path in entries {
        let rel = path.strip_prefix(root).expect("under the crate root");
        if path.is_dir() {
            let top = rel.components().next().and_then(|c| c.as_os_str().to_str());
            if rel.components().count() == 1 && top.is_some_and(|t| SKIPPED_DIRS.contains(&t)) {
                continue;
            }
            collect(root, &path, files);
        } else if rel.components().count() > 1 || rel.extension().is_some_and(|e| e == "sk") {
            // Top-level files of the crate: only its `.sk` sources (not
            // Cargo.toml).
            if path
                .extension()
                .and_then(|e| e.to_str())
                .is_some_and(|e| EMBEDDED_EXTENSIONS.contains(&e))
            {
                files.push(path);
            }
        }
    }
}

fn main() {
    let root = PathBuf::from(std::env::var("CARGO_MANIFEST_DIR").expect("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    collect(&root, &root, &mut files);

    let mut out = String::from(
        "/// The standard library's files: path relative to the library root, contents.\n\
         pub static EMBEDDED_FILES: &[(&str, &str)] = &[\n",
    );
    for path in &files {
        let rel = path
            .strip_prefix(&root)
            .unwrap()
            .to_str()
            .expect("UTF-8 path")
            .replace('\\', "/");
        writeln!(
            out,
            "    ({rel:?}, include_str!({:?})),",
            path.to_str().unwrap()
        )
        .unwrap();
        println!("cargo:rerun-if-changed={}", path.display());
    }
    out.push_str("];\n");
    // New files in any library directory re-run the scan.
    for dir in ["components", "skalp", "libraries"] {
        println!("cargo:rerun-if-changed={}", root.join(dir).display());
    }
    println!("cargo:rerun-if-changed={}", root.display());

    let dest = PathBuf::from(std::env::var("OUT_DIR").expect("OUT_DIR")).join("embedded.rs");
    std::fs::write(dest, out).expect("writing embedded.rs");
}
