//! `skalp fmt` over every Skalp source of the repository: it may move white
//! space and nothing else, and formatting its own output changes nothing.

use skalp_frontend::formatter::format_skalp;
use skalp_frontend::parse::parse_with_errors;
use std::path::{Path, PathBuf};

fn skalp_sources(dir: &Path, found: &mut Vec<PathBuf>) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        let name = entry.file_name();
        if path.is_dir() {
            if name != "target" && name != ".git" {
                skalp_sources(&path, found);
            }
        } else if path.extension().is_some_and(|ext| ext == "sk") {
            found.push(path);
        }
    }
}

#[test]
fn every_source_of_the_repository_survives_formatting() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut sources = Vec::new();
    for dir in ["examples", "tests", "docs", "crates/skalp-stdlib"] {
        skalp_sources(&root.join(dir), &mut sources);
    }
    sources.sort();

    let mut formatted_files = 0;
    let mut problems = Vec::new();
    for path in &sources {
        let source = std::fs::read_to_string(path).expect("the source reads");
        // Fragments and deliberately broken fixtures are not formatted at all
        if !parse_with_errors(&source).1.is_empty() {
            continue;
        }
        formatted_files += 1;
        // `format_skalp` itself refuses a result that is not the same code
        let formatted = match format_skalp(&source) {
            Ok(formatted) => formatted,
            Err(error) => {
                problems.push(format!("{}: {error}", path.display()));
                continue;
            }
        };
        if formatted.lines().any(|line| line.ends_with(' ')) {
            problems.push(format!("{}: a line ends in spaces", path.display()));
        }
        match format_skalp(&formatted) {
            Ok(again) if again == formatted => {}
            Ok(_) => problems.push(format!(
                "{}: formatting the result changes it again",
                path.display()
            )),
            Err(error) => problems.push(format!("{} (second pass): {error}", path.display())),
        }
    }

    assert!(problems.is_empty(), "{}", problems.join("\n"));
    assert!(
        formatted_files > 300,
        "only {formatted_files} of {} sources were formatted",
        sources.len()
    );
}
