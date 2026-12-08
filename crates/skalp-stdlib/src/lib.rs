#![allow(dead_code, unused_variables, unused_imports)]
//! SKALP Standard Library
//!
//! Components are context-agnostic: they work in both sync and async (NCL)
//! contexts. The parent entity's context determines interpretation:
//!
//!   - `async entity` parent: barriers become NCL completion detection points.
//!     Each stage between barriers is a self-timed async pipeline stage.
//!   - Sync clocked parent: barriers become pipeline registers.
//!   - Sync combinational parent: barriers are ignored.
//!
//! Arithmetic operators (`+`, `-`) lower to `std_adder` which maps to
//! CARRY4/CCU2 hard chains. The `*` operator lowers to `std_multiplier`
//! which decomposes into a chain of adder stages — no circular dependency.

/// Get the list of all standard library components
pub fn get_components() -> Vec<(&'static str, &'static str)> {
    vec![
        // Arithmetic (context-agnostic, barrier-annotated)
        ("adder", ADDER_SK),
        ("multiplier", MULTIPLIER_SK),
        ("comparator", COMPARATOR_SK),
        ("barrel_shifter", BARREL_SHIFTER_SK),
        // Stateful (context-agnostic, barrier-annotated)
        ("counter", COUNTER_SK),
        ("shift_register", SHIFT_REGISTER_SK),
        // Infrastructure (sync-only for now)
        ("fifo", FIFO_SK),
        ("uart", UART_SK),
        ("axi4_lite", AXI4_LITE_SK),
    ]
}

// Context-agnostic components (work in both sync and async)
pub const ADDER_SK: &str = include_str!("../components/adder.sk");
pub const MULTIPLIER_SK: &str = include_str!("../components/multiplier.sk");
pub const COMPARATOR_SK: &str = include_str!("../components/comparator.sk");
pub const BARREL_SHIFTER_SK: &str = include_str!("../components/barrel_shifter.sk");
pub const COUNTER_SK: &str = include_str!("../components/counter.sk");
pub const SHIFT_REGISTER_SK: &str = include_str!("../components/shift_register.sk");

// Sync-only components (need async variants later)
pub const FIFO_SK: &str = include_str!("../components/fifo.sk");
pub const UART_SK: &str = include_str!("../components/uart.sk");
pub const AXI4_LITE_SK: &str = include_str!("../components/axi4_lite.sk");

/// The simulation models of a device family's vendor primitives, as
/// (file name, source) pairs: what a design built for one of the family's
/// devices may instantiate without declaring. `family` is a primitive-library
/// family name (`nexus`); a family without models gives `None`.
pub fn primitive_models(family: &str) -> Option<&'static [(&'static str, &'static str)]> {
    match family {
        "nexus" => Some(&NEXUS_PRIMITIVES),
        _ => None,
    }
}

/// Nexus (CrossLink-NX, Certus-NX, CertusPro-NX, MachXO5-NX) primitive models
const NEXUS_PRIMITIVES: [(&str, &str); 1] = [(
    "skalp/primitives/nexus/ddr.sk",
    include_str!("../skalp/primitives/nexus/ddr.sk"),
)];

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_components_available() {
        let components = get_components();
        assert!(!components.is_empty());
        assert!(components.iter().any(|(name, _)| *name == "counter"));
        assert!(components.iter().any(|(name, _)| *name == "fifo"));
    }

    #[test]
    fn primitive_models_by_family() {
        let nexus = primitive_models("nexus").expect("nexus models");
        assert!(nexus.iter().any(|(_, src)| src.contains("entity ODDRX4")));
        assert!(primitive_models("none").is_none());
    }
}

include!(concat!(env!("OUT_DIR"), "/embedded.rs"));

/// Write the embedded standard library to `dir`, unless a complete copy is
/// already there, and return `dir`.
///
/// `dir` should name the compiler version and the library's contents (see
/// [`embedded_fingerprint`]), so a copy is written once and never edited in
/// place: a copy is complete once its marker file exists, and the marker is
/// written last.
pub fn materialize(dir: &std::path::Path) -> std::io::Result<std::path::PathBuf> {
    let marker = dir.join(".complete");
    if marker.exists() {
        return Ok(dir.to_path_buf());
    }
    for (rel, contents) in EMBEDDED_FILES {
        let path = dir.join(rel);
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent)?;
        }
        // Write to a temporary name and rename, so a reader in another process
        // never sees half a file.
        let tmp = path.with_extension(format!("tmp{}", std::process::id()));
        std::fs::write(&tmp, contents)?;
        std::fs::rename(&tmp, &path)?;
    }
    std::fs::write(&marker, b"")?;
    Ok(dir.to_path_buf())
}

/// A short hash of the embedded files, for naming the directory they are
/// written to.
pub fn embedded_fingerprint() -> String {
    // FNV-1a: stable across Rust versions, unlike `DefaultHasher`.
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for (rel, contents) in EMBEDDED_FILES {
        for byte in rel.bytes().chain([0]).chain(contents.bytes()).chain([0]) {
            hash ^= u64::from(byte);
            hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
        }
    }
    format!("{hash:016x}")
}

#[cfg(test)]
mod embedded_tests {
    use super::*;

    #[test]
    fn the_embedded_library_has_the_floating_point_implementations() {
        let names: Vec<&str> = EMBEDDED_FILES.iter().map(|(p, _)| *p).collect();
        for required in [
            "skalp/numeric/fp.sk",
            "skalp/numeric/traits.sk",
            "skalp/arithmetic/ops.sk",
            "components/adder.sk",
        ] {
            assert!(
                names.contains(&required),
                "{required} missing from {names:?}"
            );
        }
        assert!(!names
            .iter()
            .any(|p| p.starts_with("examples/") || p.starts_with("src/")));
    }

    #[test]
    fn materialize_writes_every_file_once() {
        let dir = std::env::temp_dir().join(format!("skalp-stdlib-test-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        materialize(&dir).unwrap();
        for (rel, contents) in EMBEDDED_FILES {
            assert_eq!(std::fs::read_to_string(dir.join(rel)).unwrap(), *contents);
        }
        // A second call finds the marker and leaves the copy alone.
        std::fs::write(dir.join("skalp/numeric/fp.sk"), "edited").unwrap();
        materialize(&dir).unwrap();
        assert_eq!(
            std::fs::read_to_string(dir.join("skalp/numeric/fp.sk")).unwrap(),
            "edited"
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
