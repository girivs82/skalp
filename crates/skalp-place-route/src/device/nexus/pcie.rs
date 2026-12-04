//! The hard PCIe controller (`PCIELL`) of a CertusPro-NX device.
//!
//! The block holds the physical, data-link and transaction layers of up to
//! two links (link 0 up to four lanes, link 1 one lane) and their
//! configuration space. It talks to the SERDES lanes over dedicated PIPE
//! connections, not the fabric; the fabric sees its transaction-layer
//! streams, credit ports, user configuration-space port and register port.
//!
//! Its settings live in two places:
//! - the `MODESEL` enum of the block's tile (`PCIE_LL`): which links exist
//!   and how many lanes each takes (`4CH`, `2CH`, `1CH`, `2CH_1CH`,
//!   `1CH_1CH`, or `NONE`);
//! - its registers on the configuration bus at the `PCIE_LL` base address,
//!   described by the `PCIE_LL` IP type, one setting per primitive attribute
//!   (`LINK0_*`, `LINK1_*`). The IP type's `always_on` bits hold every
//!   register's default where the device data knows it. Lattice's tools
//!   write only the 32-bit registers that differ from their default, one
//!   register per bus write; [`register_writes`] gives the same set.

use super::ipblock::{apply_settings, RegisterImage};
use super::prjoxide_graph::TileBitsDb;
use skalp_lir::gate_netlist::Cell;
use std::collections::BTreeMap;

/// Cell types that place the PCIe controller: Lattice's primitive name.
const CELL_TYPES: [&str; 1] = ["PCIELL"];

/// The IP type of the block's registers.
pub const IPTYPE: &str = "PCIE_LL";

/// The block's region in the device's `baseaddr.json`.
pub const REGION: &str = "PCIE_LL";

/// The tile type that holds the block's mode.
pub const TILETYPE: &str = "PCIE_LL";

/// The setting that selects the links and their lanes, in the block's tile.
pub const MODE_SETTING: &str = "MODESEL";

/// Width of one register in bytes: the unit the block's registers are
/// written in.
pub const REGISTER_BYTES: u32 = 4;

/// Settings of the primitive that configure nothing in the bitstream.
const PRIMITIVE_ONLY: &[&str] = &["GSR"];

/// Whether a cell is the PCIe controller.
pub fn is_pcie(cell: &Cell) -> bool {
    let name = cell
        .cell_type
        .strip_prefix("BLACKBOX_")
        .unwrap_or(&cell.cell_type);
    CELL_TYPES.contains(&name)
}

/// A cell's setting value, without the quotes a string attribute may carry.
fn parameter<'a>(cell: &'a Cell, name: &str) -> Option<&'a str> {
    cell.parameters
        .get(name)
        .map(|v| v.trim().trim_matches('"'))
}

/// The cell's link mode (its `MODESEL`), which every design must give: the
/// primitive's default leaves the block unused.
pub fn mode(cell: &Cell) -> Result<&str, String> {
    parameter(cell, MODE_SETTING).ok_or_else(|| {
        format!(
            "PCIe controller '{}' has no {MODE_SETTING} setting (4CH, 2CH, 1CH, 2CH_1CH or 1CH_1CH)",
            cell.path
        )
    })
}

/// Whether a parameter is one the backend handles itself rather than a
/// register setting: the mode, settings without bitstream effect, the
/// netlist's own pin lists, the inputs the backend added and the site.
fn is_not_a_register(name: &str) -> bool {
    name == MODE_SETTING
        || PRIMITIVE_ONLY.contains(&name)
        || name == skalp_lir::gate_netlist::BLACKBOX_INPUTS_PARAM
        || name == skalp_lir::gate_netlist::BLACKBOX_OUTPUTS_PARAM
        || name == skalp_lir::gate_netlist::EXTRA_INPUTS_PARAM
        || name == super::hardip::LOC_PARAM
}

/// The register bits a cell's settings write, as `(byte offset from the
/// block's base address, bit, value)`: every bit of each 32-bit register
/// that is not at its known default. A setting the cell does not give takes
/// its value from `setting_defaults` (the device data's defaults file, see
/// [`super::ipblock::load_defaults`]), or else keeps the register's
/// default. A setting the block does not have is an error.
pub fn register_writes(
    registers: &TileBitsDb,
    setting_defaults: &BTreeMap<String, String>,
    cell: &Cell,
) -> Result<Vec<(u32, u32, bool)>, String> {
    let defaults = RegisterImage::defaults(registers);
    let mut image = defaults.clone();
    let known = apply_settings(registers, &mut image, |name| {
        parameter(cell, name)
            .map(str::to_string)
            .or_else(|| setting_defaults.get(name).cloned())
    })
    .map_err(|e| format!("PCIe controller '{}': {e}", cell.path))?;
    let mut unknown: Vec<&str> = cell
        .parameters
        .keys()
        .map(String::as_str)
        .filter(|name| !is_not_a_register(name) && !known.contains(name))
        .collect();
    if !unknown.is_empty() {
        unknown.sort_unstable();
        return Err(format!(
            "PCIe controller '{}' has settings this device's controller does not have: {}",
            cell.path,
            unknown.join(", ")
        ));
    }
    Ok(image
        .changed_registers(&defaults, REGISTER_BYTES)
        .into_iter()
        .flat_map(|(_, bits)| bits)
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;
    use skalp_lir::gate_netlist::Cell;

    fn controller(params: &[(&str, &str)]) -> Cell {
        let mut cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "PCIELL".to_string(),
            "lfcpnx".to_string(),
            0.0,
            "top.pcie".to_string(),
            vec![],
            vec![],
        );
        for (name, value) in params {
            cell.parameters.insert(name.to_string(), value.to_string());
        }
        cell
    }

    /// Two 32-bit registers: 0 with a fully known default (VID in bytes 2-3
    /// = 0x19AA, LINK0_EN bit 0 of byte 3 = 1, the rest 0), 4 without one
    /// (an enum SPEED in byte 7).
    fn registers() -> TileBitsDb {
        let mut words = String::new();
        let mut vid = String::new();
        for i in 0..16 {
            // byte 3 is the register's least significant byte here
            let (byte, bit) = (if i < 8 { 3 } else { 2 }, i % 8);
            vid.push_str(&format!("[(frame: {byte}, bit: {bit})],"));
        }
        words.push_str(&format!("\"LINK0_VID\": (bits: [{vid}]),"));
        words.push_str("\"LINK0_EN\": (bits: [[(frame: 1, bit: 0)]]),");
        let mut always_on = String::new();
        for byte in 0..4u32 {
            let value: u8 = match byte {
                3 => 0xAA,
                2 => 0x19,
                1 => 0x01,
                _ => 0,
            };
            for bit in 0..8 {
                let invert = value >> bit & 1 == 0;
                always_on.push_str(&format!("(frame: {byte}, bit: {bit}, invert: {invert}),"));
            }
        }
        ron::from_str(&format!(
            r#"(
                words: {{ {words} }},
                enums: {{
                    "LINK0_SPEED": (options: {{
                        "2P5G": [],
                        "5G": [(frame: 7, bit: 0)],
                        "8G": [(frame: 7, bit: 1)],
                    }}),
                }},
                always_on: [{always_on}],
            )"#
        ))
        .expect("test IP type parses")
    }

    fn value_of(bits: &[(u32, u32, bool)], byte: u32) -> u8 {
        bits.iter()
            .filter(|b| b.0 == byte && b.2)
            .fold(0, |v, b| v | 1 << b.1)
    }

    #[test]
    fn the_controller_is_recognised_by_its_primitive() {
        assert!(is_pcie(&controller(&[])));
        let mut other = controller(&[]);
        other.cell_type = "BLACKBOX_PCIELL".to_string();
        assert!(is_pcie(&other));
        other.cell_type = "PLL".to_string();
        assert!(!is_pcie(&other));
    }

    #[test]
    fn the_mode_must_be_given() {
        assert!(mode(&controller(&[])).is_err());
        assert_eq!(mode(&controller(&[("MODESEL", "\"4CH\"")])), Ok("4CH"));
    }

    #[test]
    fn defaults_write_nothing_and_settings_write_their_registers() {
        let db = registers();
        let none = register_writes(
            &db,
            &BTreeMap::new(),
            &controller(&[
                ("MODESEL", "4CH"),
                ("GSR", "ENABLED"),
                (skalp_lir::gate_netlist::EXTRA_INPUTS_PARAM, "3"),
                ("LOC", "PCIELL"),
            ]),
        )
        .expect("no settings");
        assert!(none.is_empty(), "{none:?}");
        // The default value given explicitly writes nothing either
        let same = register_writes(
            &db,
            &BTreeMap::new(),
            &controller(&[("LINK0_VID", "16'h19AA")]),
        )
        .expect("vid");
        assert!(same.is_empty(), "{same:?}");

        let writes = register_writes(
            &db,
            &BTreeMap::new(),
            &controller(&[("LINK0_VID", "0x1234"), ("LINK0_SPEED", "\"8G\"")]),
        )
        .expect("settings apply");
        // Both registers, whole: 64 bits
        assert_eq!(writes.len(), 64);
        assert_eq!(value_of(&writes, 3), 0x34);
        assert_eq!(value_of(&writes, 2), 0x12);
        // LINK0_EN keeps its default
        assert_eq!(value_of(&writes, 1), 0x01);
        assert_eq!(value_of(&writes, 7), 0b10);
    }

    #[test]
    fn unknown_settings_are_refused() {
        let err = register_writes(
            &registers(),
            &BTreeMap::new(),
            &controller(&[("LINK0_NOPE", "1")]),
        )
        .expect_err("no such setting");
        assert!(err.contains("LINK0_NOPE"), "{err}");
    }

    /// The device data's own registers: a vendor ID lands in bytes 2-3 of
    /// the register at 0x4040 (least significant byte last). With the
    /// device data's defaults, a design that changes nothing writes only the
    /// registers whose default is not known (Lattice's tools write those in
    /// every design), and the vendor ID adds its one register.
    #[test]
    fn device_data_vendor_id() {
        let Some(db) = crate::device::nexus::prjoxide_load::find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let Some(registers) =
            super::super::prjoxide_graph::load_iptype(&db, "LFCPNX", IPTYPE).expect("loads")
        else {
            eprintln!("no {IPTYPE} IP type in this database — skipping");
            return;
        };
        let defaults =
            super::super::ipblock::load_defaults(&db, "LFCPNX", IPTYPE).expect("defaults load");
        let starts = |writes: &[(u32, u32, bool)]| {
            let mut starts: Vec<u32> = writes.iter().map(|b| b.0 & !3).collect();
            starts.dedup();
            starts
        };
        let base = register_writes(&registers, &defaults, &controller(&[("MODESEL", "4CH")]))
            .expect("defaults apply");
        let writes = register_writes(
            &registers,
            &defaults,
            &controller(&[("LINK0_VENDOR_ID_ID1A", "16'h1234")]),
        )
        .expect("vendor ID applies");
        let mut expected = starts(&base);
        expected.push(0x4040);
        expected.sort_unstable();
        assert_eq!(starts(&writes), expected);
        assert_eq!(value_of(&writes, 0x4043), 0x34);
        assert_eq!(value_of(&writes, 0x4042), 0x12);
    }
}
