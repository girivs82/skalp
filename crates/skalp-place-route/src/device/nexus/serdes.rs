//! The settings of a SERDES quad (Lattice's `PCSX4` primitive) of a
//! CertusPro-NX device.
//!
//! A quad is four lanes, each with its own register block on the
//! configuration bus (region `PCS_LANE<n>` of the device's `baseaddr.json`,
//! described by the `PCS_LANE` IP type) and its own tile (`PCS_<n>`); the
//! quad's own settings are in its first lane's tile. A `PCSX4` parameter
//! `CH<k>_<name>` is lane `k`'s `<name>`:
//! - a setting of the `PCS_LANE` IP type is a lane register;
//! - a setting that some lane tile other than the quad's first has is a lane
//!   tile setting (a lane whose tile lacks it has no bit for it);
//! - a setting only the first lane's tile has is the quad's, and every lane
//!   that gives it must give the same value.
//!
//! A parameter without a lane is a setting of the first lane's tile, apart
//! from the bonding mode (`TX_BOND_MODE` = `RX_BOND_MODE`, the tile's word
//! `BOND_MODE`) and the parameters with no bits of their own.
//!
//! A setting the cell does not give takes its default from the device data:
//! the primitive's own defaults file (`PCSX4.defaults.json`, full parameter
//! names) over the lane registers' (`PCS_LANE.defaults.json`) and the tile
//! settings' (`PCS_QUAD.defaults.json`). The tile's use flags have no
//! default: `LANE_USED` and `QUAD_USED` are on in every quad a design uses,
//! and `PMACLKIN_USED` is on for a lane whose `PMACLKIN` the design drives.
//!
//! Every known bit of each lane's registers is written, as prjoxide's packer
//! writes the whole block.

use super::ipblock::{apply_settings, parse_bits, BusBit, RegisterImage};
use super::prjoxide_graph::TileBitsDb;
use skalp_lir::gate_netlist::Cell;
use std::collections::BTreeMap;

/// The IP type of a lane's registers.
pub const LANE_IPTYPE: &str = "PCS_LANE";

/// The defaults file of the settings in the lane and quad tiles.
pub const TILE_DEFAULTS: &str = "PCS_QUAD";

/// A lane's register region in `baseaddr.json`: this and the device's lane
/// number.
pub const LANE_REGION_PREFIX: &str = "PCS_LANE";

/// The primitive's parameters that set no bits of their own.
const NO_BITS: &[&str] = &["GSR", "LANE_ID", "PROTOCOL", "DATARATE", "GRP_NAME"];

/// The lane parameters (`CH<k>_<name>`) that set no bits of their own.
const LANE_NO_BITS: &[&str] = &["HINT", "MISC_CTRL"];

/// The parameters that together give the bonding mode, which must be equal.
const BOND_PARAMS: [&str; 2] = ["TX_BOND_MODE", "RX_BOND_MODE"];

/// The quad tile's word for the bonding mode.
const BOND_SETTING: &str = "BOND_MODE";

/// Use flags with no default, on in every tile of a quad in use.
const USED_SETTINGS: &[&str] = &["LANE_USED", "QUAD_USED"];

/// A lane tile's flag for its `PMACLKIN` input: on when the design drives
/// the input.
const CLOCK_IN_USE: (&str, &str) = ("PMACLKIN_USED", "PMACLKIN");

/// Lanes in a quad.
const LANES: usize = super::hardip::LANES_PER_QUAD as usize;

/// The device data a quad's settings come from.
pub struct QuadData<'a> {
    /// The `PCS_LANE` IP type
    pub lane_registers: &'a TileBitsDb,
    /// Its settings' defaults, by setting
    pub lane_defaults: &'a BTreeMap<String, String>,
    /// The tile settings' defaults, by setting
    pub tile_defaults: &'a BTreeMap<String, String>,
    /// The primitive's own defaults, by parameter
    pub primitive_defaults: &'a BTreeMap<String, String>,
    /// The tile types of the quad's lanes, in lane order
    pub lane_tiles: [&'a TileBitsDb; LANES],
}

/// A tile setting's value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TileValue {
    /// An enum's option
    Option(String),
    /// A word's bits, least significant first
    Word(Vec<bool>),
}

/// What a quad cell's settings write.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct QuadSettings {
    /// Per lane: every known bit of its registers, as (byte offset from the
    /// lane's base address, bit, value)
    pub lane_registers: Vec<Vec<BusBit>>,
    /// Per lane: its tile's settings (the first lane's include the quad's)
    pub tiles: Vec<BTreeMap<String, TileValue>>,
}

/// A cell's setting value, without the quotes a string attribute may carry.
fn parameter<'a>(cell: &'a Cell, name: &str) -> Option<&'a str> {
    cell.parameters
        .get(name)
        .map(|v| v.trim().trim_matches('"'))
}

/// Whether a parameter is the netlist's own rather than a setting.
fn is_netlist_param(name: &str) -> bool {
    name == skalp_lir::gate_netlist::BLACKBOX_INPUTS_PARAM
        || name == skalp_lir::gate_netlist::BLACKBOX_OUTPUTS_PARAM
        || name == skalp_lir::gate_netlist::EXTRA_INPUTS_PARAM
        || name == super::hardip::LOC_PARAM
}

/// Whether a tile type has a setting.
fn has_setting(db: &TileBitsDb, name: &str) -> bool {
    db.enums().any(|(n, _)| n == name) || db.word_names().any(|n| n == name)
}

/// The settings of a quad cell. `drives` says whether the cell connects a
/// port (`CH<k>_PMACLKIN`).
pub fn settings(
    data: &QuadData<'_>,
    cell: &Cell,
    drives: impl Fn(&str) -> bool,
) -> Result<QuadSettings, String> {
    let err = |message: String| format!("SERDES quad '{}': {message}", cell.path);
    let value = |full: &str, base: &str, defaults: &BTreeMap<String, String>| {
        parameter(cell, full)
            .map(str::to_string)
            .or_else(|| data.primitive_defaults.get(full).cloned())
            .or_else(|| defaults.get(base).cloned())
    };
    let first = data.lane_tiles[0];
    // Lane tile settings: those some other lane's tile has
    let lane_setting = |name: &str| data.lane_tiles[1..].iter().any(|db| has_setting(db, name));

    // The lanes' registers
    let mut out = QuadSettings::default();
    let defaults = RegisterImage::defaults(data.lane_registers);
    let mut register_names = Vec::new();
    for k in 0..LANES {
        let mut image = defaults.clone();
        let known = apply_settings(data.lane_registers, &mut image, |name| {
            value(&format!("CH{k}_{name}"), name, data.lane_defaults)
        })
        .map_err(|e| err(format!("lane {k}: {e}")))?;
        register_names = known.into_iter().map(str::to_string).collect();
        out.lane_registers.push(image.bits().collect());
    }

    // The tiles' settings, quad settings into the first lane's
    out.tiles = vec![BTreeMap::new(); LANES];
    let mut quad_from: BTreeMap<String, (usize, TileValue)> = BTreeMap::new();
    for (k, db) in data.lane_tiles.iter().enumerate() {
        let mut names: Vec<(&str, bool)> = db.enums().map(|(n, _)| (n, false)).collect();
        names.extend(db.word_names().map(|n| (n, true)));
        for (name, word) in names {
            let quad = k == 0 && !lane_setting(name);
            let tile_value = if USED_SETTINGS.contains(&name) {
                TileValue::Option("ENABLED".to_string())
            } else if name == CLOCK_IN_USE.0 {
                let on = drives(&format!("CH{k}_{}", CLOCK_IN_USE.1));
                TileValue::Option(if on { "ENABLED" } else { "DISABLED" }.to_string())
            } else if word && name == BOND_SETTING {
                let [tx, rx] = BOND_PARAMS.map(|p| value(p, name, data.tile_defaults));
                let (Some(tx), Some(rx)) = (tx, rx) else {
                    return Err(err(format!("no value for {BOND_SETTING}")));
                };
                let bits = |v: &str| {
                    parse_bits(v).ok_or_else(|| err(format!("{BOND_SETTING}={v} is not a number")))
                };
                let (tx_bits, rx_bits) = (bits(&tx)?, bits(&rx)?);
                let same = (0..tx_bits.len().max(rx_bits.len())).all(|i| {
                    tx_bits.get(i).copied().unwrap_or(false)
                        == rx_bits.get(i).copied().unwrap_or(false)
                });
                if !same {
                    return Err(err(format!(
                        "{}={tx} and {}={rx} must be equal",
                        BOND_PARAMS[0], BOND_PARAMS[1]
                    )));
                }
                TileValue::Word(tx_bits)
            } else if quad {
                // The quad's: from the parameter without a lane, or from the
                // lanes that give it, which must agree
                let mut given: Option<(String, String)> =
                    parameter(cell, name).map(|v| (name.to_string(), v.to_string()));
                for lane in 0..LANES {
                    let full = format!("CH{lane}_{name}");
                    let Some(v) = parameter(cell, &full) else {
                        continue;
                    };
                    match &given {
                        Some((other, w)) if w != v => {
                            return Err(err(format!(
                                "{other}={w} and {full}={v}: the quad has one {name}"
                            )))
                        }
                        Some(_) => {}
                        None => given = Some((full, v.to_string())),
                    }
                }
                let v = given
                    .map(|(_, v)| v)
                    .or_else(|| value(name, name, data.tile_defaults))
                    .or_else(|| value(&format!("CH0_{name}"), name, data.tile_defaults))
                    .ok_or_else(|| err(format!("no value for {name}")))?;
                tile_from(name, word, &v).map_err(err)?
            } else {
                let full = format!("CH{k}_{name}");
                let v = value(&full, name, data.tile_defaults)
                    .ok_or_else(|| err(format!("no value for {full}")))?;
                tile_from(name, word, &v).map_err(err)?
            };
            if quad {
                quad_from.insert(name.to_string(), (k, tile_value.clone()));
            }
            out.tiles[k].insert(name.to_string(), tile_value);
        }
    }

    // Every parameter is one of these
    for name in cell.parameters.keys() {
        if is_netlist_param(name)
            || NO_BITS.contains(&name.as_str())
            || BOND_PARAMS.contains(&name.as_str())
        {
            continue;
        }
        let (lane, base) = super::hardip::split_lane(name);
        let known = if lane.is_empty() {
            has_setting(first, base)
        } else {
            let k = super::hardip::lane_of_port(name).unwrap_or(usize::MAX as u32) as usize;
            k < LANES
                && (LANE_NO_BITS.contains(&base)
                    || register_names.iter().any(|r| r == base)
                    || lane_setting(base)
                    || has_setting(first, base))
        };
        if !known {
            return Err(err(format!(
                "{name} is not a setting of this device's quad"
            )));
        }
    }
    Ok(out)
}

/// A tile setting's value from its text.
fn tile_from(name: &str, word: bool, text: &str) -> Result<TileValue, String> {
    if word {
        parse_bits(text)
            .map(TileValue::Word)
            .ok_or_else(|| format!("{name}={text} is not a number"))
    } else {
        Ok(TileValue::Option(text.trim().trim_matches('"').to_string()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use skalp_lir::gate_netlist::Cell;

    fn quad(params: &[(&str, &str)]) -> Cell {
        let mut cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "PCSX4".to_string(),
            "lfcpnx".to_string(),
            0.0,
            "top.quad".to_string(),
            vec![],
            vec![],
        );
        for (name, value) in params {
            cell.parameters.insert(name.to_string(), value.to_string());
        }
        cell
    }

    /// A lane register block with a word W (byte 0) and an enum E (byte 1,
    /// bit 0); lane tiles: the first with the quad's MODE and a lane's
    /// LANE_EN, the others with LANE_EN (lane 1 without), all with
    /// LANE_USED.
    struct Fixture {
        registers: TileBitsDb,
        first: TileBitsDb,
        lane: TileBitsDb,
        lane1: TileBitsDb,
        lane_defaults: BTreeMap<String, String>,
        tile_defaults: BTreeMap<String, String>,
        primitive_defaults: BTreeMap<String, String>,
    }

    fn fixture() -> Fixture {
        let parse = |text: &str| -> TileBitsDb { ron::from_str(text).expect("parses") };
        let lane_enums = r#""LANE_EN": (options: {"DISABLED": [], "ENABLED": [(frame: 0, bit: 0)]}),
            "LANE_USED": (options: {"DISABLED": [], "ENABLED": [(frame: 22, bit: 0)]}),"#;
        let map = |pairs: &[(&str, &str)]| -> BTreeMap<String, String> {
            pairs
                .iter()
                .map(|(k, v)| (k.to_string(), v.to_string()))
                .collect()
        };
        Fixture {
            registers: parse(
                r#"(words: {"W": (bits: [[(frame: 0, bit: 0)], [(frame: 0, bit: 1)]])},
                    enums: {"E": (options: {"OFF": [], "ON": [(frame: 1, bit: 0)]})})"#,
            ),
            first: parse(&format!(
                r#"(enums: {{ {lane_enums}
                    "MODE": (options: {{"A": [], "B": [(frame: 5, bit: 0)]}}),
                    "QUAD_USED": (options: {{"DISABLED": [], "ENABLED": [(frame: 1, bit: 0)]}}),
                }}, words: {{"BOND_MODE": (bits: [[(frame: 38, bit: 0)], [(frame: 39, bit: 0)]])}})"#
            )),
            lane: parse(&format!("(enums: {{ {lane_enums} }})")),
            lane1: parse(
                r#"(enums: {"LANE_USED": (options: {"DISABLED": [], "ENABLED": [(frame: 22, bit: 0)]})})"#,
            ),
            lane_defaults: map(&[("W", "2'b01"), ("E", "OFF")]),
            tile_defaults: map(&[
                ("LANE_EN", "DISABLED"),
                ("MODE", "A"),
                ("BOND_MODE", "2'h0"),
            ]),
            primitive_defaults: map(&[("CH2_W", "2'b11")]),
        }
    }

    fn data(f: &Fixture) -> QuadData<'_> {
        QuadData {
            lane_registers: &f.registers,
            lane_defaults: &f.lane_defaults,
            tile_defaults: &f.tile_defaults,
            primitive_defaults: &f.primitive_defaults,
            lane_tiles: [&f.first, &f.lane1, &f.lane, &f.lane],
        }
    }

    fn register(bits: &[BusBit], byte: u32) -> u8 {
        bits.iter()
            .filter(|b| b.0 == byte && b.2)
            .fold(0, |v, b| v | 1 << b.1)
    }

    #[test]
    fn lanes_take_their_own_settings_and_the_defaults() {
        let f = fixture();
        let cell = quad(&[
            ("CH1_E", "\"ON\""),
            ("CH3_W", "2'b10"),
            ("CH0_LANE_EN", "ENABLED"),
        ]);
        let s = settings(&data(&f), &cell, |_| false).expect("applies");
        let w: Vec<u8> = s.lane_registers.iter().map(|r| register(r, 0)).collect();
        // The register default, the primitive's own default on lane 2, the cell's on lane 3
        assert_eq!(w, [0b01, 0b01, 0b11, 0b10]);
        let e: Vec<u8> = s.lane_registers.iter().map(|r| register(r, 1)).collect();
        assert_eq!(e, [0, 1, 0, 0]);
        let opt = |v: &str| TileValue::Option(v.to_string());
        assert_eq!(s.tiles[0]["LANE_EN"], opt("ENABLED"));
        assert_eq!(s.tiles[2]["LANE_EN"], opt("DISABLED"));
        assert!(!s.tiles[1].contains_key("LANE_EN"));
        assert_eq!(s.tiles[3]["LANE_USED"], opt("ENABLED"));
        assert_eq!(s.tiles[0]["QUAD_USED"], opt("ENABLED"));
        assert_eq!(s.tiles[0]["MODE"], opt("A"));
        assert!(
            matches!(&s.tiles[0]["BOND_MODE"], TileValue::Word(b) if b.iter().all(|on| !on)),
            "{:?}",
            s.tiles[0]["BOND_MODE"]
        );
    }

    #[test]
    fn quad_settings_come_from_any_lane_and_must_agree() {
        let f = fixture();
        let opt = |v: &str| TileValue::Option(v.to_string());
        let cell = quad(&[("CH0_MODE", "B"), ("CH2_MODE", "B")]);
        let s = settings(&data(&f), &cell, |_| false).expect("agree");
        assert_eq!(s.tiles[0]["MODE"], opt("B"));
        let cell = quad(&[("CH0_MODE", "B"), ("CH2_MODE", "A")]);
        assert!(settings(&data(&f), &cell, |_| false).is_err());
        // The bonding mode: both parameters, equal
        let cell = quad(&[("TX_BOND_MODE", "2'b10"), ("RX_BOND_MODE", "2'b10")]);
        let s = settings(&data(&f), &cell, |_| false).expect("equal");
        assert_eq!(s.tiles[0]["BOND_MODE"], TileValue::Word(vec![false, true]));
        let cell = quad(&[("TX_BOND_MODE", "2'b10"), ("RX_BOND_MODE", "2'b00")]);
        assert!(settings(&data(&f), &cell, |_| false).is_err());
        // Unknown settings, and ones with no bits
        let cell = quad(&[("CH1_NOPE", "1")]);
        let error = settings(&data(&f), &cell, |_| false).expect_err("unknown");
        assert!(error.contains("CH1_NOPE"), "{error}");
        let cell = quad(&[("CH1_HINT", "x"), ("PROTOCOL", "PCIE"), ("GSR", "ENABLED")]);
        assert!(settings(&data(&f), &cell, |_| false).is_ok());
    }

    /// PCIe x4 on the device data: every lane in PCIe mode, the quad bonded
    /// as one x4 link.
    #[test]
    fn device_data_pcie_x4() {
        let Some(db) = crate::device::nexus::prjoxide_load::find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let load = |iptype: &str| {
            crate::device::nexus::prjoxide_graph::load_iptype(&db, "LFCPNX", iptype).expect("loads")
        };
        let Some(registers) = load(LANE_IPTYPE) else {
            eprintln!("no {LANE_IPTYPE} in this database — skipping");
            return;
        };
        let defaults = |name: &str| {
            crate::device::nexus::ipblock::load_defaults(&db, "LFCPNX", name).expect("loads")
        };
        let (lane_defaults, tile_defaults, primitive_defaults) = (
            defaults(LANE_IPTYPE),
            defaults(TILE_DEFAULTS),
            defaults("PCSX4"),
        );
        if primitive_defaults.is_empty() {
            eprintln!("no PCSX4 defaults in this database — skipping");
            return;
        }
        let tiles: Vec<TileBitsDb> = (0..4)
            .map(|n| {
                crate::device::nexus::prjoxide_graph::load_tiletype(
                    &db,
                    "LFCPNX",
                    &format!("PCS_{n}"),
                )
                .expect("loads")
                .expect("PCS tile")
            })
            .collect();
        let data = QuadData {
            lane_registers: &registers,
            lane_defaults: &lane_defaults,
            tile_defaults: &tile_defaults,
            primitive_defaults: &primitive_defaults,
            lane_tiles: [&tiles[0], &tiles[1], &tiles[2], &tiles[3]],
        };
        let mut params = vec![
            ("PIPE_LN2LK", "X4"),
            ("PWDN_N", "DISABLED"),
            ("TX_BOND_MODE", "5'h00"),
            ("RX_BOND_MODE", "5'h00"),
            ("PROTOCOL", "PCIE"),
        ];
        let lanes: Vec<[(String, &str); 4]> = (0..4)
            .map(|k| {
                [
                    (format!("CH{k}_LANE_EN"), "ENABLED"),
                    (format!("CH{k}_MODESEL"), "PCIE"),
                    (format!("CH{k}_IDDQ_PCS"), "DISABLED"),
                    (format!("CH{k}_PHY_MODE"), "PCIEMODE"),
                ]
            })
            .collect();
        for lane in &lanes {
            params.extend(lane.iter().map(|(n, v)| (n.as_str(), *v)));
        }
        let s = settings(&data, &quad(&params), |p| p == "CH0_PMACLKIN").expect("PCIe x4");
        let opt = |v: &str| TileValue::Option(v.to_string());
        assert_eq!(s.tiles[0]["PIPE_LN2LK"], opt("X4"));
        assert_eq!(s.tiles[0]["PHY_MODE"], opt("PCIEMODE"));
        for k in 0..4 {
            assert_eq!(s.tiles[k]["MODESEL"], opt("PCIE"), "lane {k}");
            assert_eq!(s.tiles[k]["LANE_USED"], opt("ENABLED"));
            let clock = if k == 0 { "ENABLED" } else { "DISABLED" };
            assert_eq!(s.tiles[k]["PMACLKIN_USED"], opt(clock));
            // Every register bit of the lane is known and written
            assert!(
                s.lane_registers[k].len() > 1000,
                "{}",
                s.lane_registers[k].len()
            );
        }
        // Lanes 2 and 3 take the PCSX4's own FIFO thresholds
        let word = |bits: &[BusBit], name: &str| -> u64 {
            let groups = registers.word(name).expect("a word");
            groups.iter().enumerate().fold(0, |v, (i, group)| {
                let bit = &group[0];
                let on = bits
                    .iter()
                    .find(|b| (b.0, b.1) == (bit.frame as u32, bit.bit as u32))
                    .is_some_and(|b| b.2 ^ bit.invert);
                v | u64::from(on) << i
            })
        };
        let default = |name: &str| {
            let bits = parse_bits(&lane_defaults[name]).expect("a number");
            bits.iter()
                .enumerate()
                .fold(0u64, |v, (i, &on)| v | u64::from(on) << i)
        };
        assert_eq!(s.lane_registers.len(), 4, "a quad has four lanes");
        for (k, lane) in s.lane_registers.iter().enumerate() {
            let (af, ae) = if k >= 2 {
                (0xC, 0x4)
            } else {
                (default("TX_FIFO_AF"), default("TX_FIFO_AE"))
            };
            assert_eq!(word(lane, "TX_FIFO_AF"), af, "lane {k}");
            assert_eq!(word(lane, "TX_FIFO_AE"), ae, "lane {k}");
        }
    }
}
