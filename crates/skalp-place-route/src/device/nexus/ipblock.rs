//! Hard-block registers on the configuration bus, from an IP type of the
//! device data.
//!
//! A hard block such as a PCIe controller or a SERDES lane keeps its settings
//! in registers on the configuration bus, at the block's base address
//! (`baseaddr.json`). The device data describes them as an IP type
//! (`iptypes/<TYPE>.ron`): each setting is a word (one or more bits, least
//! significant first) or an enum (named options), every bit given as a byte
//! offset (`frame`) and a bit in that byte, plus `always_on` bits whose value
//! holds whatever no setting drives (and, for some blocks, every register
//! bit's default).
//!
//! [`RegisterImage`] collects what a cell's settings make of those registers:
//! for every bit it knows, its value. A setting the cell leaves out keeps the
//! value `always_on` gives it, or stays unknown. The caller writes the image
//! to the bus, the whole of it, or (for blocks whose registers are written
//! one at a time, see [`RegisterImage::changed_registers`]) only the
//! registers that differ from their defaults.

use super::prjoxide_graph::{ConfigBit, TileBitsDb};
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

/// The default value of each setting of an IP type where `always_on` does
/// not give it, from the device data's optional
/// `iptypes/<TYPE>.defaults.json` (setting name to value, in the form
/// [`parse_bits`] reads for words and the option name for enums). Empty
/// when the device data has none.
pub fn load_defaults(
    db_root: &Path,
    family: &str,
    iptype: &str,
) -> Result<BTreeMap<String, String>, String> {
    let path = db_root
        .join(family)
        .join("iptypes")
        .join(format!("{iptype}.defaults.json"));
    if !path.exists() {
        return Ok(BTreeMap::new());
    }
    let text =
        std::fs::read_to_string(&path).map_err(|e| format!("reading {}: {e}", path.display()))?;
    serde_json::from_str(&text).map_err(|e| format!("parsing {}: {e}", path.display()))
}

/// One register bit on the bus: `(byte offset, bit, value)`.
pub type BusBit = (u32, u32, bool);

/// The known bits of a block's registers: per byte offset, the mask of bits
/// with a known value and those values.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct RegisterImage {
    bytes: BTreeMap<u32, (u8, u8)>,
}

impl RegisterImage {
    /// The image of the bits `always_on` gives: what a block holds before any
    /// setting is applied.
    pub fn defaults(db: &TileBitsDb) -> Self {
        let mut image = Self::default();
        for bit in db.always_on() {
            image.set(bit, true);
        }
        image
    }

    /// Set one register bit: `on` means the bit is in its set state, which
    /// for an inverted bit is the value 0.
    fn set(&mut self, bit: &ConfigBit, on: bool) {
        let entry = self.bytes.entry(bit.frame as u32).or_insert((0, 0));
        let mask = 1u8 << bit.bit;
        entry.0 |= mask;
        if on ^ bit.invert {
            entry.1 |= mask;
        } else {
            entry.1 &= !mask;
        }
    }

    /// The value of a byte's known bits, and which bits are known.
    pub fn byte(&self, offset: u32) -> Option<(u8, u8)> {
        self.bytes.get(&offset).copied()
    }

    /// Every known bit as `(byte offset, bit, value)`, in byte order.
    pub fn bits(&self) -> impl Iterator<Item = (u32, u32, bool)> + '_ {
        self.bytes.iter().flat_map(|(&offset, &(known, value))| {
            (0..8u32)
                .filter(move |b| known >> b & 1 == 1)
                .map(move |b| (offset, b, value >> b & 1 == 1))
        })
    }

    /// The `width`-byte registers to write so that the block ends up as this
    /// image when it starts from `defaults`: every register with a known bit
    /// here, except those whose every bit has a known default that this
    /// image keeps. Each is returned with all of its bits (a bit this image
    /// does not know is written as 0), registers in address order.
    pub fn changed_registers(
        &self,
        defaults: &RegisterImage,
        width: u32,
    ) -> Vec<(u32, Vec<BusBit>)> {
        let starts: BTreeSet<u32> = self.bytes.keys().map(|&o| o - o % width).collect();
        let mut out = Vec::new();
        for start in starts {
            let offsets = start..start + width;
            let fully_known = offsets
                .clone()
                .all(|o| defaults.byte(o).map(|(known, _)| known) == Some(0xFF));
            let same = offsets.clone().all(|o| {
                let value = |image: &RegisterImage| image.byte(o).map(|(_, v)| v).unwrap_or(0);
                value(self) == value(defaults)
            });
            if fully_known && same {
                continue;
            }
            let bits = offsets
                .flat_map(|o| {
                    let (_, value) = self.byte(o).unwrap_or((0, 0));
                    (0..8u32).map(move |b| (o, b, value >> b & 1 == 1))
                })
                .collect();
            out.push((start, bits));
        }
        out
    }
}

/// A setting's value as bits, least significant first: a Verilog-style
/// sized literal (`16'h19AA`, `4'b0101`, `8'd12`), a `0x` / `0b` prefixed
/// number, or a decimal number. Underscores are ignored. Any width.
pub fn parse_bits(value: &str) -> Option<Vec<bool>> {
    let value = value.trim().trim_matches('"').replace('_', "");
    let (radix, digits) = if let Some((_, rest)) = value.split_once('\'') {
        let rest = rest.trim_start_matches(['s', 'S']);
        let mut chars = rest.chars();
        let radix = match chars.next()?.to_ascii_lowercase() {
            'h' => 16,
            'b' => 2,
            'o' => 8,
            'd' => 10,
            _ => return None,
        };
        (radix, chars.as_str().to_string())
    } else if let Some(hex) = value
        .strip_prefix("0x")
        .or_else(|| value.strip_prefix("0X"))
    {
        (16, hex.to_string())
    } else if let Some(bin) = value
        .strip_prefix("0b")
        .or_else(|| value.strip_prefix("0B"))
    {
        (2, bin.to_string())
    } else {
        (10, value.clone())
    };
    if digits.is_empty() {
        return None;
    }
    // Little-endian bits, built digit by digit: bits = bits * radix + digit
    let mut bits: Vec<bool> = Vec::new();
    for c in digits.chars() {
        let digit = c.to_digit(radix)?;
        let mut carry = digit;
        for bit in bits.iter_mut() {
            let v = u32::from(*bit) * radix + carry;
            *bit = v & 1 == 1;
            carry = v >> 1;
        }
        while carry != 0 {
            bits.push(carry & 1 == 1);
            carry >>= 1;
        }
    }
    while bits.last() == Some(&false) {
        bits.pop();
    }
    Some(bits)
}

/// Apply a cell's settings to `image`. `value` gives the cell's value for a
/// setting of the IP type, by the IP type's name for it, or `None` when the
/// cell leaves it at its default (the caller falls back to the device
/// data's defaults, [`load_defaults`], where it has one). Returns the names of the IP type's
/// settings, for the caller's check that the cell names no other.
pub fn apply_settings<'a>(
    db: &'a TileBitsDb,
    image: &mut RegisterImage,
    value: impl Fn(&str) -> Option<String>,
) -> Result<BTreeSet<&'a str>, String> {
    let mut known = BTreeSet::new();
    for name in db.word_names() {
        known.insert(name);
        let Some(text) = value(name) else { continue };
        let groups = db.word(name).unwrap_or_default();
        let bits = parse_bits(&text).ok_or_else(|| format!("{name}={text} is not a number"))?;
        if bits.len() > groups.len() {
            return Err(format!(
                "{name}={text} does not fit in {} bits",
                groups.len()
            ));
        }
        for (index, group) in groups.iter().enumerate() {
            let on = bits.get(index).copied().unwrap_or(false);
            for bit in group {
                image.set(bit, on);
            }
        }
    }
    // A bit an enum's chosen option sets is set; a bit only its other
    // options set takes the value they do not set. Where two enums share a
    // bit, the bit is set if either sets it (Radiant's output ORs them).
    let mut set: Vec<&ConfigBit> = Vec::new();
    let mut cleared: Vec<&ConfigBit> = Vec::new();
    for (name, options) in db.enums() {
        known.insert(name);
        let Some(option) = value(name) else { continue };
        let option = option.trim().trim_matches('"');
        let chosen = options.get(option).ok_or_else(|| {
            format!(
                "{name}={option} is not one of {}",
                options.keys().cloned().collect::<Vec<_>>().join(", ")
            )
        })?;
        let mut written: BTreeSet<(usize, usize)> = BTreeSet::new();
        for bit in chosen {
            written.insert((bit.frame, bit.bit));
            set.push(bit);
        }
        for bit in options.values().flatten() {
            if written.insert((bit.frame, bit.bit)) {
                cleared.push(bit);
            }
        }
    }
    let set_somewhere: BTreeSet<(usize, usize)> = set.iter().map(|b| (b.frame, b.bit)).collect();
    for bit in cleared {
        if !set_somewhere.contains(&(bit.frame, bit.bit)) {
            image.set(bit, false);
        }
    }
    for bit in set {
        image.set(bit, true);
    }
    Ok(known)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A word W in bytes 2-3, an enum E in byte 4, and `always_on` giving
    /// register 0 (bytes 0-3) a fully known default: 0x7F in byte 0, 0 in
    /// bytes 1-3.
    fn db() -> TileBitsDb {
        let mut always_on = String::new();
        for byte in 0..4 {
            for bit in 0..8 {
                let invert = byte == 0 && bit == 7 || byte > 0;
                always_on.push_str(&format!("(frame: {byte}, bit: {bit}, invert: {invert}),"));
            }
        }
        ron::from_str(&format!(
            r#"(
                words: {{
                    "W": (bits: [[(frame: 3, bit: 0)], [(frame: 3, bit: 1)], [(frame: 2, bit: 0, invert: true)]]),
                }},
                enums: {{
                    "E": (options: {{
                        "A": [],
                        "B": [(frame: 4, bit: 2)],
                        "C": [(frame: 4, bit: 3)],
                    }}),
                }},
                always_on: [{always_on}],
            )"#
        ))
        .expect("test IP type parses")
    }

    #[test]
    fn numbers_parse_in_every_form_and_width() {
        let n = |s: &str| {
            parse_bits(s).map(|bits| {
                bits.iter()
                    .enumerate()
                    .fold(0u128, |v, (i, &b)| v | (u128::from(b) << i))
            })
        };
        assert_eq!(n("16'h19AA"), Some(0x19AA));
        assert_eq!(n("4'b0101"), Some(5));
        assert_eq!(n("8'd200"), Some(200));
        assert_eq!(n("0x1_F"), Some(31));
        assert_eq!(n("0b110"), Some(6));
        assert_eq!(n("12"), Some(12));
        assert_eq!(n("0"), Some(0));
        assert_eq!(n("\"0x10\""), Some(16));
        assert_eq!(n("x"), None);
        let wide = parse_bits("0x8000000000000000000000000000000000000001").expect("parses");
        assert_eq!(wide.len(), 160);
        assert!(wide[0] && wide[159]);
        assert_eq!(wide.iter().filter(|&&b| b).count(), 2);
        let decimal = parse_bits("340282366920938463463374607431768211456").expect("2^128");
        assert_eq!(decimal.len(), 129);
        assert_eq!(decimal.iter().filter(|&&b| b).count(), 1);
    }

    #[test]
    fn settings_set_words_and_enums_and_keep_defaults() {
        let db = db();
        let mut image = RegisterImage::defaults(&db);
        let known = apply_settings(&db, &mut image, |name| match name {
            "W" => Some("0b101".to_string()),
            "E" => Some("C".to_string()),
            _ => None,
        })
        .expect("settings apply");
        assert_eq!(known.into_iter().collect::<Vec<_>>(), vec!["E", "W"]);
        // always_on: byte 0 = 0x7F
        assert_eq!(image.byte(0), Some((0xFF, 0x7F)));
        // W bit 0 -> byte 3 bit 0; bit 1 off; bit 2 inverted -> byte 2 bit 0 = 0
        assert_eq!(image.byte(3), Some((0xFF, 0b01)));
        assert_eq!(image.byte(2), Some((0xFF, 0)));
        // E = C sets bit 3 and clears B's bit 2
        assert_eq!(image.byte(4), Some((0b1100, 0b1000)));
    }

    #[test]
    fn bad_values_are_refused() {
        let db = db();
        let mut image = RegisterImage::defaults(&db);
        let err = apply_settings(&db, &mut image, |n| (n == "W").then(|| "8".to_string()))
            .expect_err("8 needs 4 bits");
        assert!(err.contains("does not fit"), "{err}");
        let err = apply_settings(&db, &mut image, |n| (n == "E").then(|| "D".to_string()))
            .expect_err("no option D");
        assert!(err.contains("not one of A, B, C"), "{err}");
    }

    #[test]
    fn only_registers_off_their_default_are_written() {
        let db = db();
        let defaults = RegisterImage::defaults(&db);
        // Nothing set: register 0 is at its fully known default
        assert!(defaults.changed_registers(&defaults, 4).is_empty());
        let mut image = defaults.clone();
        apply_settings(&db, &mut image, |n| (n == "E").then(|| "B".to_string())).expect("applies");
        // Register 4 has no known default, so it is written, all 32 bits
        let regs = image.changed_registers(&defaults, 4);
        assert_eq!(regs.len(), 1);
        assert_eq!(regs[0].0, 4);
        assert_eq!(regs[0].1.len(), 32);
        assert!(regs[0].1.contains(&(4, 2, true)));
        assert!(regs[0].1.contains(&(4, 3, false)));
        // Changing a bit of the fully known register writes it too
        let mut changed = image.clone();
        changed.set(
            &ConfigBit {
                frame: 1,
                bit: 0,
                invert: false,
            },
            true,
        );
        let regs = changed.changed_registers(&defaults, 4);
        assert_eq!(regs.iter().map(|r| r.0).collect::<Vec<_>>(), vec![0, 4]);
        assert!(regs[0].1.contains(&(0, 7, false)));
        assert!(regs[0].1.contains(&(1, 0, true)));
    }
}
