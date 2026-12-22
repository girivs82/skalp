//! M1b: build SKALP's routing graph from the prjoxide tiletype bit database.
//!
//! prjoxide stores wires per tile-type in *normalized* form — names are relative
//! to the tile that owns them. To assemble a single global routing graph we must
//! invert that normalization: a normalized wire seen from tile `(tx, ty)` resolves
//! to a canonical **node** that other tiles may also reference under a different
//! relative name. Unifying tile-wires that resolve to the same node *is* the
//! routing graph's connectivity.
//!
//! This module implements the inverse of `prjoxide/src/wires.rs::normalize_wire`.
//! See that file for the forward direction and the prefix grammar.

/// A canonical routing node — the identity under which tile-wires are unified.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum NodeKey {
    /// A fabric wire whose nominal home is tile `(x, y)`, named `name` there.
    Local { x: u32, y: u32, name: String },
    /// A device-global wire (`G:` prefix, or VCC) — one node regardless of where seen.
    Global(String),
    /// A clock-network / special wire (BRANCH/SPINE/HROW/DQSG/BANK/TAP).
    ///
    /// M1b unifies these by their full normalized string so the clock spine is one
    /// node device-wide. This is coarse (it ignores the per-region structure of the
    /// real clock tree) but correct for fabric routing; M1c refines the clock model.
    Special(String),
}

/// Resolve a normalized wire name, as seen from tile `(tx, ty)`, to its canonical node.
///
/// Inverse of `normalize_wire`: a rel-prefix `N{d}`/`S{d}`/`E{d}`/`W{d}` shifts the
/// node's home tile (N = up/−y, S = down/+y, E = right/+x, W = left/−x); a bare name
/// (no `:`) is local to `(tx, ty)`; recognized special prefixes map to `Global`/`Special`.
///
/// NOTE (edges): near the device border, `normalize_wire` applies `handle_edge_name`
/// renaming to keep nominal coordinates in bounds. This inverse does not yet undo that,
/// so a handful of border wires may resolve to a slightly-off home tile. Interior fabric
/// (where compute logic is placed) is exact. Tracked for M1c. Returns `None` only for a
/// rel-offset that would underflow the grid (border artifact), letting callers drop it.
pub fn resolve_wire(tx: u32, ty: u32, normalized: &str) -> Option<NodeKey> {
    // Device-global and clock-network prefixes (checked before rel-prefix parsing).
    if let Some(rest) = normalized.strip_prefix("G:") {
        return Some(NodeKey::Global(rest.to_string()));
    }
    if normalized == "G:VCC" || normalized == "VCC" {
        return Some(NodeKey::Global("VCC".to_string()));
    }
    for sp in [
        "BRANCH_L:",
        "BRANCH_R:",
        "BRANCH:",
        "SPINE:",
        "HROW:",
        "DQSG:",
        "BANK:",
    ] {
        if normalized.starts_with(sp) {
            return Some(NodeKey::Special(normalized.to_string()));
        }
    }

    // Split optional rel-prefix from the base name on the first ':'.
    let Some(colon) = normalized.find(':') else {
        // No prefix → local to this tile.
        return Some(NodeKey::Local {
            x: tx,
            y: ty,
            name: normalized.to_string(),
        });
    };
    let (prefix, base) = normalized.split_at(colon);
    let base = &base[1..]; // skip ':'

    // Parse the rel-prefix grammar: ([NS]\d+)?([EW]\d+)? .
    let (mut dx, mut dy): (i64, i64) = (0, 0);
    let bytes = prefix.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        let dir = bytes[i] as char;
        i += 1;
        let start = i;
        while i < bytes.len() && bytes[i].is_ascii_digit() {
            i += 1;
        }
        if start == i {
            // Unrecognized prefix shape — treat the whole thing as a special node.
            return Some(NodeKey::Special(normalized.to_string()));
        }
        let n: i64 = prefix[start..i].parse().ok()?;
        match dir {
            'N' => dy = -n,
            'S' => dy = n,
            'E' => dx = n,
            'W' => dx = -n,
            _ => return Some(NodeKey::Special(normalized.to_string())),
        }
    }

    let hx = tx as i64 + dx;
    let hy = ty as i64 + dy;
    if hx < 0 || hy < 0 {
        return None; // border artifact (see edge note above)
    }
    Some(NodeKey::Local {
        x: hx as u32,
        y: hy as u32,
        name: base.to_string(),
    })
}

// ---------------------------------------------------------------------------
// RON tiletype bit-database parsing + per-tile edge resolution
// ---------------------------------------------------------------------------

use super::PrjoxideTile;
use serde::Deserialize;
use std::collections::BTreeMap;
use std::path::Path;

/// One configuration bit, tile-relative (as stored in the `.ron`).
#[derive(Debug, Clone, Deserialize)]
pub struct ConfigBit {
    pub frame: usize,
    pub bit: usize,
    #[serde(default)]
    pub invert: bool,
}

#[derive(Debug, Clone, Deserialize)]
struct PipData {
    from_wire: String,
    #[serde(default)]
    bits: Vec<ConfigBit>,
}

#[derive(Debug, Clone, Deserialize)]
struct ConnData {
    from_wire: String,
}

/// The per-tile-type bit database (`tiletypes/<TYPE>.ron`).
///
/// `pips` and `conns` describe routing; `words` and `enums` hold the settings
/// of the tile's cells (LUT truth tables, flip-flop modes, IO standards).
#[derive(Debug, Clone, Default, Deserialize)]
pub struct TileBitsDb {
    #[serde(default)]
    pips: BTreeMap<String, Vec<PipData>>,
    #[serde(default)]
    conns: BTreeMap<String, Vec<ConnData>>,
    #[serde(default)]
    words: BTreeMap<String, WordData>,
    #[serde(default)]
    enums: BTreeMap<String, EnumData>,
    #[serde(default)]
    always_on: Vec<ConfigBit>,
}

/// A multi-bit setting; `bits[i]` holds the cells behind bit `i`.
#[derive(Debug, Clone, Deserialize)]
struct WordData {
    bits: Vec<Vec<ConfigBit>>,
}

/// A named-option setting.
#[derive(Debug, Clone, Deserialize)]
struct EnumData {
    options: BTreeMap<String, Vec<ConfigBit>>,
}

impl TileBitsDb {
    /// Bits that are set in every tile of this type.
    pub fn always_on(&self) -> &[ConfigBit] {
        &self.always_on
    }

    /// Bits of a word setting, per word bit, least significant first.
    pub fn word(&self, name: &str) -> Option<&[Vec<ConfigBit>]> {
        self.words.get(name).map(|w| w.bits.as_slice())
    }

    /// Bits that select `option` of an enum setting.
    pub fn enum_option(&self, name: &str, option: &str) -> Option<&[ConfigBit]> {
        self.enums.get(name)?.options.get(option).map(Vec::as_slice)
    }

    /// Names of every word setting.
    pub fn word_names(&self) -> impl Iterator<Item = &str> {
        self.words.keys().map(String::as_str)
    }

    /// Every enum setting, with the bits of each of its options.
    pub fn enums(&self) -> impl Iterator<Item = (&str, &BTreeMap<String, Vec<ConfigBit>>)> {
        self.enums
            .iter()
            .map(|(name, e)| (name.as_str(), &e.options))
    }

    /// The tile's fixed connections, as (destination wire, source wire).
    pub fn conns(&self) -> impl Iterator<Item = (&str, &str)> {
        self.conns.iter().flat_map(|(dst, srcs)| {
            srcs.iter()
                .map(move |c| (dst.as_str(), c.from_wire.as_str()))
        })
    }

    /// Bits that enable the pip from `src` to `dst`.
    pub fn pip(&self, dst: &str, src: &str) -> Option<&[ConfigBit]> {
        self.pips
            .get(dst)?
            .iter()
            .find(|arc| arc.from_wire == src)
            .map(|arc| arc.bits.as_slice())
    }
}

/// A configuration bit in *global* (whole-bitstream) coordinates.
///
/// Computed as `tile.start_frame + cb.frame`, `tile.start_bit + cb.bit`. This is
/// what M2 sets in the packed frames when the owning PIP is used.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GlobalBit {
    pub frame: u32,
    pub bit: u32,
    pub invert: bool,
}

/// A resolved routing edge: a connection from `src` node to `dst` node.
///
/// `configurable` PIPs carry the `bits` that enable them; fixed `conns` are
/// always-on (empty `bits`). Endpoints are canonical [`NodeKey`]s, already
/// unified across tiles.
#[derive(Debug, Clone)]
pub struct ResolvedEdge {
    pub src: NodeKey,
    pub dst: NodeKey,
    pub configurable: bool,
    pub bits: Vec<GlobalBit>,
}

/// Load and parse one tiletype's `.ron` bit database.
///
/// `db_root` is the prjoxide database root; `family` is e.g. `"LFCPNX"`. Returns
/// `Ok(None)` if no `.ron` exists for `tiletype` (some grid tiletypes have no
/// routing database of their own).
pub fn load_tiletype(
    db_root: &Path,
    family: &str,
    tiletype: &str,
) -> Result<Option<TileBitsDb>, String> {
    let own = parse_tiletype(db_root, family, tiletype)?;
    if family != "LFCPNX" {
        return Ok(own);
    }
    let mut lifcl = parse_tiletype(db_root, "LIFCL", tiletype)?;
    // CrossLink-NX has no upper right PLL; the lower right one sits on the
    // same (right) edge, so its tile, flipped top to bottom, stands in
    if lifcl.is_none() && tiletype == "GPLL_URC" {
        lifcl = parse_tiletype(db_root, "LIFCL", "GPLL_LRC")?.map(mirror_lower_right_pll);
    }
    Ok(fill_lfcpnx_gaps(own, lifcl, tiletype))
}

/// Load the bit database of a hard block's configuration registers
/// (`iptypes/<TYPE>.ron`, such as `EBR_INIT`), whose bit `frame`s are byte
/// offsets from the block's bus address.
pub fn load_iptype(
    db_root: &Path,
    family: &str,
    iptype: &str,
) -> Result<Option<TileBitsDb>, String> {
    let path = db_root
        .join(family)
        .join("iptypes")
        .join(format!("{iptype}.ron"));
    if !path.exists() {
        return Ok(None);
    }
    let text =
        std::fs::read_to_string(&path).map_err(|e| format!("reading {}: {}", path.display(), e))?;
    ron::from_str(&text)
        .map(Some)
        .map_err(|e| format!("parsing {}: {}", path.display(), e))
}

/// Complete a CertusPro-NX tile description from CrossLink-NX.
///
/// prjoxide fuzzed only LFCPNX general routing, so it lacks the CIB input muxes,
/// IO settings, and the tiles of hard blocks. The two families share the Nexus
/// fabric: all 2,230 routing arcs of `CIB_LR` the two databases have in common
/// carry identical bits, and an LFCPNX-100 configured from this merged data
/// has run on real silicon.
fn fill_lfcpnx_gaps(
    own: Option<TileBitsDb>,
    lifcl: Option<TileBitsDb>,
    tiletype: &str,
) -> Option<TileBitsDb> {
    if tiletype.starts_with("GPLL_") {
        return pll_tile(own, lifcl);
    }
    let Some(mut own) = own else { return lifcl };
    let Some(lifcl) = lifcl else { return Some(own) };

    // A hard block tile fuzzed for its settings only (block RAM: the
    // CertusPro-NX settings differ in places, so they are fuzzed on that
    // device) has no routing of its own. Its wiring to the fabric is
    // CrossLink-NX's: the tile is the same block in the same fabric. A CIB
    // tile takes the CrossLink-NX arcs it lacks.
    let is_cib = matches!(tiletype, "CIB" | "CIB_LR" | "CIB_LR_A" | "CIB_T");
    if own.pips.is_empty() && own.conns.is_empty() {
        own.pips = lifcl.pips;
        own.conns = lifcl.conns;
    } else if is_cib {
        for (dst, arcs) in lifcl.pips {
            let existing = own.pips.entry(dst).or_default();
            for arc in arcs {
                if !existing.iter().any(|a| a.from_wire == arc.from_wire) {
                    existing.push(arc);
                }
            }
        }
    }

    // CertusPro-NX's IO tiles have routing but no settings; the banks match
    // CrossLink-NX's, whose settings were confirmed on silicon.
    let is_shared_io = tiletype.starts_with("SYSIO_B");
    if is_shared_io && own.enums.is_empty() && own.words.is_empty() {
        own.enums = lifcl.enums;
        own.words = lifcl.words;
    }
    Some(own)
}

/// A CertusPro-NX PLL tile: its own settings (fuzzed separately, and they
/// differ: it has no mode bit), with CrossLink-NX's routing. Only the routing
/// that stays within a tile of the PLL carries over: the connections from
/// pads further away follow CrossLink-NX's floorplan, not this device's.
fn pll_tile(own: Option<TileBitsDb>, lifcl: Option<TileBitsDb>) -> Option<TileBitsDb> {
    let Some(lifcl) = lifcl else { return own };
    let mut own = own.unwrap_or_default();
    // The PLL's own pins reach the fabric a few tiles away (its reset comes
    // from the LSR of a slice two rows from the corner); the reference
    // clock inputs from pads come from tens of tiles away
    let is_near = |wire: &str| match wire.split_once(':') {
        None => true,
        Some(("G", _)) => true,
        Some((step, _)) => step
            .split(|c: char| c.is_ascii_alphabetic())
            .filter(|n| !n.is_empty())
            .all(|n| n.parse::<u32>().is_ok_and(|n| n <= PLL_FABRIC_REACH)),
    };
    if own.pips.is_empty() {
        own.pips = lifcl.pips;
    }
    if own.conns.is_empty() {
        own.conns = lifcl
            .conns
            .into_iter()
            .filter(|(dst, _)| is_near(dst))
            .map(|(dst, conns)| {
                let near = conns
                    .into_iter()
                    .filter(|c| is_near(&c.from_wire))
                    .collect();
                (dst, near)
            })
            .filter(|(_, conns): &(String, Vec<ConnData>)| !conns.is_empty())
            .collect();
    }
    Some(own)
}

/// How many tiles from its corner tile a PLL's pins reach into the fabric
/// (CrossLink-NX's reach at most three)
const PLL_FABRIC_REACH: u32 = 4;

/// The lower right PLL tile turned into the upper right one: the fabric it
/// connects to flips from above it to below it, and its outputs feed the
/// top and right clock muxes instead of the bottom and right ones. The
/// edge clock banks are on the bottom edge only, so those connections go.
fn mirror_lower_right_pll(mut db: TileBitsDb) -> TileBitsDb {
    fn mirror_wire(wire: &str) -> Option<String> {
        match wire.split_once(':') {
            None => Some(wire.to_string()),
            Some(("G", name)) => {
                if name.contains("ECLK") {
                    return None;
                }
                let name = name
                    .replacen("JLRCLKO", "JURCLKO", 1)
                    .replace("BMID", "TMID");
                Some(format!("G:{name}"))
            }
            Some((step, name)) => {
                let step: String = step
                    .chars()
                    .map(|c| match c {
                        'N' => 'S',
                        'S' => 'N',
                        c => c,
                    })
                    .collect();
                Some(format!("{step}:{name}"))
            }
        }
    }
    db.conns = db
        .conns
        .into_iter()
        .filter_map(|(dst, conns)| {
            let dst = mirror_wire(&dst)?;
            let conns: Vec<ConnData> = conns
                .into_iter()
                .filter_map(|mut c| {
                    c.from_wire = mirror_wire(&c.from_wire)?;
                    Some(c)
                })
                .collect();
            (!conns.is_empty()).then_some((dst, conns))
        })
        .collect();
    db.pips = db
        .pips
        .into_iter()
        .filter_map(|(dst, arcs)| {
            let dst = mirror_wire(&dst)?;
            let arcs: Vec<_> = arcs
                .into_iter()
                .filter_map(|mut a| {
                    a.from_wire = mirror_wire(&a.from_wire)?;
                    Some(a)
                })
                .collect();
            (!arcs.is_empty()).then_some((dst, arcs))
        })
        .collect();
    db
}

fn parse_tiletype(
    db_root: &Path,
    family: &str,
    tiletype: &str,
) -> Result<Option<TileBitsDb>, String> {
    let path = db_root
        .join(family)
        .join("tiletypes")
        .join(format!("{tiletype}.ron"));
    if !path.exists() {
        return Ok(None);
    }
    let text =
        std::fs::read_to_string(&path).map_err(|e| format!("reading {}: {}", path.display(), e))?;
    let db: TileBitsDb =
        ron::from_str(&text).map_err(|e| format!("parsing {}: {}", path.display(), e))?;
    Ok(Some(db))
}

/// Flip-flop data muxes accept their nominal source only: the alternative arcs
/// exist in the database but would select the wrong input.
fn is_usable_pip(dst: &str, src: &str) -> bool {
    let matches_index = |prefix: &str, suffix: &str, s: &str| {
        s.strip_prefix(prefix)
            .and_then(|rest| rest.strip_suffix(suffix))
            .is_some_and(|i| i.chars().all(|c| c.is_ascii_digit()))
    };
    if matches_index("JDI", "_DIMUX", dst) {
        return matches_index("JM", "_DIMUX", src);
    }
    if matches_index("JDL", "_DRMUX", dst) {
        return matches_index("JD", "_DRMUX", src);
    }
    // A tile's clock lines take clocks from the clock network's branches
    // only. The database also lists arcs from nearby general wires, but a
    // clock routed that way never arrives on silicon (a pad clock routed
    // to slice clocks on general wires left its counter stopped, and one
    // routed to a PLL's reference input left the PLL unlocked); one that
    // enters the clock network through a centre clock buffer works.
    if dst == "JCLK0" || dst == "JCLK1" {
        return src.starts_with("BRANCH:");
    }
    true
}

/// The device's clock network layout (`globals.json`).
///
/// A clock wire is named the same from every tile it passes through, and only
/// this layout says which physical branch, spine, or row a given tile sees.
#[derive(Debug, Clone, Default, Deserialize)]
pub struct ClockRegions {
    #[serde(default)]
    branches: Vec<ClockBranch>,
    #[serde(default)]
    spines: Vec<ClockSpine>,
    #[serde(default)]
    hrows: Vec<ClockHrow>,
    /// The DQS group of each IO tile, as the tile of the group's strobe pad
    /// ([`super::sites::dqs_groups`]): a group's strobe clocks (`DQSG:`
    /// wires) are one node per group, at that tile
    #[serde(skip)]
    dqs_groups: crate::collections::HashMap<(u32, u32), (u32, u32)>,
}

#[derive(Debug, Clone, Deserialize)]
struct ClockBranch {
    branch_col: u32,
    from_col: u32,
    to_col: u32,
}

#[derive(Debug, Clone, Deserialize)]
struct ClockSpine {
    from_row: u32,
    spine_row: u32,
    to_row: u32,
}

#[derive(Debug, Clone, Deserialize)]
struct ClockHrow {
    hrow_col: u32,
    spine_cols: Vec<u32>,
}

impl ClockRegions {
    /// Load the layout of one device from the prjoxide database.
    pub fn load(db_root: &Path, family: &str, device: &str) -> Result<Self, String> {
        let path = db_root.join(family).join(device).join("globals.json");
        let text = std::fs::read_to_string(&path)
            .map_err(|e| format!("reading {}: {}", path.display(), e))?;
        serde_json::from_str(&text).map_err(|e| format!("parsing {}: {}", path.display(), e))
    }

    /// Add the DQS group of each IO tile (see [`super::sites::dqs_groups`]).
    pub fn with_dqs_groups(
        mut self,
        groups: crate::collections::HashMap<(u32, u32), (u32, u32)>,
    ) -> Self {
        self.dqs_groups = groups;
        self
    }

    fn branch_col(&self, col: i64) -> Option<u32> {
        self.branches
            .iter()
            .find(|b| col >= b.from_col as i64 && col <= b.to_col as i64)
            .map(|b| b.branch_col)
    }

    /// Rows served by the clock spine that covers `row`.
    pub fn spine_rows(&self, row: u32) -> Option<(u32, u32)> {
        self.spines
            .iter()
            .find(|s| row >= s.from_row && row <= s.to_row)
            .map(|s| (s.from_row, s.to_row))
    }

    /// Rows served by any clock spine.
    pub fn all_spine_rows(&self) -> Option<(u32, u32)> {
        let from = self.spines.iter().map(|s| s.from_row).min()?;
        let to = self.spines.iter().map(|s| s.to_row).max()?;
        Some((from, to))
    }

    /// The first clock spine's rows.
    pub fn first_spine_rows(&self) -> Option<(u32, u32)> {
        self.spines.first().map(|s| (s.from_row, s.to_row))
    }

    fn spine_row(&self, row: u32) -> Option<u32> {
        self.spines
            .iter()
            .find(|s| row >= s.from_row && row <= s.to_row)
            .map(|s| s.spine_row)
    }

    fn near(a: u32, b: u32) -> bool {
        a.abs_diff(b) < 3
    }

    /// Canonical node for a clock-network wire seen from tile `(x, y)`.
    fn resolve(&self, x: u32, y: u32, wire: &str) -> Option<NodeKey> {
        let (prefix, base) = wire.split_once(':')?;
        let local = |x: u32, y: u32, kind: &str| NodeKey::Local {
            x,
            y,
            name: format!("{kind}:{base}"),
        };
        match prefix {
            "DQSG" => {
                let &(gx, gy) = self.dqs_groups.get(&(x, y))?;
                Some(local(gx, gy, "DQSG"))
            }
            "BRANCH" => Some(local(self.branch_col(x as i64)?, y, "BRANCH")),
            "BRANCH_L" => Some(local(self.branch_col(x as i64 - 2)?, y, "BRANCH")),
            "BRANCH_R" => Some(local(self.branch_col(x as i64 + 2)?, y, "BRANCH")),
            "SPINE" => {
                let col = self
                    .hrows
                    .iter()
                    .flat_map(|h| h.spine_cols.iter())
                    .find(|&&c| Self::near(x, c))?;
                Some(local(*col, self.spine_row(y)?, "SPINE"))
            }
            "HROW" => {
                let hrow = self.hrows.iter().find(|h| {
                    h.spine_cols.iter().any(|&c| Self::near(x, c)) || Self::near(x, h.hrow_col)
                })?;
                Some(local(hrow.hrow_col, self.spine_row(y)?, "HROW"))
            }
            _ => None,
        }
    }
}

/// [`resolve_wire`], placing clock-network wires with the device's layout.
pub(crate) fn resolve_with_clocks(
    clocks: Option<&ClockRegions>,
    x: u32,
    y: u32,
    wire: &str,
) -> Option<NodeKey> {
    let is_clock_wire = [
        "BRANCH_L:",
        "BRANCH_R:",
        "BRANCH:",
        "SPINE:",
        "HROW:",
        "DQSG:",
    ]
    .iter()
    .any(|p| wire.starts_with(p));
    match clocks {
        Some(regions) if is_clock_wire => regions.resolve(x, y, wire),
        _ => resolve_wire(x, y, wire),
    }
}

/// Resolve every pip and fixed connection in `tile` (of type `db`) into global
/// routing edges, dropping any whose endpoint falls outside the grid (border
/// artifact — see [`resolve_wire`]).
pub fn tile_edges(tile: &PrjoxideTile, db: &TileBitsDb) -> Vec<ResolvedEdge> {
    tile_edges_with_clocks(tile, db, None)
}

fn tile_edges_with_clocks(
    tile: &PrjoxideTile,
    db: &TileBitsDb,
    clocks: Option<&ClockRegions>,
) -> Vec<ResolvedEdge> {
    let (tx, ty) = (tile.x, tile.y);
    let mut edges = Vec::new();

    let to_global = |cb: &ConfigBit| GlobalBit {
        frame: tile.start_frame + cb.frame as u32,
        bit: tile.start_bit + cb.bit as u32,
        invert: cb.invert,
    };

    for (dst_name, arcs) in &db.pips {
        let Some(dst) = resolve_with_clocks(clocks, tx, ty, dst_name) else {
            continue;
        };
        for arc in arcs {
            if !is_usable_pip(dst_name, &arc.from_wire) {
                continue;
            }
            let Some(src) = resolve_with_clocks(clocks, tx, ty, &arc.from_wire) else {
                continue;
            };
            edges.push(ResolvedEdge {
                src,
                dst: dst.clone(),
                configurable: true,
                bits: arc.bits.iter().map(to_global).collect(),
            });
        }
    }
    for (dst_name, conns) in &db.conns {
        let Some(dst) = resolve_with_clocks(clocks, tx, ty, dst_name) else {
            continue;
        };
        for conn in conns {
            let Some(src) = resolve_with_clocks(clocks, tx, ty, &conn.from_wire) else {
                continue;
            };
            edges.push(ResolvedEdge {
                src,
                dst: dst.clone(),
                configurable: false,
                bits: Vec::new(),
            });
        }
    }
    for (src_name, dst_name) in register_lut_inputs(db) {
        if let (Some(src), Some(dst)) = (
            resolve_with_clocks(clocks, tx, ty, &src_name),
            resolve_with_clocks(clocks, tx, ty, &dst_name),
        ) {
            edges.push(ResolvedEdge {
                src,
                dst,
                configurable: true,
                bits: Vec::new(),
            });
        }
    }
    edges
}

/// The in-slice path from a slice's LUT output into its register, as arcs
/// `JDI{r}_SLICE{s}` -> `JM{r}_SLICE{s}` of a logic tile (`db`).
///
/// A register's data input is modelled as its bypass pin `JM{r}_SLICE{s}`,
/// fed from general routing through the data-in mux. With its `SEL` set to
/// `DL` the register instead takes `JDI{r}_SLICE{s}`, which the slice drives
/// from its LUT (`JF{r}`; register 0 also from the wide-function output
/// `JOFX0`) without
/// leaving the slice. The database has no arc for that choice, since it is a
/// register setting rather than a routing mux; this arc stands for it, so the
/// router can reach the register's data pin straight from the LUT beside it.
/// A route that takes it has the register's `SEL` set to `DL` when the
/// bitstream is written (and costs no routing bits of its own).
fn register_lut_inputs(db: &TileBitsDb) -> Vec<(String, String)> {
    db.pips
        .keys()
        .chain(db.conns.keys())
        .filter_map(|dst| {
            let rest = dst.strip_prefix("JDI")?;
            let (reg, slice) = rest.split_once("_SLICE")?;
            let register_pin = format!("JM{reg}_SLICE{slice}");
            db.conns
                .contains_key(&register_pin)
                .then(|| (dst.clone(), register_pin))
        })
        .collect()
}

// ---------------------------------------------------------------------------
// M1b-part3: full-device graph assembly (interned, compact)
// ---------------------------------------------------------------------------

use super::super::{Pip, PipId, Wire, WireId, WireType};

/// The assembled routing graph: flat, integer-indexed arrays plus the lookup maps
/// the `Device` trait serves, and the `PipId → GlobalBit` reverse map M2 consumes.
///
/// Memory note: the LFCPNX-100 fabric is ~24M+ edges. Wires are interned (one per
/// canonical [`NodeKey`]); pips are a flat `Vec` indexed by `PipId`. Build a bounded
/// region for tests/bring-up via the `bbox` arg to keep this cheap.
#[derive(Default)]
pub struct RoutingGraph {
    pub wires: Vec<Wire>,
    pub pips: Vec<Pip>,
    pub wire_names: crate::collections::HashMap<String, WireId>,
    /// Pips driving each wire (indexed by destination) — `Device::wire_pips`.
    pub wire_to_pips: crate::collections::HashMap<WireId, Vec<PipId>>,
    /// Pips sourced by each wire — `Device::wire_src_pips`.
    pub wire_src_pips: crate::collections::HashMap<WireId, Vec<PipId>>,
    /// Wires whose home is each grid cell — `Device::tile_wires`.
    pub tile_wires: crate::collections::HashMap<(u32, u32), Vec<WireId>>,
    /// Per-pip config bits in global bitstream coordinates (parallel to `pips`).
    pub pip_bits: Vec<Vec<GlobalBit>>,
    intern: crate::collections::HashMap<NodeKey, WireId>,
}

/// Classify a canonical fabric wire name into SKALP's `WireType` (informational;
/// routing cost is carried by pip delay). Nexus span naming: `H01/V01` (neighbour),
/// `H02/V02` (span-2 ≈ Span4), `H06/V06` (span-6 ≈ Span12); `J…COUT/CIN` carry;
/// `J…` CIB/site signals → BelPin; else Local.
fn classify_wire(node: &NodeKey) -> WireType {
    let name = match node {
        NodeKey::Global(_) => return WireType::Global(0),
        NodeKey::Special(_) => return WireType::Global(0),
        NodeKey::Local { name, .. } => name.as_str(),
    };
    if name.starts_with("BRANCH:") || name.starts_with("SPINE:") || name.starts_with("HROW:") {
        return WireType::Global(0);
    }
    if name.contains("FCOUT") || name.contains("FCIN") {
        return WireType::CarryChain;
    }
    let b = name.as_bytes();
    match &name[..name.len().min(3)] {
        "H01" => WireType::Neighbour,
        "V01" => WireType::Neighbour,
        "H02" => WireType::Span4H(0),
        "V02" => WireType::Span4V(0),
        "H06" => WireType::Span12H(0),
        "V06" => WireType::Span12V(0),
        _ if b.first() == Some(&b'J') => WireType::BelPin,
        _ => WireType::Local(0),
    }
}

/// Synthesize the canonical (Lattice-style) global name for a node.
pub fn node_name(node: &NodeKey) -> String {
    match node {
        NodeKey::Local { x, y, name } => format!("R{y}C{x}_{name}"),
        NodeKey::Global(n) => format!("G:{n}"),
        NodeKey::Special(s) => s.clone(),
    }
}

impl RoutingGraph {
    /// Intern a node to a `WireId`, creating the `Wire` (and tile/name index) once.
    fn intern(&mut self, node: NodeKey) -> WireId {
        if let Some(&id) = self.intern.get(&node) {
            return id;
        }
        let id = WireId(self.wires.len() as u32);
        let name = node_name(&node);
        let wire_type = classify_wire(&node);
        let (tx, ty) = match &node {
            NodeKey::Local { x, y, .. } => (*x, *y),
            _ => (0, 0),
        };
        // Intrinsic wire delay (ps) by span length.
        let t = &super::data::TIMING_GRADE10;
        let delay = match wire_type {
            WireType::Span12H(_) | WireType::Span12V(_) => (t.span6_delay * 1000.0) as u32,
            WireType::Span4H(_) | WireType::Span4V(_) => (t.span2_delay * 1000.0) as u32,
            _ => (t.span0_delay * 1000.0) as u32,
        };
        self.wires.push(Wire {
            id,
            name: name.clone(),
            wire_type,
            tile_x: tx,
            tile_y: ty,
            delay,
        });
        self.wire_names.insert(name, id);
        if matches!(node, NodeKey::Local { .. }) {
            self.tile_wires.entry((tx, ty)).or_default().push(id);
        }
        self.intern.insert(node, id);
        id
    }
}

/// The tile type whose wiring a tile has.
///
/// IO tiles down a device edge alternate between `_ODD` and `_EVEN` slots,
/// which differ only in the B pad's wiring: an odd slot drives the pad's
/// output from `JCIBMUXOUTB4` and its tristate from `JCIBMUXOUTC0`, an even
/// slot the other way round. A corner tile (`_C`) takes a slot in that
/// sequence, but prjoxide has one `_C` type for both slots, with odd-slot
/// wiring. A corner tile in an even slot gets the even type's wiring here, or
/// its B pad's output would drive the tristate and the pad would never toggle.
///
/// The slot is the one the IO tile beside the corner's `_REM` tile does not
/// take: slots alternate, and that tile is the corner's neighbour.
fn routing_tiletype(tile: &PrjoxideTile, tiles: &[PrjoxideTile]) -> String {
    let Some(base) = tile
        .tiletype
        .strip_suffix("_C")
        .filter(|base| base.starts_with("SYSIO_B"))
    else {
        return tile.tiletype.clone();
    };
    let rem = format!("{base}_REM");
    let Some(rem_tile) = tiles
        .iter()
        .find(|t| t.tiletype == rem && t.x.abs_diff(tile.x) + t.y.abs_diff(tile.y) == 1)
    else {
        return tile.tiletype.clone();
    };
    let (odd, even) = (format!("{base}_ODD"), format!("{base}_EVEN"));
    let neighbour = tiles
        .iter()
        .filter(|t| (t.x, t.y) == (rem_tile.x, rem_tile.y))
        .find_map(|t| match &t.tiletype {
            name if *name == odd => Some(even.clone()),
            name if *name == even => Some(odd.clone()),
            _ => None,
        });
    neighbour.unwrap_or_else(|| tile.tiletype.clone())
}

/// Assemble the routing graph from `tiles`. If `bbox = Some((x0,y0,x1,y1))`, only
/// tiles within that inclusive grid window contribute (cheap subset for tests/bring-up);
/// `None` builds the full device. Tiletype `.ron`s are parsed once and cached.
pub fn build_routing_graph(
    db_root: &Path,
    family: &str,
    tiles: &[PrjoxideTile],
    bbox: Option<(u32, u32, u32, u32)>,
) -> Result<RoutingGraph, String> {
    build_routing_graph_with_clocks(db_root, family, tiles, bbox, None)
}

/// Tiles whose edges [`build_routing_graph_with_clocks`] works out at a time
const EDGE_BATCH_TILES: usize = 256;

/// One tile's edges with each of their wires named once
#[derive(Default)]
struct TileEdges {
    /// The wires, in the order the edges first name them (each edge's
    /// source before its destination): the order they are numbered in
    nodes: Vec<NodeKey>,
    edges: Vec<IndexedEdge>,
}

/// A [`ResolvedEdge`] between two of its tile's [`TileEdges::nodes`]
struct IndexedEdge {
    src: u32,
    dst: u32,
    configurable: bool,
    bits: Vec<GlobalBit>,
}

impl TileEdges {
    fn of(resolved: Vec<ResolvedEdge>) -> Self {
        let mut index: crate::collections::HashMap<NodeKey, u32> =
            crate::collections::HashMap::default();
        let mut edges = Vec::with_capacity(resolved.len());
        for edge in resolved {
            let mut number = |node: NodeKey| {
                let next = index.len() as u32;
                *index.entry(node).or_insert(next)
            };
            let src = number(edge.src);
            let dst = number(edge.dst);
            edges.push(IndexedEdge {
                src,
                dst,
                configurable: edge.configurable,
                bits: edge.bits,
            });
        }
        let mut nodes: Vec<(u32, NodeKey)> = index.into_iter().map(|(n, i)| (i, n)).collect();
        nodes.sort_unstable_by_key(|&(i, _)| i);
        Self {
            nodes: nodes.into_iter().map(|(_, n)| n).collect(),
            edges,
        }
    }
}

/// [`build_routing_graph`] with the clock network connected across regions.
pub fn build_routing_graph_with_clocks(
    db_root: &Path,
    family: &str,
    tiles: &[PrjoxideTile],
    bbox: Option<(u32, u32, u32, u32)>,
    clocks: Option<&ClockRegions>,
) -> Result<RoutingGraph, String> {
    let mut g = RoutingGraph::default();
    let mut cache: crate::collections::HashMap<String, Option<TileBitsDb>> =
        crate::collections::HashMap::default();
    let t = &super::data::TIMING_GRADE10;
    let pip_delay = (t.pip_local_to_local * 1000.0) as u32;

    // Each tile with its routing data, read once per tile type
    let mut placed: Vec<(&PrjoxideTile, String)> = Vec::new();
    for tile in tiles {
        if let Some((x0, y0, x1, y1)) = bbox {
            if tile.x < x0 || tile.x > x1 || tile.y < y0 || tile.y > y1 {
                continue;
            }
        }
        let routing_type = routing_tiletype(tile, tiles);
        let db = cache
            .entry(routing_type.clone())
            .or_insert_with(|| load_tiletype(db_root, family, &routing_type).ok().flatten());
        if db.is_some() {
            placed.push((tile, routing_type));
        }
    }

    // The tiles' edges are worked out side by side, a batch at a time (all
    // at once they would hold every wire's name several times over), and
    // added in tile order, so wires and PIPs get the numbers they would get
    // one tile after another. (One after another, with the tile type's data
    // copied for each tile, the graph of a 100k-LUT device took 28 s.)
    //
    // Adding is the part that cannot be shared out, so it is kept small:
    // each tile names every wire of its edges once, and only those names
    // are looked up among the graph's wires (a tenth of the lookups two
    // per edge would be, on a device with 28 million PIPs); the PIPs at
    // each wire are gathered by wire number and put in their maps at the
    // end.
    use rayon::prelude::*;
    let mut pips_into: Vec<Vec<PipId>> = Vec::new();
    let mut pips_from: Vec<Vec<PipId>> = Vec::new();
    for batch in placed.chunks(EDGE_BATCH_TILES) {
        let edges: Vec<TileEdges> = batch
            .par_iter()
            .map(|(tile, routing_type)| {
                cache
                    .get(routing_type)
                    .and_then(Option::as_ref)
                    .map(|db| TileEdges::of(tile_edges_with_clocks(tile, db, clocks)))
                    .unwrap_or_default()
            })
            .collect();
        for ((tile, _), edges) in batch.iter().zip(edges) {
            let wires: Vec<WireId> = edges.nodes.into_iter().map(|n| g.intern(n)).collect();
            pips_into.resize_with(g.wires.len(), Vec::new);
            pips_from.resize_with(g.wires.len(), Vec::new);
            for edge in edges.edges {
                let src = wires[edge.src as usize];
                let dst = wires[edge.dst as usize];
                let pid = PipId(g.pips.len() as u32);
                g.pips.push(Pip {
                    id: pid,
                    src_wire: src,
                    dst_wire: dst,
                    delay: if edge.configurable { pip_delay } else { 0 },
                    configurable: edge.configurable,
                    tile_x: tile.x,
                    tile_y: tile.y,
                });
                g.pip_bits.push(edge.bits);
                pips_into[dst.0 as usize].push(pid);
                pips_from[src.0 as usize].push(pid);
            }
        }
    }
    let by_wire = |pips: Vec<Vec<PipId>>| {
        pips.into_iter()
            .enumerate()
            .filter(|(_, pips)| !pips.is_empty())
            .map(|(wire, pips)| (WireId(wire as u32), pips))
            .collect()
    };
    (g.wire_to_pips, g.wire_src_pips) = rayon::join(|| by_wire(pips_into), || by_wire(pips_from));
    Ok(g)
}

/// The device's dedicated clock network: the arcs of every tile whose wiring
/// carries device-global (`G:`) wires, such as the clock muxes of the edges
/// and centre, the PLL tiles, and the I/O tiles' edge clock taps. General
/// routing tiles have none, so a path found here is one a clock takes without
/// entering general routing (from a PLL's output to an edge clock
/// synchronizer, say).
#[derive(Debug, Default)]
pub struct ClockNetwork {
    next: crate::collections::HashMap<NodeKey, Vec<NodeKey>>,
}

impl ClockNetwork {
    /// The network of a device whose tiles are `tiles`.
    pub fn load(db_root: &Path, family: &str, tiles: &[PrjoxideTile]) -> Result<Self, String> {
        let mut cache: crate::collections::HashMap<String, Option<TileBitsDb>> =
            crate::collections::HashMap::default();
        let mut network = Self::default();
        for tile in tiles {
            let routing_type = routing_tiletype(tile, tiles);
            if !cache.contains_key(&routing_type) {
                let db = load_tiletype(db_root, family, &routing_type)?
                    .filter(TileBitsDb::carries_global_wires);
                cache.insert(routing_type.clone(), db);
            }
            let Some(db) = cache.get(&routing_type).and_then(Option::as_ref) else {
                continue;
            };
            for edge in tile_edges(tile, db) {
                network.next.entry(edge.src).or_default().push(edge.dst);
            }
        }
        Ok(network)
    }

    /// Whether `from` has an arc of the network leaving it.
    pub fn drives(&self, from: &NodeKey) -> bool {
        self.next.get(from).is_some_and(|n| !n.is_empty())
    }

    /// Whether a path of the network leads from any of `from` to `to`.
    pub fn reaches(&self, from: &[NodeKey], to: &NodeKey) -> bool {
        let mut seen: crate::collections::HashSet<&NodeKey> =
            crate::collections::HashSet::default();
        let mut queue: Vec<&NodeKey> = from.iter().collect();
        while let Some(node) = queue.pop() {
            if node == to {
                return true;
            }
            if !seen.insert(node) {
                continue;
            }
            queue.extend(self.next.get(node).into_iter().flatten());
        }
        false
    }
}

impl TileBitsDb {
    /// Whether any arc of the tile type starts or ends on a device-global
    /// wire other than the constant `VCC`.
    fn carries_global_wires(&self) -> bool {
        let global = |w: &str| w.starts_with("G:") && w != "G:VCC";
        self.pips
            .iter()
            .any(|(dst, arcs)| global(dst) || arcs.iter().any(|a| global(&a.from_wire)))
            || self
                .conns
                .iter()
                .any(|(dst, conns)| global(dst) || conns.iter().any(|c| global(&c.from_wire)))
    }
}

#[cfg(test)]
mod tests {

    /// A tile's edges name each wire once, in the order the edges first use
    /// them (source before destination): the order the graph numbers them in
    #[test]
    fn a_tiles_edges_name_each_wire_once_in_order_of_use() {
        let node = |name: &str| NodeKey::Local {
            x: 1,
            y: 2,
            name: name.to_string(),
        };
        let edge = |src: &str, dst: &str, configurable: bool| ResolvedEdge {
            src: node(src),
            dst: node(dst),
            configurable,
            bits: Vec::new(),
        };
        let edges = TileEdges::of(vec![
            edge("b", "a", true),
            edge("a", "c", false),
            edge("b", "c", true),
        ]);
        assert_eq!(edges.nodes, vec![node("b"), node("a"), node("c")]);
        let indexed: Vec<_> = edges
            .edges
            .iter()
            .map(|e| (e.src, e.dst, e.configurable))
            .collect();
        assert_eq!(indexed, vec![(0, 1, true), (1, 2, false), (0, 2, true)]);
    }
    #[test]
    fn tile_clock_lines_take_clock_network_branches_only() {
        assert!(is_usable_pip("JCLK0", "BRANCH:HPBX0000"));
        assert!(is_usable_pip("JCLK1", "BRANCH:HPBX0700"));
        assert!(!is_usable_pip("JCLK0", "V00T0000"));
        assert!(!is_usable_pip("JCLK1", "N1:V01S0000"));
        assert!(!is_usable_pip("JCLK0", "G:VCC"));
        assert!(is_usable_pip("JCLK_SLICEA", "JCLK0"));
    }
    use super::*;

    fn local(x: u32, y: u32, n: &str) -> NodeKey {
        NodeKey::Local {
            x,
            y,
            name: n.to_string(),
        }
    }

    /// A CertusPro-NX block RAM tile fuzzed for its settings only keeps
    /// them, and takes CrossLink-NX's wiring to the fabric
    #[test]
    fn settings_only_tile_takes_crosslink_routing() {
        let own: TileBitsDb = ron::from_str(
            r#"(enums: {"EBR0.MODE": (options: {"PDP16K": [(frame:1,bit:2,invert:false,),]},)})"#,
        )
        .unwrap();
        let lifcl: TileBitsDb = ron::from_str(
            r#"(
                enums: {"EBR0.MODE": (options: {"PDP16K": [(frame:9,bit:9,invert:false,),]},)},
                conns: {"N1:JF0": [(from_wire: "N1W1:JDOA4_EBR_CORE",)]},
            )"#,
        )
        .unwrap();
        let merged = fill_lfcpnx_gaps(Some(own), Some(lifcl), "EBR_1").unwrap();
        assert_eq!(merged.conns.len(), 1, "CrossLink-NX wiring");
        let mode = &merged.enums["EBR0.MODE"].options["PDP16K"];
        assert_eq!((mode[0].frame, mode[0].bit), (1, 2), "own settings");
    }

    #[test]
    fn bare_name_is_local_to_tile() {
        // From PLC.ron: site/local wires carry no prefix.
        assert_eq!(resolve_wire(20, 10, "JF0"), Some(local(20, 10, "JF0")));
        assert_eq!(
            resolve_wire(20, 10, "H02E0001"),
            Some(local(20, 10, "H02E0001"))
        );
    }

    #[test]
    fn cardinal_prefixes_shift_home_tile() {
        // N3: → 3 tiles up (−y). From PLC.ron "N3:V06S0003".
        assert_eq!(
            resolve_wire(20, 10, "N3:V06S0003"),
            Some(local(20, 7, "V06S0003"))
        );
        // W3: → 3 tiles left (−x). From PLC.ron "W3:H06E0003".
        assert_eq!(
            resolve_wire(20, 10, "W3:H06E0003"),
            Some(local(17, 10, "H06E0003"))
        );
        // N1: → 1 up. From PLC.ron "N1:V01S0000".
        assert_eq!(
            resolve_wire(20, 10, "N1:V01S0000"),
            Some(local(20, 9, "V01S0000"))
        );
    }

    #[test]
    fn south_and_east_directions() {
        assert_eq!(resolve_wire(20, 10, "S2:FOO"), Some(local(20, 12, "FOO")));
        assert_eq!(resolve_wire(20, 10, "E4:BAR"), Some(local(24, 10, "BAR")));
    }

    #[test]
    fn combined_prefix_ns_then_ew() {
        // Grammar is ([NS]\d+)?([EW]\d+)? — N then E.
        assert_eq!(
            resolve_wire(20, 10, "S2E1:WIRE"),
            Some(local(21, 12, "WIRE"))
        );
        assert_eq!(
            resolve_wire(20, 10, "N1W2:WIRE"),
            Some(local(18, 9, "WIRE"))
        );
    }

    #[test]
    fn unification_two_tiles_same_node() {
        // A wire 3 tiles north of (20,10) is the SAME node as one 3 tiles south
        // of (20,4): both are home (20,7)/V06S0003.
        let a = resolve_wire(20, 10, "N3:V06S0003").unwrap();
        let b = resolve_wire(20, 4, "S3:V06S0003").unwrap();
        assert_eq!(a, b);
    }

    #[test]
    fn global_and_special_prefixes() {
        assert_eq!(
            resolve_wire(20, 10, "G:HFSN0000"),
            Some(NodeKey::Global("HFSN0000".to_string()))
        );
        assert_eq!(
            resolve_wire(20, 10, "VCC"),
            Some(NodeKey::Global("VCC".to_string()))
        );
        assert!(matches!(
            resolve_wire(20, 10, "SPINE:VPSX0500").unwrap(),
            NodeKey::Special(_)
        ));
        assert!(matches!(
            resolve_wire(20, 10, "BRANCH_L:HPBX0100").unwrap(),
            NodeKey::Special(_)
        ));
    }

    #[test]
    fn border_underflow_returns_none() {
        // 3 tiles north of row 1 underflows — dropped as a border artifact.
        assert_eq!(resolve_wire(20, 1, "N3:V06S0003"), None);
    }

    // --- M1b-part2: real RON parse + edge resolution on actual silicon data ---

    use super::super::prjoxide_load::{find_database, load_tilegrid};
    use super::super::NexusVariant;

    #[test]
    fn real_plc_pip_resolves_with_global_bits() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let variant = NexusVariant::Lfcpnx100;
        let tiles = load_tilegrid(&db, variant).expect("tilegrid");
        // An interior PLC tile (avoid borders so resolution is exact).
        let plc = tiles
            .iter()
            .find(|t| t.tiletype == "PLC" && t.x > 5 && t.y > 5)
            .expect("a PLC tile");
        let bits_db = load_tiletype(&db, variant.prjoxide_family(), "PLC")
            .expect("load PLC.ron")
            .expect("PLC.ron exists");

        let edges = tile_edges(plc, &bits_db);
        assert!(!edges.is_empty(), "PLC has routing edges");

        // The canonical first pip from PLC.ron: dst "E1:H02E0001" <- "JF0",
        // bits [(f25,b6),(f26,b7)]. dst resolves +1 in x; src is local.
        let dst = NodeKey::Local {
            x: plc.x + 1,
            y: plc.y,
            name: "H02E0001".to_string(),
        };
        let src = NodeKey::Local {
            x: plc.x,
            y: plc.y,
            name: "JF0".to_string(),
        };
        let edge = edges
            .iter()
            .find(|e| e.dst == dst && e.src == src)
            .expect("E1:H02E0001 <- JF0 pip present");

        assert!(edge.configurable);
        assert!(edge.bits.contains(&GlobalBit {
            frame: plc.start_frame + 25,
            bit: plc.start_bit + 6,
            invert: false,
        }));
        assert!(edge.bits.contains(&GlobalBit {
            frame: plc.start_frame + 26,
            bit: plc.start_bit + 7,
            invert: false,
        }));

        // Fixed conns resolve too (always-on, no bits). PLC.ron: "JA0_SLICEA" <- "JA0".
        let has_conn = edges.iter().any(|e| {
            !e.configurable
                && e.dst
                    == NodeKey::Local {
                        x: plc.x,
                        y: plc.y,
                        name: "JA0_SLICEA".to_string(),
                    }
        });
        assert!(has_conn, "fixed connection JA0_SLICEA resolved");

        // Each register's data pin can be reached from its slice's LUT
        // output without leaving the slice
        let local = |name: &str| NodeKey::Local {
            x: plc.x,
            y: plc.y,
            name: name.to_string(),
        };
        for slice in ["A", "B", "C", "D"] {
            for reg in 0..2 {
                let (src, dst) = (
                    local(&format!("JDI{reg}_SLICE{slice}")),
                    local(&format!("JM{reg}_SLICE{slice}")),
                );
                assert!(
                    edges
                        .iter()
                        .any(|e| e.src == src && e.dst == dst && e.bits.is_empty()),
                    "no in-slice path into register {reg} of slice {slice}"
                );
            }
        }

        eprintln!(
            "M1b-part2 OK: PLC@({},{}) → {} edges ({} configurable pips + fixed conns), \
             global bits offset by frame+{} bit+{}",
            plc.x,
            plc.y,
            edges.len(),
            edges.iter().filter(|e| e.configurable).count(),
            plc.start_frame,
            plc.start_bit,
        );
    }

    #[test]
    fn build_region_graph_is_consistent() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let variant = NexusVariant::Lfcpnx100;
        let tiles = load_tilegrid(&db, variant).expect("tilegrid");
        // A small interior window keeps the build cheap and edges in-bounds.
        let g = build_routing_graph(&db, variant.prjoxide_family(), &tiles, Some((6, 6, 10, 10)))
            .expect("build graph");

        assert!(!g.wires.is_empty() && !g.pips.is_empty(), "graph populated");

        // pip_bits is parallel to pips.
        assert_eq!(g.pip_bits.len(), g.pips.len(), "pip_bits parallel to pips");

        // Every pip's endpoints are valid wire indices, and the adjacency maps
        // agree with the flat pip array.
        for pip in &g.pips {
            assert!((pip.src_wire.0 as usize) < g.wires.len());
            assert!((pip.dst_wire.0 as usize) < g.wires.len());
            assert!(
                g.wire_to_pips[&pip.dst_wire].contains(&pip.id),
                "dst adjacency contains pip"
            );
            assert!(
                g.wire_src_pips[&pip.src_wire].contains(&pip.id),
                "src adjacency contains pip"
            );
        }

        // Interning is sound: name → id → same name round-trips, and each name unique.
        for (name, &id) in &g.wire_names {
            assert_eq!(&g.wires[id.0 as usize].name, name);
        }
        assert_eq!(
            g.wire_names.len(),
            g.wires.len(),
            "every wire interned exactly once"
        );

        // Configurable pips carry bits; fixed conns don't.
        let cfg_with_bits = g
            .pips
            .iter()
            .zip(&g.pip_bits)
            .filter(|(p, b)| p.configurable && !b.is_empty())
            .count();
        let conns = g.pips.iter().filter(|p| !p.configurable).count();
        assert!(cfg_with_bits > 0, "some configurable pips carry bits");

        eprintln!(
            "M1b-part3 OK: region (6,6)-(10,10) → {} wires, {} pips ({} cfg+bits, {} fixed conns), \
             {} total config bits",
            g.wires.len(),
            g.pips.len(),
            cfg_with_bits,
            conns,
            g.pip_bits.iter().map(|b| b.len()).sum::<usize>(),
        );
    }

    #[test]
    fn corner_io_tiles_take_the_wiring_of_their_slot() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        for variant in [NexusVariant::Lfcpnx100, NexusVariant::Lifcl40] {
            let tiles = load_tilegrid(&db, variant).expect("tilegrid");
            let corners: Vec<&PrjoxideTile> = tiles
                .iter()
                .filter(|t| t.tiletype.starts_with("SYSIO_B") && t.tiletype.ends_with("_C"))
                .collect();
            assert!(!corners.is_empty(), "{variant:?} has corner IO tiles");
            for corner in corners {
                // Slots alternate down the edge, so the IO tiles on either
                // side of a corner share a slot, and the corner takes the other.
                let edge_io: Vec<&PrjoxideTile> = tiles
                    .iter()
                    .filter(|t| t.x == corner.x && t.tiletype.starts_with("SYSIO_B"))
                    .filter(|t| t.tiletype.ends_with("_ODD") || t.tiletype.ends_with("_EVEN"))
                    .collect();
                let before = edge_io
                    .iter()
                    .filter(|t| t.y < corner.y)
                    .max_by_key(|t| t.y);
                let after = edge_io
                    .iter()
                    .filter(|t| t.y > corner.y)
                    .min_by_key(|t| t.y);
                let (Some(before), Some(after)) = (before, after) else {
                    continue;
                };
                let parity = |t: &PrjoxideTile| t.tiletype.rsplit('_').next().unwrap().to_string();
                assert_eq!(
                    parity(before),
                    parity(after),
                    "{} sits between slots",
                    corner.name
                );
                let expected = if parity(before) == "ODD" {
                    "EVEN"
                } else {
                    "ODD"
                };
                let base = corner.tiletype.strip_suffix("_C").unwrap();
                assert_eq!(
                    routing_tiletype(corner, &tiles),
                    format!("{base}_{expected}"),
                    "{}",
                    corner.name
                );
            }
        }

        // CertusPro-NX's pad PR28B sits in an even-slot corner: its output comes
        // from the C0 CIB mux, not B4 (which is its tristate).
        let variant = NexusVariant::Lfcpnx100;
        let tiles = load_tilegrid(&db, variant).expect("tilegrid");
        let g = build_routing_graph(
            &db,
            variant.prjoxide_family(),
            &tiles,
            Some((158, 27, 159, 29)),
        )
        .expect("build graph");
        let wire = |name: &str| g.wire_names[name];
        let drivers = |dst: &str| -> Vec<String> {
            g.wire_to_pips[&wire(dst)]
                .iter()
                .map(|p| {
                    g.wires[g.pips[p.0 as usize].src_wire.0 as usize]
                        .name
                        .clone()
                })
                .collect()
        };
        let output = drivers("R28C159_JPADDO_SEIO33_CORE_IOB");
        assert!(
            output.iter().any(|i: &String| i == "R28C158_JCIBMUXOUTC0"),
            "{output:?}"
        );
        assert!(
            !output.iter().any(|i: &String| i == "R28C158_JCIBMUXOUTB4"),
            "{output:?}"
        );
        let tristate = drivers("R28C159_JPADDT_SEIO33_CORE_IOB");
        assert!(
            tristate
                .iter()
                .any(|i: &String| i == "R28C158_JCIBMUXOUTB4"),
            "{tristate:?}"
        );
        // Pad A's wiring is the same in both slots.
        let output_a = drivers("R28C159_JPADDO_SEIO33_CORE_IOA");
        assert!(
            output_a
                .iter()
                .any(|i: &String| i == "R28C158_JCIBMUXOUTA0"),
            "{output_a:?}"
        );
    }
}
