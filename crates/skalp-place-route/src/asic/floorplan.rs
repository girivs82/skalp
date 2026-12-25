//! The floorplan: how big the core is, its rows, the well taps in them,
//! the routing tracks, and where the pins sit on the chip's edge

use super::design::{Component, Design, Orient, Row, Status, Terminals, Tracks};
use super::lef::{Layer, Lef, MacroClass, PinUse};
use super::power::PowerOptions;
use super::wiring::Wired;
use super::{AsicError, Result};

use skalp_lir::pdk_netlist::PhysicalNetlist;

/// A rectangle in the design's units: x0, y0, x1, y1
type Shape = (i64, i64, i64, i64);

/// What the floorplan is to be like
#[derive(Debug, Clone)]
pub struct FloorplanOptions {
    /// Share of the row area the design's cells fill, above 0 and at most 1
    pub utilization: f64,
    /// Core height over core width
    pub aspect_ratio: f64,
    /// Space between the core and the chip's edge, in microns; four row
    /// heights when not given
    pub core_margin_um: Option<f64>,
    /// Well taps: the cell to use and the largest distance in microns from
    /// any point of a row to a tap (a rule of the process). No taps are
    /// put in when not given.
    pub tap: Option<(String, f64)>,
    /// The power grid to lay over the rows (see [`super::power`]). None
    /// is laid when not given.
    pub power: Option<PowerOptions>,
    /// The pad ring to set round the core (see [`super::pads`]): the
    /// chip's edge is then the ring's, and every port sits on its pad.
    /// Without, the ports are pins on the edge of the core's margin.
    pub pads: Option<super::pads::PadRingOptions>,
}

impl Default for FloorplanOptions {
    fn default() -> Self {
        FloorplanOptions {
            utilization: 0.5,
            aspect_ratio: 1.0,
            core_margin_um: None,
            tap: None,
            power: None,
            pads: None,
        }
    }
}

/// The well taps of a core of `rows` rows of `sites` sites, as (row, first
/// site): one at each end of every row, and between them a checkerboard
/// (every second `distance` in a row, shifted by one `distance` in the
/// next) so that no point is farther than `distance` from a tap in its own
/// or a neighbouring row. The first and last row have no neighbour on one
/// side and get a tap every `distance`.
fn tap_sites(rows: i64, sites: i64, tap_sites: i64, distance_sites: i64) -> Vec<(i64, i64)> {
    let mut taps = Vec::new();
    for row in 0..rows {
        let last = sites - tap_sites;
        taps.push((row, 0));
        let edge_row = row == 0 || row == rows - 1;
        let (first, pitch) = if edge_row {
            (distance_sites, distance_sites)
        } else if row % 2 == 1 {
            (distance_sites, 2 * distance_sites)
        } else {
            (2 * distance_sites, 2 * distance_sites)
        };
        let mut site = first;
        while site + tap_sites <= last {
            if site >= tap_sites {
                taps.push((row, site));
            }
            site += pitch;
        }
        if last >= tap_sites {
            taps.push((row, last));
        }
    }
    taps
}

/// Lay out the floorplan of a netlist: an unplaced design with its die,
/// rows, tracks and fixed well taps
pub fn floorplan(
    netlist: &PhysicalNetlist,
    lef: &Lef,
    options: &FloorplanOptions,
) -> Result<Design> {
    if !(options.utilization > 0.0 && options.utilization <= 1.0) {
        return Err(AsicError::Design(format!(
            "a utilization of {} is not between 0 and 1",
            options.utilization
        )));
    }
    if !(options.aspect_ratio > 0.0 && options.aspect_ratio.is_finite()) {
        return Err(AsicError::Design(format!(
            "an aspect ratio of {} is not a positive number",
            options.aspect_ratio
        )));
    }
    let mut design = Design::from_netlist(netlist, lef)?;

    // The site all the cells sit on
    let mut site_name: Option<&str> = None;
    for c in &design.components {
        let cell = &lef.macros[&c.cell];
        let Some(site) = cell.site.as_deref() else {
            return Err(AsicError::Design(format!(
                "cell `{}` names no site in the LEF",
                cell.name
            )));
        };
        match site_name {
            None => site_name = Some(site),
            Some(first) if first != site => {
                return Err(AsicError::Design(format!(
                    "the design mixes cells of site `{first}` and of site `{site}` (`{}`); rows \
                     of one site only are supported",
                    cell.name
                )))
            }
            Some(_) => {}
        }
    }
    let site = match site_name {
        Some(name) => lef
            .sites
            .get(name)
            .ok_or_else(|| AsicError::Design(format!("the LEF files define no site `{name}`")))?,
        None => lef
            .sites
            .values()
            .find(|s| s.is_core)
            .ok_or_else(|| AsicError::Design("the LEF files define no core site".into()))?,
    };
    let site_w = lef.dbu(site.width);
    let row_h = lef.dbu(site.height);
    for c in &design.components {
        if c.height != row_h || c.width % site_w != 0 {
            return Err(AsicError::Design(format!(
                "cell `{}` is not one row high and a whole number of sites wide",
                c.cell
            )));
        }
    }

    // The tap cell, in sites
    let tap = match &options.tap {
        None => None,
        Some((name, distance)) => {
            let cell = lef.macros.get(name).ok_or_else(|| {
                AsicError::Design(format!("the LEF files describe no tap cell `{name}`"))
            })?;
            let width = lef.dbu(cell.width);
            if cell.class != MacroClass::WellTap {
                return Err(AsicError::Design(format!(
                    "`{name}` is not a well tap (the LEF does not give it `CLASS CORE WELLTAP`)"
                )));
            }
            if lef.dbu(cell.height) != row_h || width % site_w != 0 {
                return Err(AsicError::Design(format!(
                    "tap cell `{name}` does not fit the rows of site `{}`",
                    site.name
                )));
            }
            let distance_sites = lef.dbu(*distance) / site_w;
            if distance_sites <= width / site_w {
                return Err(AsicError::Design(format!(
                    "a tap distance of {distance} um is no more than the tap cell is wide"
                )));
            }
            Some((cell, width / site_w, distance_sites))
        }
    };

    let cell_area: i64 = design.components.iter().map(|c| c.width * c.height).sum();
    let widest = design.components.iter().map(|c| c.width).max().unwrap_or(0);
    let (pin_h, pin_v) = lef
        .pin_layers(design.components.iter().map(|c| c.cell.as_str()))
        .ok_or_else(|| {
            AsicError::Design(
                "the LEF files have no horizontal and vertical routing layer above the cells' own \
             to put the pins on"
                    .into(),
            )
        })?;

    // Size the core: rows from the area and the aspect ratio, then as many
    // sites as it takes to hold the cells at the utilization asked for
    // beside the taps, and the pins on the edge.
    let wanted = (cell_area as f64 / options.utilization).max((site_w * row_h) as f64);
    let rows = ((wanted * options.aspect_ratio).sqrt() / row_h as f64)
        .round()
        .max(1.0) as i64;
    let mut sites = ((wanted / (rows * row_h) as f64) / site_w as f64).ceil() as i64;
    let taps = loop {
        let taps = match tap {
            Some((_, tap_w, distance)) => tap_sites(rows, sites, tap_w, distance),
            None => Vec::new(),
        };
        let tap_w = tap.map_or(0, |t| t.1);
        let free_sites = rows * sites - taps.len() as i64 * tap_w;
        let filled = cell_area as f64 / (free_sites * site_w * row_h).max(1) as f64;
        // The widest cell must fit between two taps
        let widest_gap = match tap {
            Some((_, tap_w, distance)) => (sites - 2 * tap_w).min(distance - tap_w),
            None => sites,
        };
        let pin_slots = 2 * (rows * row_h / lef.dbu(pin_h.pitch.1).max(1))
            + 2 * (sites * site_w / lef.dbu(pin_v.pitch.0).max(1));
        if filled <= options.utilization + 1e-9
            && widest_gap * site_w >= widest
            && pin_slots >= design.pins.len() as i64 + 4
            && free_sites > 0
        {
            break taps;
        }
        if sites > 50_000_000 {
            return Err(AsicError::Design(
                "no core holds the design's cells between the well taps".into(),
            ));
        }
        sites += (sites / 50).max(1);
    };

    let margin = match options.core_margin_um {
        Some(margin) if margin >= 0.0 => lef.dbu(margin),
        Some(margin) => {
            return Err(AsicError::Design(format!(
                "a core margin of {margin} um is negative"
            )))
        }
        None => 4 * row_h,
    };
    let margin_x = (margin + site_w - 1) / site_w * site_w;
    let margin_y = (margin + row_h - 1) / row_h * row_h;
    design.die = (
        0,
        0,
        2 * margin_x + sites * site_w,
        2 * margin_y + rows * row_h,
    );
    // With a pad ring the chip is the ring's, and the core with its
    // margin sits in the middle of what the ring leaves free, on the
    // manufacturing grid's multiples the sites are
    let (mut shift_x, mut shift_y) = (0, 0);
    if let Some(pads) = &options.pads {
        // (a site and a row more than the core, to have that grid to
        // set it on)
        let ring = super::pads::ring(lef, pads, (design.die.2 + site_w, design.die.3 + row_h))?;
        let (x0, y0, x1, y1) = ring.inside;
        // The rows stand on multiples of the site and of the row's
        // height from the chip's corner, as without a ring: the cells'
        // pins lie on the tracks only there
        let up = |v: i64, step: i64| (v + step - 1).div_euclid(step) * step;
        shift_x = up(x0 + (x1 - x0 - design.die.2) / 2, site_w);
        shift_y = up(y0 + (y1 - y0 - design.die.3) / 2, row_h);
        if shift_x + design.die.2 > x1 || shift_y + design.die.3 > y1 {
            return Err(AsicError::Design(
                "the pad ring leaves the core no room on the rows' grid".into(),
            ));
        }
        design.die = ring.die;
        design.ring = Some(ring);
    }
    design.rows = (0..rows)
        .map(|i| Row {
            name: format!("ROW_{i}"),
            site: site.name.clone(),
            x: shift_x + margin_x,
            y: shift_y + margin_y + i * row_h,
            orient: if i % 2 == 0 { Orient::N } else { Orient::FS },
            sites,
            step: site_w,
            height: row_h,
        })
        .collect();

    for layer in &lef.layers {
        for at_x in [true, false] {
            let (pitch, offset, extent) = if at_x {
                (layer.pitch.0, layer.offset.0, design.die.2)
            } else {
                (layer.pitch.1, layer.offset.1, design.die.3)
            };
            let (step, start) = (lef.dbu(pitch), lef.dbu(offset));
            if step > 0 && start < extent {
                design.tracks.push(Tracks {
                    layer: layer.name.clone(),
                    at_x,
                    start,
                    count: (extent - 1 - start) / step + 1,
                    step,
                });
            }
        }
    }

    if let Some((cell, tap_w, _)) = tap {
        for (index, (row, site)) in taps.iter().enumerate() {
            let r = &design.rows[*row as usize];
            design.components.push(Component {
                name: format!("TAP_{row}_{index}"),
                cell: cell.name.clone(),
                x: r.x + site * site_w,
                y: r.y,
                orient: r.orient,
                status: Status::Fixed,
                width: tap_w * site_w,
                height: row_h,
                physical_only: true,
            });
        }
    }

    if let Some(pads) = &options.pads {
        super::pads::seat_ports(&mut design, lef, pads)?;
    }
    if let Some(power) = &options.power {
        design.power = Some(super::power::build(&design, lef, power)?);
    }
    // The pads' pins for the core's supply are on the grid's nets
    if let (Some(ring), Some(grid)) = (design.ring.as_mut(), design.power.as_mut()) {
        for supply in ring.supplies.iter_mut().filter(|s| s.core) {
            if let Some(net) = grid.nets.iter_mut().find(|net| net.ground == supply.ground) {
                supply.net = net.name.clone();
                if !net.pins.contains(&supply.pin) {
                    net.pins.push(supply.pin.clone());
                }
            }
        }
    }
    Ok(design)
}

/// Place the pins in port order around the chip's edge: where they start
/// before the cells say better
pub fn spread_pins(design: &mut Design, lef: &Lef) -> Result<()> {
    // Ports on pads stay on them
    if design.ring.is_some() {
        return Ok(());
    }
    let (x0, y0, x1, y1) = design.die;
    let (w, h) = (x1 - x0, y1 - y0);
    let count = design.pins.len().max(1) as i64;
    let around: Vec<(i64, i64)> = (0..design.pins.len() as i64)
        .map(|i| {
            // Up the left edge, along the top, down the right, back along
            // the bottom
            let along = (2 * i + 1) * (w + h) / count;
            if along < h {
                (x0, y0 + along)
            } else if along < h + w {
                (x0 + along - h, y1)
            } else if along < 2 * h + w {
                (x1, y1 - (along - h - w))
            } else {
                (x1 - (along - 2 * h - w), y0)
            }
        })
        .collect();
    place_pins(design, lef, &around)
}

/// Move every pin to the edge point nearest the cells it connects, keeping
/// each on a routing track of its own
pub fn assign_pins(design: &mut Design, lef: &Lef) -> Result<()> {
    // Ports on pads stay on them
    if design.ring.is_some() {
        return Ok(());
    }
    let terminals = Terminals::of(design, lef);
    let wanted: Vec<(i64, i64)> = design
        .pins
        .iter()
        .map(|pin| {
            let cells: Vec<(i64, i64)> = terminals.nets[pin.net]
                .iter()
                .filter(|t| !t.is_port)
                .map(|t| terminals.position(design, t))
                .collect();
            if cells.is_empty() {
                (pin.x, pin.y)
            } else {
                let n = cells.len() as i64;
                (
                    cells.iter().map(|p| p.0).sum::<i64>() / n,
                    cells.iter().map(|p| p.1).sum::<i64>() / n,
                )
            }
        })
        .collect();
    place_pins(design, lef, &wanted)
}

/// One edge of the die and the tracks pins can sit on
struct Edge {
    /// Left or right (pins on tracks at fixed y); top or bottom otherwise
    vertical: bool,
    /// The edge's x (vertical) or y
    at: i64,
    /// Track coordinates along the edge, ascending
    slots: Vec<i64>,
    /// Pins given to this edge: (wanted coordinate along it, pin)
    pins: Vec<(i64, usize)>,
}

/// Put each pin on a track at the edge, as near its wanted point as the
/// other pins allow
fn place_pins(design: &mut Design, lef: &Lef, wanted: &[(i64, i64)]) -> Result<()> {
    if design.pins.is_empty() {
        return Ok(());
    }
    let (pin_h, pin_v) = lef
        .pin_layers(design.components.iter().map(|c| c.cell.as_str()))
        .ok_or_else(|| {
            AsicError::Design("the LEF files have no routing layers to put the pins on".into())
        })?;
    let (x0, y0, x1, y1) = design.die;
    let core = design.core();

    // Tracks of a layer inside the core's span (clear of the corners)
    let tracks_in = |layer: &Layer, at_x: bool, low: i64, high: i64| -> Vec<i64> {
        let (pitch, offset) = if at_x {
            (layer.pitch.0, layer.offset.0)
        } else {
            (layer.pitch.1, layer.offset.1)
        };
        let (step, start) = (design.to_dbu(pitch), design.to_dbu(offset));
        let half = design.to_dbu(layer.width) / 2;
        let mut slots = Vec::new();
        if step > 0 {
            let mut at = start + (low + half - start).max(0).div_euclid(step) * step;
            while at + half <= high {
                if at - half >= low {
                    slots.push(at);
                }
                at += step;
            }
        }
        slots
    };
    let across = tracks_in(pin_h, false, core.1, core.3);
    let along = tracks_in(pin_v, true, core.0, core.2);
    let total = 2 * (across.len() + along.len());
    // A free track between pins when there is room for it
    let stride = if total / 2 >= design.pins.len() + 4 {
        2
    } else {
        1
    };
    let every = |slots: &[i64]| -> Vec<i64> { slots.iter().copied().step_by(stride).collect() };
    let mut edges = [
        Edge {
            vertical: true,
            at: x0,
            slots: every(&across),
            pins: Vec::new(),
        },
        Edge {
            vertical: true,
            at: x1,
            slots: every(&across),
            pins: Vec::new(),
        },
        Edge {
            vertical: false,
            at: y0,
            slots: every(&along),
            pins: Vec::new(),
        },
        Edge {
            vertical: false,
            at: y1,
            slots: every(&along),
            pins: Vec::new(),
        },
    ];
    let capacity: usize = edges.iter().map(|e| e.slots.len()).sum();
    if capacity < design.pins.len() {
        return Err(AsicError::Design(format!(
            "the chip's edge has {capacity} tracks for {} pins",
            design.pins.len()
        )));
    }

    // Each pin to its nearest edge with a track left, the pins nearest an
    // edge choosing first
    let distance = |edge: &Edge, (x, y): (i64, i64)| -> i64 {
        if edge.vertical {
            (x - edge.at).abs()
        } else {
            (y - edge.at).abs()
        }
    };
    let mut order: Vec<usize> = (0..design.pins.len()).collect();
    order.sort_by_key(|&p| {
        (
            edges
                .iter()
                .map(|e| distance(e, wanted[p]))
                .min()
                .unwrap_or(0),
            p,
        )
    });
    for p in order {
        let best = edges
            .iter()
            .enumerate()
            .filter(|(_, e)| e.pins.len() < e.slots.len())
            .min_by_key(|(i, e)| (distance(e, wanted[p]), *i))
            .map(|(i, _)| i);
        let Some(best) = best else {
            return Err(AsicError::Design("no track is left for a pin".into()));
        };
        let coordinate = if edges[best].vertical {
            wanted[p].1
        } else {
            wanted[p].0
        };
        edges[best].pins.push((coordinate, p));
    }

    let grid = design.to_dbu(lef.manufacturing_grid.unwrap_or(0.0)).max(1);
    // A pin's rectangle: as wide as a wire of the layer, long enough for
    // the layer's smallest area and for a via to land, centered on the
    // pin's position with every corner on the manufacturing grid
    let pin_size = |layer: &Layer, pitch: f64| -> (i64, i64) {
        let even = |length: i64| (length + 2 * grid - 1) / (2 * grid) * (2 * grid);
        let width = even(design.to_dbu(layer.width));
        let by_area = layer
            .min_area
            .map_or(0, |area| design.to_dbu(area / layer.width.max(1e-9)));
        (width, even(by_area.max(design.to_dbu(2.0 * pitch))))
    };
    let size_h = pin_size(pin_h, pin_h.pitch.0);
    let size_v = pin_size(pin_v, pin_v.pitch.1);

    for edge in &mut edges {
        edge.pins.sort();
        let n = edge.slots.len() as i64;
        // The nearest track for each pin, in order, none shared
        let mut slot: Vec<i64> = edge
            .pins
            .iter()
            .map(|(coordinate, _)| {
                let after = edge.slots.partition_point(|s| s < coordinate) as i64;
                let before = (after - 1).max(0);
                let after = after.min(n - 1);
                if (edge.slots[before as usize] - coordinate).abs()
                    <= (edge.slots[after as usize] - coordinate).abs()
                {
                    before
                } else {
                    after
                }
            })
            .collect();
        for i in 1..slot.len() {
            slot[i] = slot[i].max(slot[i - 1] + 1);
        }
        let mut limit = n - 1;
        for s in slot.iter_mut().rev() {
            *s = (*s).min(limit);
            limit = *s - 1;
        }
        for ((_, p), s) in edge.pins.iter().zip(&slot) {
            let track = edge.slots[*s as usize];
            let pin = &mut design.pins[*p];
            pin.placed = true;
            if edge.vertical {
                // A horizontal wire running in from the left or right edge
                let (width, length) = size_h;
                pin.layer = pin_h.name.clone();
                pin.shape = (-length / 2, -width / 2, length / 2, width / 2);
                pin.x = if edge.at == x0 {
                    x0 + length / 2
                } else {
                    x1 - length / 2
                };
                pin.y = track;
            } else {
                let (width, length) = size_v;
                pin.layer = pin_v.name.clone();
                pin.shape = (-width / 2, -length / 2, width / 2, length / 2);
                pin.x = track;
                pin.y = if edge.at == y0 {
                    y0 + length / 2
                } else {
                    y1 - length / 2
                };
            }
        }
    }
    Ok(())
}

/// A fill cell: its name, its width, and its metal that is no pin, on
/// the layers wires are drawn on (layer and rectangle)
type FillCell<'a> = (&'a str, i64, Vec<(usize, Shape)>);

/// What [`fill`] did
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Filled {
    /// Fill cells put in
    pub cells: usize,
    /// Sites left free: every fill cell that fits there would bring
    /// metal too near a wire
    pub sites_left: usize,
}

/// A design with fill cells on every site of its rows that no cell
/// stands on, for the layout that goes to the mask: a process wants
/// its wells and implants unbroken along a row (IHP's sg13g2: an
/// n-well gap of one site between two cells is narrower than the rule
/// allows). `cells` are the names to use, with `*` for any text; a gap
/// takes the widest that fits first, and of two as wide the one whose
/// name was given first (decoupling cells before plain fill, say).
///
/// The cells go in after the wires are drawn, so only cells of class
/// `CORE SPACER` whose pins are power and ground are taken. One may
/// have metal that is no pin (sky130's fill cells have the local
/// interconnect of their rails, decoupling cells their capacitor's
/// plates): such a cell is put only where that metal keeps its layer's
/// distance from every wire of `wired`, and where it does not, a cell
/// that does is taken, the widest first again. Without `wired` nothing
/// is drawn and every cell fits.
pub fn fill(
    design: &Design,
    lef: &Lef,
    cells: &[String],
    wired: Option<&Wired>,
) -> Result<(Design, Filled)> {
    let dbu = design.dbu as f64;
    // Name, width, and the cell's metal that is no pin, on the layers
    // wires are drawn on: layer and rectangle
    let mut fills: Vec<FillCell> = Vec::new();
    // Which of the names given each was first matched by
    let mut given: Vec<usize> = Vec::new();
    for cell in lef.macros.values() {
        let Some(by) = cells
            .iter()
            .position(|pattern| skalp_lir::glob::glob_matches(pattern, &cell.name))
        else {
            continue;
        };
        let plain = cell
            .pins
            .values()
            .all(|pin| matches!(pin.pin_use, PinUse::Power | PinUse::Ground));
        if cell.class != MacroClass::Spacer || !plain {
            return Err(AsicError::Design(format!(
                "`{}` cannot be a fill cell: it is put in after the wires are drawn, so it \
                 must be of class CORE SPACER with no pin but power and ground",
                cell.name
            )));
        }
        let metal = cell
            .obstructions
            .iter()
            .filter_map(|(layer, r)| {
                let layer = lef.layers.iter().position(|l| &l.name == layer)?;
                Some((
                    layer,
                    (
                        design.to_dbu(r.x0),
                        design.to_dbu(r.y0),
                        design.to_dbu(r.x1),
                        design.to_dbu(r.y1),
                    ),
                ))
            })
            .collect();
        fills.push((&cell.name, (cell.width * dbu).round() as i64, metal));
        given.push(by);
    }
    if fills.is_empty() {
        return Err(AsicError::Design(format!(
            "no cell of the LEF files is named {cells:?}: there is nothing to fill the rows with"
        )));
    }
    // The widest first; of two as wide, the one named first, then by
    // name
    let mut order: Vec<usize> = (0..fills.len()).collect();
    order.sort_by(|&a, &b| {
        fills[b]
            .1
            .cmp(&fills[a].1)
            .then(given[a].cmp(&given[b]))
            .then(fills[a].0.cmp(fills[b].0))
    });
    let fills: Vec<FillCell> = order.into_iter().map(|i| fills[i].clone()).collect();

    // The wires' metal on the layers a fill cell has metal on, by the
    // rows it comes near
    let layers: Vec<usize> = {
        let mut layers: Vec<usize> = fills
            .iter()
            .flat_map(|(_, _, metal)| metal.iter().map(|(layer, _)| *layer))
            .collect();
        layers.sort_unstable();
        layers.dedup();
        layers
    };
    let reach = |layer: usize| design.to_dbu(lef.layers[layer].spacing.farthest());
    let mut drawn: Vec<Vec<(usize, Shape)>> = vec![Vec::new(); design.rows.len()];
    if let Some(wired) = wired.filter(|_| !layers.is_empty()) {
        let mut note = |layer: usize, shape: Shape| {
            if !layers.contains(&layer) {
                return;
            }
            let reach = reach(layer);
            for (index, row) in design.rows.iter().enumerate() {
                if shape.1 < row.y + row.height + reach && shape.3 > row.y - reach {
                    drawn[index].push((layer, shape));
                }
            }
        };
        for wiring in wired.nets.iter().flatten() {
            for s in &wiring.segments {
                let half = design.to_dbu(lef.layers[s.layer].width) / 2;
                note(
                    s.layer,
                    (
                        s.from.0.min(s.to.0) - half,
                        s.from.1.min(s.to.1) - half,
                        s.from.0.max(s.to.0) + half,
                        s.from.1.max(s.to.1) + half,
                    ),
                );
            }
            for (layer, patch) in &wiring.patches {
                note(*layer, *patch);
            }
            for via in &wiring.vias {
                let Some(defined) = lef.vias.get(&wired.vias[via.via]) else {
                    continue;
                };
                for (layer, r) in &defined.shapes {
                    if let Some(layer) = lef.layers.iter().position(|l| &l.name == layer) {
                        note(
                            layer,
                            (
                                via.at.0 + design.to_dbu(r.x0),
                                via.at.1 + design.to_dbu(r.y0),
                                via.at.0 + design.to_dbu(r.x1),
                                via.at.1 + design.to_dbu(r.y1),
                            ),
                        );
                    }
                }
            }
        }
    }
    // Whether a cell's metal, the cell standing at `x` in `row`, keeps
    // its layer's distance from every wire
    let clear = |row: &Row, index: usize, x: i64, width: i64, metal: &[(usize, Shape)]| {
        metal.iter().all(|(layer, (x0, y0, x1, y1))| {
            let (x0, x1) = if row.orient.is_mirrored() {
                (width - x1, width - x0)
            } else {
                (*x0, *x1)
            };
            let (y0, y1) = if row.orient.is_upside_down() {
                (row.height - y1, row.height - y0)
            } else {
                (*y0, *y1)
            };
            let own = (x + x0, row.y + y0, x + x1, row.y + y1);
            drawn[index]
                .iter()
                .filter(|(other, _)| other == layer)
                .all(|(_, wire)| apart(&lef.layers[*layer], dbu, own, *wire))
        })
    };

    let mut filled = design.clone();
    let mut done = Filled {
        cells: 0,
        sites_left: 0,
    };
    for (index, row) in design.rows.iter().enumerate() {
        let mut taken: Vec<(i64, i64)> = design
            .components
            .iter()
            .filter(|c| c.y < row.y + row.height && c.y + c.height > row.y)
            .map(|c| (c.x.max(row.x), (c.x + c.width).min(row.end())))
            .filter(|(from, to)| from < to)
            .collect();
        taken.sort_unstable();
        taken.push((row.end(), row.end()));
        let mut at = row.x;
        for (from, to) in taken {
            while at < from {
                // On the row's sites, however a cell before it stands
                let start = row.x + (at - row.x + row.step - 1) / row.step * row.step;
                let fits = |width: i64| width % row.step == 0 && start + width <= from;
                if !fills.iter().any(|(_, width, _)| fits(*width)) {
                    if start + row.step <= from {
                        return Err(AsicError::Design(format!(
                            "no fill cell is narrow enough for the {:.3} um left free at x = \
                             {:.3} um in row `{}`",
                            (from - start) as f64 / dbu,
                            start as f64 / dbu,
                            row.name
                        )));
                    }
                    break;
                }
                let Some((cell, width, _)) = fills.iter().find(|(_, width, metal)| {
                    fits(*width) && clear(row, index, start, *width, metal)
                }) else {
                    // A wire is in the way of every cell that fits
                    // here: the site stays free, and the next is tried
                    done.sites_left += 1;
                    at = start + row.step;
                    continue;
                };
                filled.components.push(Component {
                    name: format!("FILL_{index}_{}", done.cells),
                    cell: cell.to_string(),
                    x: start,
                    y: row.y,
                    orient: row.orient,
                    status: Status::Placed,
                    width: *width,
                    height: row.height,
                    physical_only: true,
                });
                done.cells += 1;
                at = start + width;
            }
            at = at.max(to);
        }
    }
    Ok((filled, done))
}

/// Whether two shapes of a layer are as far apart as its rule asks of
/// shapes of their width that run so far beside each other
fn apart(layer: &Layer, dbu: f64, a: Shape, b: Shape) -> bool {
    let gap_x = (a.0.max(b.0) - a.2.min(b.2)) as f64 / dbu;
    let gap_y = (a.1.max(b.1) - a.3.min(b.3)) as f64 / dbu;
    if gap_x < 0.0 && gap_y < 0.0 {
        return false;
    }
    let narrow = |s: Shape| ((s.2 - s.0).min(s.3 - s.1)) as f64 / dbu;
    let width = narrow(a).max(narrow(b));
    const EPS: f64 = 1e-9;
    if gap_x >= 0.0 && gap_y >= 0.0 {
        // Corner to corner
        gap_x.hypot(gap_y) >= layer.spacing.between(width, 0.0) - EPS
    } else {
        // Side by side: the gap, and how far they run along it
        let (gap, beside) = if gap_x >= 0.0 {
            (gap_x, -gap_y)
        } else {
            (gap_y, -gap_x)
        };
        gap >= layer.spacing.between(width, beside) - EPS
    }
}
