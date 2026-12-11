//! Repairing data that comes too early
//!
//! A flip-flop reads its input at a clock edge and needs it steady for a
//! while after (its hold time). Data launched by the same edge at another
//! flip-flop must therefore not be there sooner than that, and it is where
//! the path between the two is short and the reading flip-flop's clock
//! comes later than the launching one's: a difference the clock trees
//! leave. Unlike a path that is too slow, one that is too fast fails at
//! any clock period, so it is repaired by adding delay:
//!
//! - timing analysis lists every end whose earliest data is short of its
//!   hold check, with the cell inputs that data passes on the way, and
//!   what each has to spare against its setup checks (see
//!   [`super::timing::HoldShort`]);
//! - delay is added in front of one of those inputs, where it is in the
//!   way of that data and of nothing that cannot wait. An input many
//!   short ends share is taken first, so that one row of cells serves
//!   them all; among equals the one nearest the end, which slows the
//!   fewest other paths. An input with less to spare against setup than
//!   its ends are short is only used when no other will do, and then for
//!   no more delay than it has to spare: a setup check is never failed
//!   to meet a hold check.
//! - the delay is a row of one kind of cell: of the library's delay
//!   cells ([`CellFunction::DelayBuf`]) and buffers, the kind whose row
//!   takes the least area for the delay wanted, each cell's delay read
//!   from its tables at the load it drives there.
//!
//! One call makes one round of changes and says where the new cells
//! belong; the caller places them, times the design again and calls
//! again while ends are short (see [`super::repair_hold`]): the delay a
//! row really adds is known once it is placed, and the earliest data
//! then takes another path where there is one.

use super::design::Design;
use super::lef::Lef;
use super::timing::{HoldPin, TimingReport};
use super::Result;
use crate::collections::HashMap;
use skalp_lir::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
use skalp_lir::pdk_netlist::{instance_name, PhysicalNetlist};
use skalp_lir::tech_library::{CellFunction, DelayArc, LibraryCell, TechLibrary};

/// The most cells one round puts in a row: a row is sized on delays
/// estimated before its cells have places, and the next round adds what
/// is still missing
const MAX_ROW: usize = 16;

/// What hold repair aims for
#[derive(Debug, Clone, Copy, Default)]
pub struct HoldOptions {
    /// How much later than its hold check asks the earliest data must
    /// come, in picoseconds: room for what the wires differ by once
    /// routed
    pub margin_ps: f64,
    /// The slowest transition a cell's output may have, in picoseconds
    /// (the target the loads are repaired to); the library's own load
    /// limits alone without it
    pub max_slew_ps: Option<f64>,
}

/// What hold repair did, over all its rounds
#[derive(Debug, Clone, Default, PartialEq)]
pub struct HoldReport {
    /// The margin repaired to, in picoseconds
    pub margin_ps: f64,
    /// Ends short of their hold check (with the margin) before anything
    /// was changed, and the worst hold slack then, in picoseconds
    pub short: usize,
    pub worst_before_ps: Option<f64>,
    /// The cells added, by kind, the most used first
    pub cells: Vec<(String, usize)>,
    /// Rounds that added cells
    pub rounds: usize,
    /// Ends still short at the end, the worst first
    pub unrepaired: Vec<String>,
    /// How many of those have no input on their earliest path with
    /// anything to spare against setup
    pub held_by_setup: usize,
    /// Whether ends are still short because the rows have no room for
    /// more delay cells
    pub no_room: bool,
}

impl HoldReport {
    /// All cells added
    pub fn added(&self) -> usize {
        self.cells.iter().map(|(_, count)| count).sum()
    }
}

/// One round's changes
#[derive(Debug, Default)]
pub struct Round {
    /// The kind of each cell added
    pub added: Vec<String>,
    /// Short ends with nowhere to add delay: no cell input on the
    /// earliest path, or none with anything to spare against setup
    pub stuck: usize,
    /// Rows of cells cut short or left out for want of room
    pub crowded: usize,
    /// Where each new cell belongs: instance name to the lower left
    /// corner wanted, in database units
    pub hints: HashMap<String, (i64, i64)>,
}

/// A cell delay can be added with
struct Delay<'a> {
    entry: &'a LibraryCell,
    arc: &'a DelayArc,
    area: f64,
    /// What its input loads the net before it with, in femtofarads
    input_ff: f64,
    /// The most it drives, in femtofarads
    limit_ff: f64,
}

/// A row of delay cells sized for one input
#[derive(Clone, Copy)]
struct Row {
    cells: usize,
    /// The least and the most the row delays an edge, in picoseconds
    least_ps: f64,
    most_ps: f64,
}

impl Delay<'_> {
    /// The least and the most the cell delays an edge that comes with
    /// transition `slew` (least, most) into `load_ff`, and the edge's
    /// transition after it
    fn stage(&self, slew: (f64, f64), load_ff: f64) -> Option<((f64, f64), (f64, f64))> {
        let both = |rise: &Option<skalp_lir::tech_library::LookupTable>,
                    fall: &Option<skalp_lir::tech_library::LookupTable>,
                    slew: f64| {
            let values: Vec<f64> = [rise, fall]
                .into_iter()
                .flatten()
                .map(|table| table.at(slew, load_ff))
                .collect();
            (!values.is_empty()).then(|| {
                (
                    values.iter().copied().fold(f64::INFINITY, f64::min),
                    values.iter().copied().fold(f64::NEG_INFINITY, f64::max),
                )
            })
        };
        let early = both(&self.arc.cell_rise, &self.arc.cell_fall, slew.0)?;
        let late = both(&self.arc.cell_rise, &self.arc.cell_fall, slew.1)?;
        let after_early =
            both(&self.arc.rise_transition, &self.arc.fall_transition, slew.0).unwrap_or(slew);
        let after_late =
            both(&self.arc.rise_transition, &self.arc.fall_transition, slew.1).unwrap_or(slew);
        Some(((early.0, late.1), (after_early.0, after_late.1)))
    }

    /// The shortest row of this cell in front of a pin of `load_ff` that
    /// delays the earliest edge by `need_ps`, with no more cells than
    /// delay the latest by `allowed_ps` at most. `None` when not even one
    /// cell fits.
    fn row(&self, slew_ps: f64, load_ff: f64, need_ps: f64, allowed_ps: f64) -> Option<Row> {
        if load_ff > self.limit_ff || self.input_ff > self.limit_ff {
            return None;
        }
        let mut best: Option<Row> = None;
        // The cells before the last each drive the next one's input
        let (mut before, mut slew) = ((0.0, 0.0), (slew_ps, slew_ps));
        for cells in 1..=MAX_ROW {
            let (last, _) = self.stage(slew, load_ff)?;
            let row = Row {
                cells,
                least_ps: before.0 + last.0,
                most_ps: before.1 + last.1,
            };
            if row.most_ps > allowed_ps || row.least_ps <= 0.0 {
                break;
            }
            best = Some(row);
            if row.least_ps >= need_ps {
                break;
            }
            let (delay, after) = self.stage(slew, self.input_ff)?;
            before = (before.0 + delay.0, before.1 + delay.1);
            slew = after;
        }
        best
    }
}

/// A cell input delay may be added in front of
struct Place<'a> {
    pin: &'a HoldPin,
    /// What the input has to spare against setup that this round may
    /// use, in picoseconds
    allowed_ps: f64,
    /// Whether one cell at least fits in that
    usable: bool,
    /// How many inputs from the end it is, at the nearest of its ends
    from_end: usize,
    /// The short ends whose earliest data passes it
    ends: Vec<usize>,
}

/// One round of hold repair on a placed design: delay cells in front of
/// inputs on the earliest paths of the ends `timing` lists as short
/// ([`TimingReport::hold_short`]). `view` is the netlist as the design
/// was built from it. Of what an input has to spare against setup, the
/// share `trust` is used (1 for all of it): the caller's, lowered when a
/// round as placed took more than it had. The new cells take no more
/// than `room` of the rows' area (in square database units). The netlist
/// is changed; the design is not (see [`Round::hints`]).
#[allow(clippy::too_many_arguments)]
pub fn repair_round(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    timing: &TimingReport,
    max_slew_ps: Option<f64>,
    trust: f64,
    room: i64,
) -> Result<Round> {
    let mut round = Round::default();
    let site = design.rows.first().map(|r| r.site.as_str());
    let mut delays: Vec<Delay> = [CellFunction::DelayBuf, CellFunction::Buf]
        .iter()
        .flat_map(|function| library.find_cells_by_function(function))
        .filter(|entry| entry.inputs.len() == 1 && entry.outputs.len() == 1)
        .filter(|entry| {
            lef.macros
                .get(entry.physical_name())
                .is_some_and(|m| m.site.as_deref() == site)
        })
        .filter_map(|entry| {
            let arc = entry.tables.as_ref()?.delays.iter().find(|arc| {
                arc.clock_rising.is_none()
                    && arc.from == entry.inputs[0]
                    && arc.to == entry.outputs[0]
            })?;
            let drive = entry.drive.as_ref()?;
            Some(Delay {
                entry,
                arc,
                area: entry.area?,
                input_ff: drive
                    .pin_capacitance_ff
                    .get(&entry.inputs[0])
                    .copied()
                    .unwrap_or(0.0),
                limit_ff: match max_slew_ps {
                    Some(slew_ps) => drive.load_limit_ff(slew_ps),
                    None => drive.max_capacitance_ff.unwrap_or(f64::INFINITY),
                },
            })
        })
        .collect();
    delays.sort_by(|a, b| a.entry.name.cmp(&b.entry.name));

    let load_of = |pin: &HoldPin| -> f64 {
        netlist
            .cells
            .get(pin.component)
            .and_then(|cell| library.get_cell(&cell.cell_type))
            .and_then(|entry| entry.drive.as_ref())
            .and_then(|drive| drive.pin_capacitance_ff.get(&pin.pin))
            .copied()
            .unwrap_or(0.0)
    };
    // The best row for an input: the one that makes up the most of what
    // is needed, then the one of the least area
    let row_for = |pin: &HoldPin, need_ps: f64, allowed_ps: f64| -> Option<(usize, Row)> {
        let load_ff = load_of(pin);
        delays
            .iter()
            .enumerate()
            .filter_map(|(index, delay)| {
                Some((index, delay.row(pin.slew_ps, load_ff, need_ps, allowed_ps)?))
            })
            .min_by(|a, b| {
                let made = |row: &Row| row.least_ps.min(need_ps);
                let area = |(index, row): &(usize, Row)| delays[*index].area * row.cells as f64;
                made(&b.1)
                    .total_cmp(&made(&a.1))
                    .then(area(a).total_cmp(&area(b)))
                    .then(a.1.cells.cmp(&b.1.cells))
                    .then(a.0.cmp(&b.0))
            })
    };

    // Every input delay could go in front of, with the short ends behind
    // it. A clock net takes no delay cell: the trees are the clocks'.
    let mut places: Vec<Place> = Vec::new();
    let mut place_of: HashMap<(usize, &str), usize> = HashMap::default();
    for (end, short) in timing.hold_short.iter().enumerate() {
        for (position, pin) in short.pins.iter().enumerate() {
            if design.nets.get(pin.net).is_none_or(|net| net.is_clock) {
                continue;
            }
            let from_end = short.pins.len() - 1 - position;
            let index = *place_of
                .entry((pin.component, pin.pin.as_str()))
                .or_insert_with(|| {
                    let allowed_ps = pin.setup_slack_ps * trust;
                    places.push(Place {
                        pin,
                        allowed_ps,
                        // A single cell, however little is needed
                        usable: row_for(pin, 0.0, allowed_ps).is_some(),
                        from_end,
                        ends: Vec::new(),
                    });
                    places.len() - 1
                });
            let place = &mut places[index];
            place.from_end = place.from_end.min(from_end);
            if !place.ends.contains(&end) {
                place.ends.push(end);
            }
        }
    }

    // The inputs to add delay at: again and again the one that serves
    // the most ends not yet served, with enough to spare for each
    let short_ps = |end: usize| timing.hold_short[end].short_ps;
    let mut served = vec![false; timing.hold_short.len()];
    let mut chosen: Vec<(usize, f64)> = Vec::new();
    loop {
        let best = places
            .iter()
            .enumerate()
            .filter(|(_, place)| place.usable)
            .map(|(index, place)| {
                let serves = place
                    .ends
                    .iter()
                    .filter(|&&end| !served[end] && short_ps(end) <= place.allowed_ps)
                    .count();
                (index, serves)
            })
            .filter(|(_, serves)| *serves > 0)
            .min_by(|a, b| {
                let key = |index: usize| {
                    let place = &places[index];
                    (place.from_end, place.pin.component, place.pin.pin.as_str())
                };
                b.1.cmp(&a.1).then(key(a.0).cmp(&key(b.0)))
            });
        let Some((index, _)) = best else {
            break;
        };
        let place = &places[index];
        let mut need_ps = 0.0_f64;
        for &end in &place.ends {
            if !served[end] && short_ps(end) <= place.allowed_ps {
                served[end] = true;
                need_ps = need_ps.max(short_ps(end));
            }
        }
        chosen.push((index, need_ps));
    }
    // What is left has no input with enough to spare: the one with the
    // most takes what it has
    for (end, short) in timing.hold_short.iter().enumerate() {
        if served[end] {
            continue;
        }
        let most = short
            .pins
            .iter()
            .filter_map(|pin| place_of.get(&(pin.component, pin.pin.as_str())).copied())
            .filter(|&index| places[index].usable)
            .max_by(|&a, &b| {
                places[a]
                    .allowed_ps
                    .total_cmp(&places[b].allowed_ps)
                    .then(places[b].from_end.cmp(&places[a].from_end))
            });
        match most {
            Some(index) => {
                if let Some(entry) = chosen.iter_mut().find(|(at, _)| *at == index) {
                    entry.1 = entry.1.max(short.short_ps);
                } else {
                    chosen.push((index, short.short_ps));
                }
            }
            None => round.stuck += 1,
        }
    }

    // Size the rows, then make them: each from the pin's net through
    // its cells to the pin
    enum Reads {
        Input(usize),
        Reset,
    }
    let planned: Vec<(usize, usize, Row, Reads)> = chosen
        .into_iter()
        .filter_map(|(index, need_ps)| {
            let place = &places[index];
            let (delay, row) = row_for(place.pin, need_ps, place.allowed_ps)?;
            let source = view.net_ids[place.pin.net];
            let cell = netlist.cells.get(place.pin.component)?;
            let reader = library.get_cell(&cell.cell_type)?;
            let reads = match reader.inputs.iter().position(|p| *p == place.pin.pin) {
                Some(slot) if cell.inputs.get(slot) == Some(&source) => Reads::Input(slot),
                None if reader.pins.as_ref().and_then(|p| p.reset.as_deref())
                    == Some(place.pin.pin.as_str())
                    && cell.reset == Some(source) =>
                {
                    Reads::Reset
                }
                _ => return None,
            };
            Some((index, delay, row, reads))
        })
        .collect();
    let library_name = netlist.library_name.clone();
    let mut names: std::collections::HashSet<String> =
        netlist.nets.iter().map(|n| n.name.clone()).collect();
    let mut room = room;
    for (index, delay, row, reads) in planned {
        let place = &places[index];
        let entry = delays[delay].entry;
        let source = view.net_ids[place.pin.net];
        let base = netlist.nets[source.0 as usize].name.clone();
        let lef_cell = &lef.macros[entry.physical_name()];
        let (w, h) = (
            design.to_dbu(lef_cell.width),
            design.to_dbu(lef_cell.height),
        );
        // As many of the row's cells as there is room for
        let fit = (room / (w * h).max(1)).clamp(0, row.cells as i64) as usize;
        if fit < row.cells {
            round.crowded += 1;
        }
        if fit == 0 {
            continue;
        }
        room -= fit as i64 * w * h;
        // Beside the cell whose input they delay
        let reader = &design.components[place.pin.component];
        let reader_size = lef.macros.get(&reader.cell).map_or((0, 0), |m| {
            (design.to_dbu(m.width), design.to_dbu(m.height))
        });
        let at = (
            reader.x + reader_size.0 / 2 - w / 2,
            reader.y + reader_size.1 / 2 - h / 2,
        );
        let mut net = source;
        let mut k = 0;
        for _ in 0..fit {
            let name = loop {
                let name = format!("{base}_hold{k}");
                k += 1;
                if names.insert(name.clone()) {
                    break name;
                }
            };
            let output = netlist.add_net(GateNet::new(GateNetId(0), name.clone()));
            let mut cell = Cell::new_comb(
                CellId(0),
                entry.name.clone(),
                library_name.clone(),
                entry.fit,
                format!("{name}.driver"),
                vec![net],
                vec![output],
            );
            // A delay cell is a buffer to everything that reads the
            // netlist
            cell.function = Some(CellFunction::Buf);
            let id = netlist.add_cell(cell);
            round
                .hints
                .insert(instance_name(&netlist.cells[id.0 as usize]), at);
            round.added.push(entry.name.clone());
            net = output;
        }
        let cell = &mut netlist.cells[place.pin.component];
        match reads {
            Reads::Input(slot) => cell.inputs[slot] = net,
            Reads::Reset => cell.reset = Some(net),
        }
    }
    if !round.added.is_empty() {
        netlist.rebuild_net_connectivity();
    }
    Ok(round)
}
