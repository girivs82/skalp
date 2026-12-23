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
//!   hold check, with the cell inputs that data passes on the way, what
//!   each has to spare against its setup checks, and how much delay
//!   there can gain before data through another input of a cell further
//!   on is the earliest (see [`super::timing::HoldShort`]);
//! - delay is added where it makes up all an end is short by. In front
//!   of a single input that is the one nearest the end with enough to
//!   spare against setup: there it is in the way of every path into the
//!   end. Several such inputs on one net can share a row of cells, put
//!   at their middle and driving them all: the net of a register or a
//!   port that many short ends read. Of all these places the one whose
//!   row costs the least area for each end it serves is taken, again
//!   and again, until every end is served;
//! - an end no place can make up for gets what the input with the most
//!   to spare has, and no more: a setup check is never failed to meet a
//!   hold check.
//! - the delay is a row of one kind of cell: of the library's delay
//!   cells ([`CellFunction::DelayBuf`]) and buffers, the kind whose row
//!   takes the least area for the delay wanted, each cell's delay read
//!   from its tables at the load it drives there. A row several inputs
//!   share ends in a cell of any kind that hands them an edge no slower
//!   than they had: its delay is then its cells', not that of a small
//!   cell slowed by a wire and many inputs, and what timing found at
//!   those inputs still holds.
//!
//! One call makes one round of changes and says where the new cells
//! belong; the caller places them, times the design again and calls
//! again while ends are short (see [`super::repair_hold`]): the delay a
//! row really adds is known once it is placed, and the earliest data
//! then takes another path where there is one.

use super::design::{Design, NetPin, Terminals};
use super::lef::Lef;
use super::timing::{HoldPin, TimingReport};
use super::wires::{ExtractionRules, WireModel};
use super::Result;
use crate::collections::{HashMap, HashSet};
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
    /// The area of the cells added, in square database units
    pub area: i64,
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

/// A row of delay cells sized for a place: cells of one kind, each
/// driving the next, and a last cell that drives the place's inputs
#[derive(Clone, Copy)]
struct Row {
    /// The cells before the last
    before: usize,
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

    /// The shortest row of this cell in front of inputs of `load_ff`
    /// together, which `last` drives (a cell of this kind too, or one
    /// better at that load), that delays the earliest edge by `need_ps`,
    /// with no more cells than delay the latest by `allowed_ps` at most.
    /// With `ceiling_ps` the edge `last` hands on is no slower than
    /// that. `None` when not even the last cell alone fits.
    fn row(
        &self,
        last: &Delay,
        slew_ps: f64,
        load_ff: f64,
        need_ps: f64,
        allowed_ps: f64,
        ceiling_ps: Option<f64>,
    ) -> Option<Row> {
        if load_ff > last.limit_ff || self.input_ff > self.limit_ff || last.input_ff > self.limit_ff
        {
            return None;
        }
        let mut best: Option<Row> = None;
        // The cells before the last each drive the next one's input:
        // `through` is the row up to the one that drives the last cell
        let mut through = ((0.0, 0.0), (slew_ps, slew_ps));
        for before in 0..MAX_ROW {
            let (ahead, slew) = if before == 0 {
                through
            } else {
                let (delay, after) = self.stage(through.1, last.input_ff)?;
                ((through.0 .0 + delay.0, through.0 .1 + delay.1), after)
            };
            let (delay, handed) = last.stage(slew, load_ff)?;
            let row = Row {
                before,
                least_ps: ahead.0 + delay.0,
                most_ps: ahead.1 + delay.1,
            };
            if row.most_ps > allowed_ps || row.least_ps <= 0.0 {
                break;
            }
            if ceiling_ps.is_none_or(|ceiling_ps| handed.1 <= ceiling_ps) {
                best = Some(row);
                if row.least_ps >= need_ps {
                    break;
                }
            }
            if before > 0 {
                let (delay, after) = self.stage(through.1, self.input_ff)?;
                through = ((through.0 .0 + delay.0, through.0 .1 + delay.1), after);
            }
        }
        best
    }
}

/// Where delay may be added: in front of one input, or of several
/// inputs of one net together
struct Place<'a> {
    /// The inputs, all on one net
    pins: Vec<&'a HoldPin>,
    /// What the inputs have to spare against setup that this round may
    /// use, in picoseconds: the least of them
    allowed_ps: f64,
    /// What the row's last cell drives: the inputs, and the wire that
    /// joins several, in femtofarads
    load_ff: f64,
    /// The slowest transition the earliest edge has at them
    slew_ps: f64,
    /// Where the row goes: at the input, or the middle of several
    at: (i64, i64),
    /// Whether one cell at least fits in what there is to spare
    usable: bool,
    /// How many inputs from the end it is, at the nearest of its ends
    from_end: usize,
    /// The short ends whose earliest data passes it, each with how much
    /// later delay here can make it ([`HoldPin::gain_ps`])
    ends: Vec<(usize, f64)>,
}

/// One round of hold repair on a placed design: delay cells in front of
/// inputs on the earliest paths of the ends `timing` lists as short
/// ([`TimingReport::hold_short`]). `view` is the netlist as the design
/// was built from it. Of what an input has to spare against setup, the
/// share `trust` is used (1 for all of it): the caller's, lowered when a
/// round as placed took more than it had. The new cells take no more
/// than `room` of the rows' area (in square database units). `rules` are
/// the PDK's extraction rules, if there are any to weigh wires with. The
/// netlist is changed; the design is not (see [`Round::hints`]).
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
    rules: Option<&ExtractionRules>,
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

    let terminals = Terminals::of(design, lef);
    let wires = WireModel::new(design, lef, &terminals, rules)?;
    let capacitance_of = |pin: &HoldPin| -> f64 {
        netlist
            .cells
            .get(pin.component)
            .and_then(|cell| library.get_cell(&cell.cell_type))
            .and_then(|entry| entry.drive.as_ref())
            .and_then(|drive| drive.pin_capacitance_ff.get(&pin.pin))
            .copied()
            .unwrap_or(0.0)
    };
    let position_of = |pin: &HoldPin| -> (i64, i64) {
        terminals.nets[pin.net]
            .iter()
            .zip(&design.nets[pin.net].pins)
            .find(|(_, on)| {
                matches!(on, NetPin::Cell { component, pin: name }
                    if *component == pin.component && *name == pin.pin)
            })
            .map(|(terminal, _)| terminals.position(design, terminal))
            .unwrap_or_else(|| {
                let c = &design.components[pin.component];
                (c.x, c.y)
            })
    };
    // The best row for a place: the one that makes up the most of what
    // is needed, then the one of the least area. In front of a single
    // input the row is of one kind of cell. A row several inputs share
    // drives a net of its own, so its last cell is chosen for that: any
    // kind that hands the inputs an edge no slower than the one they
    // have now (`slew_ps`), or than the sharpest any kind can at that
    // load. What timing says of those inputs, their room against setup
    // and how much delay helps their ends, was worked out with that
    // edge, and the row's delay then comes from its cells and not from
    // a cell slowed by its load.
    let area_of = |(kind, last, row): &(usize, usize, Row)| {
        delays[*kind].area * row.before as f64 + delays[*last].area
    };
    let row_for = |slew_ps: f64, load_ff: f64, need_ps: f64, allowed_ps: f64, shared: bool| {
        let ceiling_ps = shared.then(|| {
            delays
                .iter()
                .filter(|last| load_ff <= last.limit_ff)
                .filter_map(|last| Some(last.stage((slew_ps, slew_ps), load_ff)?.1 .1))
                .fold(f64::INFINITY, f64::min)
                .max(slew_ps)
        });
        delays
            .iter()
            .enumerate()
            .flat_map(|(kind, delay)| {
                delays
                    .iter()
                    .enumerate()
                    .filter(move |(last, _)| shared || *last == kind)
                    .filter_map(move |(last, driver)| {
                        let row =
                            delay.row(driver, slew_ps, load_ff, need_ps, allowed_ps, ceiling_ps)?;
                        // One cell alone is a row of its own kind
                        (row.before > 0 || last == kind).then_some((kind, last, row))
                    })
            })
            .min_by(|a, b| {
                let made = |row: &Row| row.least_ps.min(need_ps);
                made(&b.2)
                    .total_cmp(&made(&a.2))
                    .then(area_of(a).total_cmp(&area_of(b)))
                    .then(a.2.before.cmp(&b.2.before))
                    .then((a.0, a.1).cmp(&(b.0, b.1)))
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
                    let load_ff = capacitance_of(pin);
                    places.push(Place {
                        pins: vec![pin],
                        allowed_ps,
                        load_ff,
                        slew_ps: pin.slew_ps,
                        at: position_of(pin),
                        // A single cell, however little is needed
                        usable: row_for(pin.slew_ps, load_ff, 0.0, allowed_ps, false).is_some(),
                        from_end,
                        ends: Vec::new(),
                    });
                    places.len() - 1
                });
            let place = &mut places[index];
            place.from_end = place.from_end.min(from_end);
            if !place.ends.iter().any(|(other, _)| *other == end) {
                place.ends.push((end, pin.gain_ps));
            }
        }
    }
    // Several of those inputs on one net can share a row, which then
    // drives them all from their middle: the two with the most to spare
    // against setup, those and the next, and so on (a row may delay no
    // more than the least of its inputs has to spare)
    let mut on_net: HashMap<usize, Vec<usize>> = HashMap::default();
    for (index, place) in places.iter().enumerate() {
        on_net.entry(place.pins[0].net).or_default().push(index);
    }
    let mut shared: Vec<(usize, Vec<usize>)> = on_net
        .into_iter()
        .filter(|(_, members)| members.len() > 1)
        .collect();
    shared.sort();
    for (net, mut members) in shared {
        members.sort_by(|&a, &b| {
            places[b]
                .allowed_ps
                .total_cmp(&places[a].allowed_ps)
                .then(a.cmp(&b))
        });
        // The net's wire as placed: no neighbour of what replaces it
        let all: Vec<(i64, i64)> = terminals.nets[net]
            .iter()
            .map(|t| terminals.position(design, t))
            .collect();
        let own = wires.footprint(&all);
        for count in 2..=members.len() {
            let group = &members[..count];
            let pins: Vec<&HoldPin> = group.iter().map(|&m| places[m].pins[0]).collect();
            let points: Vec<(i64, i64)> = group.iter().map(|&m| places[m].at).collect();
            let n = points.len() as i64;
            let at = (
                points.iter().map(|p| p.0).sum::<i64>() / n,
                points.iter().map(|p| p.1).sum::<i64>() / n,
            );
            let mut joined = vec![at];
            joined.extend(&points);
            let load_ff = group.iter().map(|&m| places[m].load_ff).sum::<f64>()
                + wires.estimate(&joined, Some(&own)).capacitance_ff;
            let allowed_ps = places[group[count - 1]].allowed_ps;
            let slew_ps = pins.iter().map(|pin| pin.slew_ps).fold(0.0, f64::max);
            let mut ends: Vec<(usize, f64)> = Vec::new();
            for &m in group {
                for &(end, gain_ps) in &places[m].ends {
                    if !ends.iter().any(|(other, _)| *other == end) {
                        ends.push((end, gain_ps));
                    }
                }
            }
            places.push(Place {
                pins,
                allowed_ps,
                load_ff,
                slew_ps,
                at,
                usable: row_for(slew_ps, load_ff, 0.0, allowed_ps, true).is_some(),
                from_end: group.iter().map(|&m| places[m].from_end).min().unwrap_or(0),
                ends,
            });
        }
    }

    // The places to add delay at. In front of a single input, the one on
    // an end's path that is nearest the end with enough to spare: there
    // the delay is in the way of every path into the end, not of the
    // earliest alone. A row several inputs share competes with those:
    // again and again the place is taken whose row costs the least area
    // for each end it serves that is not served yet. An input gets one
    // row a round.
    let short_ps = |end: usize| timing.hold_short[end].short_ps;
    // Whether delay at a place can make up all an end is short by: the
    // place has that much to spare against setup, and no other way into
    // the end is earlier than that
    let reaches = |place: &Place, end: usize| {
        let gain_ps = place
            .ends
            .iter()
            .find(|(other, _)| *other == end)
            .map_or(0.0, |(_, gain_ps)| *gain_ps);
        short_ps(end) <= place.allowed_ps.min(gain_ps)
    };
    let within = |place: &Place, end: usize| {
        place
            .ends
            .iter()
            .find(|(other, _)| *other == end)
            .map_or(0.0, |(_, gain_ps)| place.allowed_ps.min(*gain_ps))
    };
    let singles = place_of.len();
    let mut served = vec![false; timing.hold_short.len()];
    let mut taken: std::collections::HashSet<(usize, &str)> = Default::default();
    let mut chosen: Vec<(usize, f64)> = Vec::new();
    // Per place: the area of its row for the delay last asked of it
    let mut priced: Vec<Option<(f64, Option<f64>)>> = vec![None; places.len()];
    loop {
        let free = |place: &Place| {
            place.usable
                && place
                    .pins
                    .iter()
                    .all(|pin| !taken.contains(&(pin.component, pin.pin.as_str())))
        };
        let mut own = vec![false; singles];
        for (end, short) in timing.hold_short.iter().enumerate() {
            if served[end] {
                continue;
            }
            let nearest = short
                .pins
                .iter()
                .rev()
                .filter_map(|pin| place_of.get(&(pin.component, pin.pin.as_str())).copied())
                .find(|&index| free(&places[index]) && reaches(&places[index], end));
            if let Some(index) = nearest {
                own[index] = true;
            }
        }
        let mut best: Option<(usize, usize, f64, f64)> = None;
        for (index, place) in places.iter().enumerate() {
            if (index < singles && !own[index]) || !free(place) {
                continue;
            }
            let mut serves = 0;
            let mut need_ps = 0.0_f64;
            for &(end, _) in &place.ends {
                if !served[end] && reaches(place, end) {
                    serves += 1;
                    need_ps = need_ps.max(short_ps(end));
                }
            }
            if serves == 0 {
                continue;
            }
            let area = match priced[index] {
                Some((for_ps, area)) if for_ps == need_ps => area,
                _ => {
                    let area = row_for(
                        place.slew_ps,
                        place.load_ff,
                        need_ps,
                        place.allowed_ps,
                        place.pins.len() > 1,
                    )
                    .as_ref()
                    .map(area_of);
                    priced[index] = Some((need_ps, area));
                    area
                }
            };
            let Some(area) = area else {
                continue;
            };
            let key = |index: usize| {
                let place = &places[index];
                (
                    place.from_end,
                    place.pins[0].component,
                    place.pins[0].pin.as_str(),
                    place.pins.len(),
                )
            };
            let better = best.is_none_or(|(other, others, _, other_area)| {
                (area / serves as f64)
                    .total_cmp(&(other_area / others as f64))
                    .then(others.cmp(&serves))
                    .then(key(index).cmp(&key(other)))
                    .is_lt()
            });
            if better {
                best = Some((index, serves, need_ps, area));
            }
        }
        let Some((index, _, need_ps, _)) = best else {
            break;
        };
        let place = &places[index];
        for &(end, _) in &place.ends {
            if !served[end] && reaches(place, end) {
                served[end] = true;
            }
        }
        for pin in &place.pins {
            taken.insert((pin.component, pin.pin.as_str()));
        }
        chosen.push((index, need_ps));
    }
    // What is left has no input with enough to spare: the one with the
    // most takes what it has
    // An end short at several corners is in the list once for each, and
    // is one end stuck
    let mut stuck: HashSet<&str> = HashSet::default();
    for (end, short) in timing.hold_short.iter().enumerate() {
        if served[end] {
            continue;
        }
        let on_path = || {
            short
                .pins
                .iter()
                .filter_map(|pin| place_of.get(&(pin.component, pin.pin.as_str())).copied())
                .filter(|&index| places[index].usable)
        };
        // An input that already gets a row this round waits for the next
        let most = on_path()
            .filter(|&index| {
                let pin = places[index].pins[0];
                chosen.iter().any(|(at, _)| *at == index)
                    || !taken.contains(&(pin.component, pin.pin.as_str()))
            })
            .max_by(|&a, &b| {
                within(&places[a], end)
                    .total_cmp(&within(&places[b], end))
                    .then(places[b].from_end.cmp(&places[a].from_end))
            });
        match most {
            Some(index) => {
                // No more than helps this end
                let need_ps = short.short_ps.min(within(&places[index], end));
                if let Some(entry) = chosen.iter_mut().find(|(at, _)| *at == index) {
                    entry.1 = entry.1.max(need_ps);
                } else {
                    let pin = places[index].pins[0];
                    taken.insert((pin.component, pin.pin.as_str()));
                    chosen.push((index, need_ps));
                }
            }
            None if on_path().next().is_none() => {
                stuck.insert(short.end.as_str());
            }
            None => {}
        }
    }
    round.stuck = stuck.len();

    // Where room is short the ends that are short by the most come first
    chosen.sort_by(|a, b| b.1.total_cmp(&a.1));

    // Size the rows, then make them: each from the net through its
    // cells to the inputs it is in front of
    enum Reads {
        Input(usize),
        Reset,
    }
    /// A row to make: its place, its kind of cell, the kind of its last
    /// cell, its size, and the inputs it goes in front of
    struct Planned {
        place: usize,
        delay: usize,
        last: usize,
        row: Row,
        reads: Vec<(usize, Reads)>,
    }
    let planned: Vec<Planned> = chosen
        .into_iter()
        .filter_map(|(index, need_ps)| {
            let place = &places[index];
            let (delay, last, row) = row_for(
                place.slew_ps,
                place.load_ff,
                need_ps,
                place.allowed_ps,
                place.pins.len() > 1,
            )?;
            let source = view.net_ids[place.pins[0].net];
            let reads: Vec<(usize, Reads)> = place
                .pins
                .iter()
                .filter_map(|pin| {
                    let cell = netlist.cells.get(pin.component)?;
                    let reader = library.get_cell(&cell.cell_type)?;
                    let reads = match reader.inputs.iter().position(|p| *p == pin.pin) {
                        Some(slot) if cell.inputs.get(slot) == Some(&source) => Reads::Input(slot),
                        None if reader.pins.as_ref().and_then(|p| p.reset.as_deref())
                            == Some(pin.pin.as_str())
                            && cell.reset == Some(source) =>
                        {
                            Reads::Reset
                        }
                        _ => return None,
                    };
                    Some((pin.component, reads))
                })
                .collect();
            (!reads.is_empty()).then_some(Planned {
                place: index,
                delay,
                last,
                row,
                reads,
            })
        })
        .collect();
    let library_name = netlist.library_name.clone();
    let mut names: std::collections::HashSet<String> =
        netlist.nets.iter().map(|n| n.name.clone()).collect();
    let mut room = room;
    for Planned {
        place: index,
        delay,
        last,
        row,
        reads,
    } in planned
    {
        let place = &places[index];
        let source = view.net_ids[place.pins[0].net];
        let base = netlist.nets[source.0 as usize].name.clone();
        let size_of = |kind: usize| {
            let lef_cell = &lef.macros[delays[kind].entry.physical_name()];
            (
                design.to_dbu(lef_cell.width),
                design.to_dbu(lef_cell.height),
            )
        };
        // The last cell, and before it as many of the row's cells as
        // there is room for
        let (w, h) = size_of(delay);
        let (last_w, last_h) = size_of(last);
        if room < last_w * last_h {
            round.crowded += 1;
            continue;
        }
        room -= last_w * last_h;
        round.area += last_w * last_h;
        let fit = (room / (w * h).max(1)).clamp(0, row.before as i64) as usize;
        if fit < row.before {
            round.crowded += 1;
        }
        room -= fit as i64 * w * h;
        round.area += fit as i64 * w * h;
        let mut net = source;
        let mut k = 0;
        for kind in std::iter::repeat_n(delay, fit).chain([last]) {
            let entry = delays[kind].entry;
            let (w, h) = size_of(kind);
            let at = (place.at.0 - w / 2, place.at.1 - h / 2);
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
        for (component, reads) in reads {
            let cell = &mut netlist.cells[component];
            match reads {
                Reads::Input(slot) => cell.inputs[slot] = net,
                Reads::Reset => cell.reset = Some(net),
            }
        }
    }
    if !round.added.is_empty() {
        netlist.rebuild_net_connectivity();
    }
    Ok(round)
}
