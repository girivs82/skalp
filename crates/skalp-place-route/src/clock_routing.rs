//! Route clock nets on a device's dedicated clock network.
//!
//! Each clock pin is reached by a breadth-first search upstream through the
//! dedicated clock wires, never through the general fabric, so clocks arrive
//! with low skew and leave the general routing to data. Clock wires are claimed
//! here, before general routing, so data nets cannot be routed through them.
//! Which wires count as general comes from
//! [`Device::is_general_routing_wire`].
//!
//! A source with no dedicated path of its own (an input pad that is not wired
//! to the clock network, say) enters the network through the nearest point
//! the fabric can drive: a short path on general wires takes the clock there,
//! and the dedicated wires take it to every sink, so the sinks still see a
//! low-skew clock.

use crate::collections::{HashMap, HashMapExt, HashSet};
use crate::device::{is_clock_pin, CellPin, Device, PipId, WireId};
use crate::error::{PlaceRouteError, Result};
use crate::placer::PlacementResult;
use crate::router::Route;
use skalp_lir::gate_netlist::{GateNetId, GateNetlist};
use std::collections::VecDeque;

/// Clock nets routed on dedicated wires.
#[derive(Debug, Default)]
pub struct ClockRouting {
    /// One route per clock net
    pub routes: Vec<Route>,
    /// Every wire the routes use
    pub claimed: HashSet<WireId>,
    /// Clock nets left to general routing: their source has no dedicated path
    pub general: HashSet<GateNetId>,
    /// Inputs other than clock pins that a clock net reaches on its dedicated
    /// tree (a PLL's reference clock, say), as (cell, router pin)
    pub dedicated_inputs: HashSet<(skalp_lir::gate_netlist::CellId, usize)>,
}

fn clock_pin_wire<D: Device + ?Sized>(
    device: &D,
    placement: &PlacementResult,
    cell: skalp_lir::gate_netlist::CellId,
    pin: CellPin,
) -> Option<WireId> {
    let loc = placement.placements.get(&cell)?;
    device.bel_pin_wire(loc.tile_x, loc.tile_y, loc.bel_index, pin)
}

/// The dedicated wires a clock must come down one of to reach clock pin
/// wire `pin`: the lowest choice of wires above the pin, each followed up
/// to where it has a choice of drivers itself (sorted; empty when no
/// dedicated wire drives the pin).
///
/// Clock pins with the same lines share them, and each line carries one
/// clock: no more clocks than there are lines can be used among those pins,
/// wherever the clocks enter the network. (On a Nexus device the pins of a
/// stretch of a row, some 24 tiles, share 8 lines.)
pub fn clock_pin_lines<D: Device + ?Sized>(device: &D, pin: WireId) -> Vec<WireId> {
    let drivers = |wire: WireId| -> Vec<WireId> {
        let mut from: Vec<WireId> = device
            .wire_pips(wire)
            .into_iter()
            .filter_map(|pip| device.pip(pip))
            .map(|pip| pip.src_wire)
            .filter(|&w| !device.is_general_routing_wire(w))
            .collect();
        from.sort_unstable_by_key(|w| w.0);
        from.dedup();
        from
    };
    // (No clock network is deeper than this: a guard against a loop)
    const MAX_DEPTH: usize = 64;
    let top = |mut wire: WireId| -> (WireId, Vec<WireId>) {
        for _ in 0..MAX_DEPTH {
            let from = drivers(wire);
            match from[..] {
                [only] => wire = only,
                _ => return (wire, from),
            }
        }
        (wire, Vec::new())
    };
    let (_, choice) = top(pin);
    let mut lines: Vec<WireId> = choice.into_iter().map(|line| top(line).0).collect();
    lines.sort_unstable_by_key(|w| w.0);
    lines.dedup();
    lines
}

/// Every wire `source` reaches on dedicated wires (never entering the general
/// fabric or a wire another clock net holds), each with the PIP that first
/// reached it in a breadth-first search: following those PIPs back from any
/// reached wire gives a shortest path, and together the paths form a tree.
///
/// One search serves every sink of the net. Searching upstream from each sink
/// to the tree built so far explored a large part of the clock network per
/// sink, which on a design with 12,800 flip-flops took over a minute.
fn reach_from<D: Device + ?Sized>(
    device: &D,
    source: WireId,
    other_nets: &HashMap<WireId, GateNetId>,
) -> HashMap<WireId, PipId> {
    let mut reached: HashMap<WireId, PipId> = HashMap::new();
    let mut seen: HashSet<WireId> = HashSet::from_iter([source]);
    let mut queue = VecDeque::from([source]);
    while let Some(wire) = queue.pop_front() {
        for &pip_id in device.wire_src_pips(wire) {
            let Some(pip) = device.pip(pip_id) else {
                continue;
            };
            if device.is_general_routing_wire(pip.dst_wire)
                || other_nets.contains_key(&pip.dst_wire)
                || !seen.insert(pip.dst_wire)
            {
                continue;
            }
            reached.insert(pip.dst_wire, pip_id);
            queue.push_back(pip.dst_wire);
        }
    }
    reached
}

/// The PIPs from the nearest wire of `tree` down to `sink`, in that order,
/// along the search tree `reached`; `None` if the search never reached `sink`.
fn path_to<D: Device + ?Sized>(
    device: &D,
    sink: WireId,
    tree: &HashSet<WireId>,
    reached: &HashMap<WireId, PipId>,
) -> Option<Vec<PipId>> {
    let mut path = Vec::new();
    let mut cursor = sink;
    while !tree.contains(&cursor) {
        let &pip = reached.get(&cursor)?;
        path.push(pip);
        cursor = device.pip(pip)?.src_wire;
    }
    path.reverse();
    Some(path)
}

/// Every dedicated wire some path of dedicated wires leads from to `sink`.
fn reaching<D: Device + ?Sized>(
    device: &D,
    sink: WireId,
    other_nets: &HashMap<WireId, GateNetId>,
) -> HashSet<WireId> {
    let mut seen: HashSet<WireId> = HashSet::from_iter([sink]);
    let mut queue = VecDeque::from([sink]);
    while let Some(wire) = queue.pop_front() {
        for pip_id in device.wire_pips(wire) {
            let Some(pip) = device.pip(pip_id) else {
                continue;
            };
            let src = pip.src_wire;
            if device.is_general_routing_wire(src)
                || other_nets.contains_key(&src)
                || !seen.insert(src)
            {
                continue;
            }
            queue.push_back(src);
        }
    }
    seen
}

/// For every wire a breadth-first search from the wires `from` reaches
/// before it has reached all of `sinks`, the PIP that first reached it: the
/// PIPs back from a sink are a shortest path to it from `from`, and the
/// paths to all the sinks form a tree. The search stays off the wires of
/// `tree` (they have a driver already) and of other nets.
///
/// One search serves every sink. (A search per sink, each from the paths
/// found so far, walked the same fabric once per sink: a clock with a few
/// hundred other inputs took up to 25 s of the 94 s that the 14 clocks of a
/// 74,000-cell design took.) A sink the search did not reach is not in the
/// map.
fn branches_from<D: Device + ?Sized>(
    device: &D,
    from: &[WireId],
    tree: &HashSet<WireId>,
    sinks: &[WireId],
    other_nets: &HashMap<WireId, GateNetId>,
) -> HashMap<WireId, PipId> {
    let mut came_from: HashMap<WireId, PipId> = HashMap::new();
    let mut seen: HashSet<WireId> = tree.clone();
    seen.extend(from.iter().copied());
    let mut wanted: HashSet<WireId> = sinks
        .iter()
        .copied()
        .filter(|sink| !seen.contains(sink))
        .collect();
    let mut queue: VecDeque<WireId> = from.iter().copied().collect();
    while let Some(wire) = queue.pop_front() {
        if wanted.is_empty() || seen.len() > MAX_ENTRY_SEARCH {
            break;
        }
        for &pip_id in device.wire_src_pips(wire) {
            let Some(pip) = device.pip(pip_id) else {
                continue;
            };
            if other_nets.contains_key(&pip.dst_wire) || !seen.insert(pip.dst_wire) {
                continue;
            }
            came_from.insert(pip.dst_wire, pip_id);
            wanted.remove(&pip.dst_wire);
            queue.push_back(pip.dst_wire);
        }
    }
    came_from
}

/// Most wires searched for an entry point.
const MAX_ENTRY_SEARCH: usize = 2_000_000;

/// The ways into the dedicated network that lead to `sink`: the dedicated
/// wires above it (off other nets) that a general wire drives. Empty when
/// nothing in the fabric can reach `sink` any more: on a device whose clock
/// pins take their clock from the network only, the network's entries
/// above `sink` are all held by other clocks.
fn entries_to<D: Device + ?Sized>(
    device: &D,
    sink: WireId,
    other_nets: &HashMap<WireId, GateNetId>,
) -> HashSet<WireId> {
    reaching(device, sink, other_nets)
        .into_iter()
        .filter(|&wire| {
            device.wire_pips(wire).into_iter().any(|pip_id| {
                device.pip(pip_id).is_some_and(|pip| {
                    device.is_general_routing_wire(pip.src_wire)
                        && !other_nets.contains_key(&pip.src_wire)
                })
            })
        })
        .collect()
}

/// A way into the dedicated network: the fabric PIPs from the source to the
/// entry wire, the entry wire, and the dedicated search tree from it
type NetworkEntry = (Vec<PipId>, WireId, HashMap<WireId, PipId>);

/// Why a source with no dedicated path of its own found no way into the
/// network for all of its sinks
#[derive(Debug, PartialEq, Eq)]
enum NoEntry {
    /// No single entry reaches every sink, but each sink has one: general
    /// routing can still reach them
    NoCommonEntry,
    /// The fabric cannot reach this sink at all
    Unreachable(WireId),
}

/// A way into the dedicated network for a source that has none of its own:
/// the PIPs from `source` to an entry wire, fewest hops first, and the
/// dedicated search tree from that entry, which reaches every one of `sinks`.
///
/// Only entries from which every sink can be reached are searched for, so
/// the nearest one the fabric reaches is taken, however many entries other
/// clocks hold. A sink with no free entry above it is reported at once:
/// general routing could not reach it either.
///
/// The nearest entry whose whole route (fabric path and the dedicated paths
/// to every sink) uses only switches the timing data has a delay for wins
/// over a nearer one that does not: a switch with no delay is timed as 0 ps,
/// so every clock edge through it would arrive later on silicon than the
/// analysis says. Only when no entry is fully timed is the nearest taken.
fn enter_network<D: Device + ?Sized>(
    device: &D,
    source: WireId,
    sinks: &[WireId],
    other_nets: &HashMap<WireId, GateNetId>,
    is_untimed: &dyn Fn(PipId) -> bool,
) -> std::result::Result<NetworkEntry, NoEntry> {
    // Wires that reach each sink on their own reach them all together:
    // the paths belong to one net, so they may share wires.
    let mut distinct: Vec<WireId> = sinks.to_vec();
    distinct.sort_unstable_by_key(|w| w.0);
    distinct.dedup();
    let mut common: Option<HashSet<WireId>> = None;
    for &sink in &distinct {
        let entries = entries_to(device, sink, other_nets);
        if entries.is_empty() {
            return Err(NoEntry::Unreachable(sink));
        }
        common = Some(match common {
            None => entries,
            Some(common) => common.intersection(&entries).copied().collect(),
        });
    }
    let common = common.unwrap_or_default();
    if common.is_empty() {
        return Err(NoEntry::NoCommonEntry);
    }

    let mut came_from: HashMap<WireId, PipId> = HashMap::new();
    let mut seen: HashSet<WireId> = HashSet::from_iter([source]);
    let mut queue = VecDeque::from([source]);
    // The nearest entry, kept in case no entry is timed all the way
    let mut nearest: Option<NetworkEntry> = None;
    // Entries not yet looked at: once all have been, the search can stop
    let mut left = common.len();
    while let Some(wire) = queue.pop_front() {
        if wire != source && common.contains(&wire) {
            left -= 1;
            let reached = reach_from(device, wire, other_nets);
            if !sinks.iter().all(|s| *s == wire || reached.contains_key(s)) {
                // Cannot happen: each sink was reached from this wire
                continue;
            }
            let mut path = Vec::new();
            let mut cursor = wire;
            while cursor != source {
                let Some(&pip) = came_from.get(&cursor) else {
                    return Err(NoEntry::NoCommonEntry);
                };
                path.push(pip);
                cursor = device
                    .pip(pip)
                    .map(|p| p.src_wire)
                    .ok_or(NoEntry::NoCommonEntry)?;
            }
            path.reverse();
            let entry = (path, wire, reached);
            if entry_is_timed(device, &entry, sinks, is_untimed) {
                return Ok(entry);
            }
            if nearest.is_none() {
                nearest = Some(entry);
            }
            if left == 0 {
                break;
            }
        }
        if seen.len() > MAX_ENTRY_SEARCH {
            break;
        }
        for &pip_id in device.wire_src_pips(wire) {
            let Some(pip) = device.pip(pip_id) else {
                continue;
            };
            if other_nets.contains_key(&pip.dst_wire) || !seen.insert(pip.dst_wire) {
                continue;
            }
            came_from.insert(pip.dst_wire, pip_id);
            queue.push_back(pip.dst_wire);
        }
    }
    nearest.ok_or(NoEntry::NoCommonEntry)
}

/// Whether every switch of a way into the network (its fabric path, and
/// the dedicated paths from its entry to each of `sinks`) has a delay in
/// the timing data
fn entry_is_timed<D: Device + ?Sized>(
    device: &D,
    (path, entry, reached): &NetworkEntry,
    sinks: &[WireId],
    is_untimed: &dyn Fn(PipId) -> bool,
) -> bool {
    if path.iter().any(|&pip| is_untimed(pip)) {
        return false;
    }
    let mut checked: HashSet<WireId> = HashSet::from_iter([*entry]);
    for &sink in sinks {
        let mut cursor = sink;
        while checked.insert(cursor) {
            let Some(&pip) = reached.get(&cursor) else {
                break;
            };
            if is_untimed(pip) {
                return false;
            }
            let Some(info) = device.pip(pip) else {
                break;
            };
            cursor = info.src_wire;
        }
    }
    true
}

/// Route every clock pin of a design prepared for routing.
///
/// `is_untimed` tells the switches the timing data has no delay for; a clock
/// made in the fabric enters the network where it avoids them, if it can
/// (see [`enter_network`]).
pub fn route_clock_nets<D: Device + ?Sized>(
    device: &D,
    netlist: &GateNetlist,
    placement: &PlacementResult,
    is_untimed: &dyn Fn(PipId) -> bool,
) -> Result<ClockRouting> {
    route_clock_nets_keeping(device, netlist, placement, is_untimed, &|_| None)
}

/// A clock net's routing from an earlier run, for
/// [`route_clock_nets_keeping`]
#[derive(Debug, Clone)]
pub struct KeptClockNet {
    /// Its route on the clock network; `None` when it was left to general
    /// routing
    pub route: Option<Route>,
    /// The inputs other than clock pins that the route reaches
    pub dedicated_inputs: Vec<(skalp_lir::gate_netlist::CellId, usize)>,
    /// Whether the net's inputs other than clock pins have changed since
    /// (its driver and clock pins have not): the route is then cut back to
    /// its clock pins and `dedicated_inputs` (those still where they were),
    /// and the net's other inputs are branched off what is left. The clock
    /// keeps its way onto the network, and so its arrival at every clock
    /// pin. (A clock made in the fabric often feeds logic too, and a change
    /// to that logic routed the whole clock again: through another entry,
    /// which moved the timing of everything it clocks.)
    pub inputs_changed: bool,
}

/// `route` cut back to the PIPs that lead to `wanted` wires
fn cut_back_to<D: Device + ?Sized>(device: &D, route: &Route, wanted: &[WireId]) -> Route {
    let driver_of: HashMap<WireId, PipId> = route
        .pips
        .iter()
        .filter_map(|&id| Some((device.pip(id)?.dst_wire, id)))
        .collect();
    let mut needed: HashSet<PipId> = HashSet::default();
    for &sink in wanted {
        let mut cursor = sink;
        while let Some(&pip) = driver_of.get(&cursor) {
            if !needed.insert(pip) {
                break;
            }
            let Some(pip) = device.pip(pip) else {
                break;
            };
            cursor = pip.src_wire;
        }
    }
    let mut cut = Route::new(route.net_id);
    cut.source = route.source;
    cut.delay = route.delay;
    cut.pips = route
        .pips
        .iter()
        .copied()
        .filter(|pip| needed.contains(pip))
        .collect();
    cut.wires = cut
        .pips
        .iter()
        .filter_map(|&id| Some(device.pip(id)?.dst_wire))
        .collect();
    cut.wires.push(route.source);
    cut.sinks = wanted.to_vec();
    cut
}

/// [`route_clock_nets`], keeping the routing `kept` gives for a net (an
/// earlier run's, for a net whose ends have not moved) and routing only the
/// others, around the kept routes. Searching the clock network takes
/// seconds per net on a large device, and a flow that routes a design again
/// after a small change would pay it again for every clock net.
///
/// A net routed here meets every kept route as taken, wherever it comes in
/// the netlist's order, so it may find a different entry than a routing of
/// all the nets would.
pub fn route_clock_nets_keeping<D: Device + ?Sized>(
    device: &D,
    netlist: &GateNetlist,
    placement: &PlacementResult,
    is_untimed: &dyn Fn(PipId) -> bool,
    kept: &dyn Fn(GateNetId) -> Option<KeptClockNet>,
) -> Result<ClockRouting> {
    retry_stranded_first(MAX_CLOCK_ORDER_TRIES, |first| {
        route_clock_nets_ordered(device, netlist, placement, is_untimed, kept, first)
    })
}

/// Each net takes the first free entries that reach its pins, so a net
/// routed early can take the only entries a later net had. `route` routes
/// with the named nets first; a net it leaves without an entry is routed
/// first in the next try, ahead of those stranded before it, until every
/// net routes or `tries` run out.
fn retry_stranded_first(
    tries: usize,
    mut route: impl FnMut(&[String]) -> Result<ClockRouting>,
) -> Result<ClockRouting> {
    let mut first: Vec<String> = Vec::new();
    let mut attempt = 0;
    loop {
        attempt += 1;
        match route(&first) {
            Err(PlaceRouteError::ClockEntriesExhausted { nets, .. }) if attempt < tries => {
                log::info!(
                    "clock routing try {attempt}: {} net(s) found no free entry ({}); routing them first",
                    nets.len(),
                    nets.join(", ")
                );
                first.retain(|n| !nets.contains(n));
                first.splice(0..0, nets);
            }
            result => return result,
        }
    }
}

/// Clock routing tries, each routing the nets stranded before first
const MAX_CLOCK_ORDER_TRIES: usize = 8;

/// [`route_clock_nets_keeping`] with the nets named in `first` routed
/// before all others, in that order
fn route_clock_nets_ordered<D: Device + ?Sized>(
    device: &D,
    netlist: &GateNetlist,
    placement: &PlacementResult,
    is_untimed: &dyn Fn(PipId) -> bool,
    kept: &dyn Fn(GateNetId) -> Option<KeptClockNet>,
    first: &[String],
) -> Result<ClockRouting> {
    let mut routing = ClockRouting::default();
    let mut owners: HashMap<WireId, GateNetId> = HashMap::new();
    // Clock nets the fabric cannot get to one of their clock pins at all
    let mut stranded: Vec<String> = Vec::new();
    // The kept routes hold their wires before anything is routed
    let mut kept_nets: HashMap<GateNetId, KeptClockNet> = HashMap::new();
    for net in &netlist.nets {
        if !net.fanout.iter().any(|(_, pin)| is_clock_pin(*pin)) {
            continue;
        }
        if let Some(mut k) = kept(net.id) {
            if k.inputs_changed {
                if let Some(route) = &k.route {
                    // A route with no wire in the fabric has nothing to
                    // branch new inputs off: the net is routed again
                    if !route
                        .wires
                        .iter()
                        .any(|&w| w != route.source && device.is_general_routing_wire(w))
                    {
                        continue;
                    }
                    let wanted: Vec<WireId> = net
                        .fanout
                        .iter()
                        .filter(|&&(cell, pin)| {
                            is_clock_pin(pin) || k.dedicated_inputs.contains(&(cell, pin))
                        })
                        .filter_map(|&(cell, pin)| {
                            clock_pin_wire(device, placement, cell, CellPin::Input(pin))
                        })
                        .collect();
                    k.route = Some(cut_back_to(device, route, &wanted));
                }
            }
            for &wire in k.route.iter().flat_map(|r| &r.wires) {
                owners.insert(wire, net.id);
            }
            kept_nets.insert(net.id, k);
        }
    }

    // Clocks whose source reaches every clock pin on dedicated wires alone (a
    // clock pin, a PLL or clock divider output) have no other way to their
    // pins, while a clock from the fabric can enter the network at many
    // points: the dedicated ones are routed first, so that fabric clocks
    // routed before them cannot take the entries they need.
    let mut order: Vec<((usize, bool), &skalp_lir::gate_netlist::GateNet)> = Vec::new();
    for net in &netlist.nets {
        if !net.fanout.iter().any(|(_, pin)| is_clock_pin(*pin)) {
            continue;
        }
        let dedicated = !kept_nets.contains_key(&net.id)
            && net.driver.is_some_and(|driver| {
                let Some(source) = clock_pin_wire(
                    device,
                    placement,
                    driver,
                    CellPin::Output(net.driver_pin.unwrap_or(0)),
                ) else {
                    return false;
                };
                let reached = reach_from(device, source, &HashMap::new());
                net.fanout
                    .iter()
                    .filter(|(_, pin)| is_clock_pin(*pin))
                    .all(|&(cell, pin)| {
                        clock_pin_wire(device, placement, cell, CellPin::Input(pin))
                            .is_some_and(|sink| reached.contains_key(&sink))
                    })
            });
        let rank = first
            .iter()
            .position(|n| *n == net.name)
            .unwrap_or(first.len());
        order.push(((rank, !dedicated), net));
    }
    // (stable: the rest keep the netlist's order)
    order.sort_by_key(|&(key, _)| key);

    for (_, net) in order {
        let mut clock_pins: Vec<_> = net
            .fanout
            .iter()
            .filter(|(_, pin)| is_clock_pin(*pin))
            .copied()
            .collect();
        if clock_pins.is_empty() {
            continue;
        }
        clock_pins.sort_unstable_by_key(|(cell, pin)| (cell.0, *pin));
        if let Some(k) = kept_nets.remove(&net.id) {
            match k.route {
                Some(mut route) => {
                    if k.inputs_changed {
                        // The inputs the route does not reach are branched
                        // off its wires in the fabric, as when it was first
                        // routed (below)
                        let tree: HashSet<WireId> = route.wires.iter().copied().collect();
                        let from: Vec<WireId> = std::iter::once(route.source)
                            .chain(
                                route
                                    .wires
                                    .iter()
                                    .copied()
                                    .filter(|&w| device.is_general_routing_wire(w)),
                            )
                            .collect();
                        let others: Vec<(skalp_lir::gate_netlist::CellId, usize, WireId)> = net
                            .fanout
                            .iter()
                            .filter(|(_, pin)| !is_clock_pin(*pin))
                            .filter(|end| !k.dedicated_inputs.contains(end))
                            .filter_map(|&(cell, pin)| {
                                clock_pin_wire(device, placement, cell, CellPin::Input(pin))
                                    .map(|sink| (cell, pin, sink))
                            })
                            .collect();
                        let other_sinks: Vec<WireId> = others.iter().map(|&(_, _, w)| w).collect();
                        let branches = branches_from(device, &from, &tree, &other_sinks, &owners);
                        let mut tree = tree;
                        for (cell, pin, sink) in others {
                            let Some(path) = path_to(device, sink, &tree, &branches) else {
                                return Err(PlaceRouteError::RoutingFailed(format!(
                                    "Clock net '{}' keeps its route, and one of its new inputs cannot be reached from it",
                                    net.name
                                )));
                            };
                            for pip_id in path {
                                let Some(pip) = device.pip(pip_id) else {
                                    continue;
                                };
                                route.pips.push(pip_id);
                                route.wires.push(pip.dst_wire);
                                tree.insert(pip.dst_wire);
                                owners.insert(pip.dst_wire, net.id);
                            }
                            route.sinks.push(sink);
                            routing.dedicated_inputs.insert((cell, pin));
                        }
                        // (the source stays last, as in a new route)
                        route.wires.retain(|&w| w != route.source);
                        route.wires.push(route.source);
                    }
                    routing
                        .claimed
                        .extend(route.wires.iter().copied().filter(|&w| w != route.source));
                    routing.dedicated_inputs.extend(k.dedicated_inputs);
                    routing.routes.push(route);
                }
                None => {
                    routing.general.insert(net.id);
                }
            }
            continue;
        }

        // A clock arriving on a bare input with no pad has nowhere to start from.
        let Some(driver) = net.driver else {
            eprintln!(
                "warning: clock net '{}' has no pad or driver, so it is left unrouted",
                net.name
            );
            continue;
        };
        let source = clock_pin_wire(
            device,
            placement,
            driver,
            CellPin::Output(net.driver_pin.unwrap_or(0)),
        )
        .ok_or_else(|| {
            PlaceRouteError::RoutingFailed(format!("Clock net '{}' has no source wire", net.name))
        })?;

        let mut sinks = Vec::with_capacity(clock_pins.len());
        for &(cell, pin) in &clock_pins {
            let sink =
                clock_pin_wire(device, placement, cell, CellPin::Input(pin)).ok_or_else(|| {
                    PlaceRouteError::RoutingFailed(format!(
                        "A clock pin on net '{}' has no wire",
                        net.name
                    ))
                })?;
            sinks.push(sink);
        }

        let mut route = Route::new(net.id);
        route.source = source;
        let mut tree = HashSet::from_iter([source]);
        let mut reached = reach_from(device, source, &owners);
        // The fabric wires from the source to the network, when it has no
        // dedicated path of its own
        let mut stem: Vec<WireId> = Vec::new();
        if !sinks.iter().all(|s| reached.contains_key(s)) {
            // No dedicated path from the source itself: enter the network
            // through the fabric.
            let (entry_path, entry, entry_reached) = match enter_network(
                device, source, &sinks, &owners, is_untimed,
            ) {
                Ok(entry) => entry,
                Err(NoEntry::Unreachable(sink)) => {
                    log::info!(
                        "clock net '{}' cannot reach clock pin {}",
                        net.name,
                        device.wire(sink).map_or("?", |w| w.name.as_str())
                    );
                    stranded.push(net.name.clone());
                    continue;
                }
                Err(NoEntry::NoCommonEntry) => {
                    let unreached: Vec<&str> = sinks
                        .iter()
                        .filter(|s| !reached.contains_key(s))
                        .take(5)
                        .filter_map(|&s| device.wire(s).map(|w| w.name.as_str()))
                        .collect();
                    eprintln!(
                            "warning: clock net '{}' has no way onto the dedicated clock network, so it uses general routing and may have high skew (dedicated wires from its source miss {})",
                            net.name,
                            unreached.join(", ")
                        );
                    routing.general.insert(net.id);
                    continue;
                }
            };
            log::info!(
                "clock net '{}' enters the clock network at {} through {} fabric PIPs",
                net.name,
                device.wire(entry).map_or("?", |w| w.name.as_str()),
                entry_path.len()
            );
            log::debug!(
                "clock net '{}' fabric entry from {}: {}",
                net.name,
                device.wire(source).map_or("?", |w| w.name.as_str()),
                entry_path
                    .iter()
                    .filter_map(|&p| device.pip(p))
                    .filter_map(|p| device.wire(p.dst_wire).map(|w| w.name.as_str()))
                    .collect::<Vec<_>>()
                    .join(" -> ")
            );
            for pip_id in entry_path {
                let Some(pip) = device.pip(pip_id) else {
                    continue;
                };
                route.delay += pip.delay;
                route.pips.push(pip_id);
                route.wires.push(pip.dst_wire);
                tree.insert(pip.dst_wire);
                stem.push(pip.dst_wire);
            }
            reached = entry_reached;
        }
        for &sink in &sinks {
            route.sinks.push(sink);
            if tree.contains(&sink) {
                continue;
            }
            let path = path_to(device, sink, &tree, &reached)
                .expect("every sink was reached by the dedicated search");
            for pip_id in path {
                let Some(pip) = device.pip(pip_id) else {
                    continue;
                };
                route.delay += pip.delay;
                route.pips.push(pip_id);
                route.wires.push(pip.dst_wire);
                tree.insert(pip.dst_wire);
            }
        }
        // Other inputs on the net that the clock network reaches go on it
        // too: the general router cannot use the wires claimed here, and
        // some (a PLL's reference clock) are reachable only through them.
        for &(cell, pin) in net.fanout.iter().filter(|(_, pin)| !is_clock_pin(*pin)) {
            let Some(sink) = clock_pin_wire(device, placement, cell, CellPin::Input(pin)) else {
                continue;
            };
            let path = if tree.contains(&sink) {
                Vec::new()
            } else {
                match path_to(device, sink, &tree, &reached) {
                    Some(path) => path,
                    None => continue,
                }
            };
            for pip_id in path {
                let Some(pip) = device.pip(pip_id) else {
                    continue;
                };
                route.delay += pip.delay;
                route.pips.push(pip_id);
                route.wires.push(pip.dst_wire);
                tree.insert(pip.dst_wire);
            }
            route.sinks.push(sink);
            routing.dedicated_inputs.insert((cell, pin));
        }
        // A source that enters the network through the fabric usually has a
        // single way out of its tile, and the stem now holds it, so the
        // general router could not reach the net's other inputs (logic that
        // also reads a clock made in the fabric). Branch them off the stem
        // here.
        if !stem.is_empty() {
            let mut from: Vec<WireId> = vec![source];
            from.extend(stem.iter().copied());
            let others: Vec<(skalp_lir::gate_netlist::CellId, usize, WireId)> = net
                .fanout
                .iter()
                .filter(|(_, pin)| !is_clock_pin(*pin))
                .filter(|&&(cell, pin)| !routing.dedicated_inputs.contains(&(cell, pin)))
                .filter_map(|&(cell, pin)| {
                    clock_pin_wire(device, placement, cell, CellPin::Input(pin))
                        .map(|sink| (cell, pin, sink))
                })
                .collect();
            let other_sinks: Vec<WireId> = others.iter().map(|&(_, _, sink)| sink).collect();
            let branches = branches_from(device, &from, &tree, &other_sinks, &owners);
            for (cell, pin, sink) in others {
                // (A sink on the stem itself, or on a branch to an earlier
                // sink, has its path already.)
                let Some(path) = path_to(device, sink, &tree, &branches) else {
                    return Err(PlaceRouteError::RoutingFailed(format!(
                        "Clock net '{}' enters the clock network through the fabric, and one of its other inputs cannot be reached from that path",
                        net.name
                    )));
                };
                for pip_id in path {
                    let Some(pip) = device.pip(pip_id) else {
                        continue;
                    };
                    route.pips.push(pip_id);
                    route.wires.push(pip.dst_wire);
                    tree.insert(pip.dst_wire);
                }
                route.sinks.push(sink);
                routing.dedicated_inputs.insert((cell, pin));
            }
        }
        route.wires.push(source);
        for &wire in &tree {
            owners.insert(wire, net.id);
            // The source wire stays open to the general router: only this
            // net's driver drives it, and the net's other sinks (a PLL's
            // reference input, say) are routed from it.
            if wire != source {
                routing.claimed.insert(wire);
            }
        }
        routing.routes.push(route);
    }
    if !stranded.is_empty() {
        // General routing would search for these until it gave up: on this
        // device the pins take their clock from the dedicated network only,
        // and every way onto it that leads to them is in use.
        return Err(PlaceRouteError::ClockEntriesExhausted {
            nets: stranded,
            routed: routing.routes.len(),
        });
    }
    Ok(routing)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::device::nexus::prjoxide_graph::node_name;
    use crate::device::nexus::{prjoxide_load::find_database, resolve_wire};
    use crate::device::nexus::{NexusDevice, NexusVariant};

    /// A clock left without an entry goes first in the next try, ahead of
    /// the ones stranded in earlier tries; the tries stop at the limit with
    /// the last try's error
    #[test]
    fn stranded_clocks_are_routed_first_in_the_next_try() {
        let stranded = |names: &[&str]| PlaceRouteError::ClockEntriesExhausted {
            nets: names.iter().map(|n| n.to_string()).collect(),
            routed: 0,
        };
        let mut orders: Vec<Vec<String>> = Vec::new();
        let routed = retry_stranded_first(8, |first| {
            orders.push(first.to_vec());
            match orders.len() {
                1 => Err(stranded(&["a"])),
                2 => Err(stranded(&["b", "c"])),
                3 => Err(stranded(&["a"])),
                _ => Ok(ClockRouting::default()),
            }
        });
        assert!(routed.is_ok());
        let want: [&[&str]; 4] = [&[], &["a"], &["b", "c", "a"], &["a", "b", "c"]];
        assert_eq!(orders.len(), want.len());
        for (got, want) in orders.iter().zip(want) {
            assert_eq!(got, want);
        }

        let mut tries = 0;
        let routed = retry_stranded_first(3, |_| {
            tries += 1;
            Err(stranded(&["x"]))
        });
        assert_eq!(tries, 3);
        assert!(matches!(
            routed,
            Err(PlaceRouteError::ClockEntriesExhausted { .. })
        ));
    }

    #[test]
    fn oscillator_reaches_a_clock_pin_on_dedicated_wires() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device =
            NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (73, 0, 159, 40))
                .expect("build device");
        let wire = |x, y, name: &str| {
            device
                .wire_by_name(&node_name(&resolve_wire(x, y, name).unwrap()))
                .unwrap()
        };
        let osc = wire(137, 0, "S1:JHFCLKOUT_OSC_CORE");
        let sink = wire(100, 20, "JCLK_SLICEA");

        let reached = reach_from(&device, osc, &HashMap::new());
        let path =
            path_to(&device, sink, &HashSet::from_iter([osc]), &reached).expect("a dedicated path");
        assert!(!path.is_empty());
        for pip in path {
            let dst = device.pip(pip).unwrap().dst_wire;
            assert!(!device.is_general_routing_wire(dst));
        }
    }

    /// Logic is only placed where the oscillator reaches its clock pin on
    /// dedicated wires within the loaded window: the window's left edge
    /// column gets its clock branch from outside the window.
    #[test]
    fn every_placeable_logic_tile_has_a_dedicated_clock() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device =
            NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (73, 0, 159, 40))
                .expect("build device");
        let wire = |x, y, name: &str| {
            resolve_wire(x, y, name).and_then(|w| device.wire_by_name(&node_name(&w)))
        };
        let osc = wire(137, 0, "S1:JHFCLKOUT_OSC_CORE").unwrap();
        let reached = reach_from(&device, osc, &HashMap::new());
        let mut checked = 0;
        for x in 73..=159u32 {
            let y = 20;
            let has_logic = device
                .tile_at(x, y)
                .is_some_and(|t| t.bels().iter().any(|b| b.bel_type.is_ff()));
            if !has_logic {
                continue;
            }
            let sink = wire(x, y, "JCLK_SLICEA").unwrap();
            assert!(
                reached.contains_key(&sink),
                "logic tile at column {x} has no dedicated clock path"
            );
            checked += 1;
        }
        assert!(checked > 40);
    }

    /// The LFCPNX-100's 125 MHz board clock pad (P24, a PCLK pin) reaches the
    /// clock network on dedicated wires, through its pin's delay cell
    /// (DLLDEL), which the routing turns on.
    #[test]
    fn a_clock_pin_pad_reaches_the_clock_network_through_its_delay_cell() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let wire = |x, y, name: &str| {
            device
                .wire_by_name(&node_name(&resolve_wire(x, y, name).unwrap()))
                .unwrap()
        };
        let pad = wire(0, 42, "JPADDI_SEIO33_CORE_IOA");
        let reached = reach_from(&device, pad, &HashMap::new());
        for sink in [wire(40, 20, "JCLK_SLICEA"), wire(60, 50, "JCLK_SLICEB")] {
            let path = path_to(&device, sink, &HashSet::from_iter([pad]), &reached)
                .expect("a dedicated path from the pad");
            let names: Vec<&str> = path
                .iter()
                .map(|&p| {
                    device
                        .wire(device.pip(p).unwrap().dst_wire)
                        .unwrap()
                        .name
                        .as_str()
                })
                .collect();
            assert!(
                names.iter().any(|n| n.contains("CLKOUT_DLLDEL")),
                "the path skips the delay cell: {names:?}"
            );
            assert!(
                names.iter().all(|n| !is_general(&device, n)),
                "general wire on the path: {names:?}"
            );
        }
    }

    /// A pad with no dedicated path of its own (an ordinary I/O pin, not a
    /// clock pin) enters the network after a few fabric hops, and the rest
    /// of the way is dedicated.
    /// One search from a clock's fabric path finds the way to each of its
    /// other inputs: every path starts on the path, the paths share wires
    /// only where they share a driver, and a wire of another net or of the
    /// clock's own tree is never crossed
    #[test]
    fn one_search_branches_to_every_other_input() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let wire = |x, y, name: &str| {
            device
                .wire_by_name(&node_name(&resolve_wire(x, y, name).unwrap()))
                .unwrap()
        };
        let source = wire(40, 20, "JF0");
        let sinks = [
            wire(41, 21, "JA1"),
            wire(44, 18, "JB3"),
            wire(36, 24, "JC5"),
            // Twice on the net, as two pins on one wire are
            wire(41, 21, "JA1"),
        ];
        let tree = HashSet::from_iter([source]);
        let free: HashMap<WireId, GateNetId> = HashMap::new();
        let branches = branches_from(&device, &[source], &tree, &sinks, &free);

        let mut grown = tree.clone();
        let mut driver: HashMap<WireId, PipId> = HashMap::new();
        for sink in sinks {
            let path = path_to(&device, sink, &grown, &branches).expect("a path to the input");
            let mut at = None;
            for &pip_id in &path {
                let pip = device.pip(pip_id).unwrap();
                assert!(at.is_none_or(|w| w == pip.src_wire), "the path is broken");
                assert!(
                    grown.contains(&pip.src_wire) || at.is_some(),
                    "the path starts off the tree"
                );
                assert!(
                    *driver.entry(pip.dst_wire).or_insert(pip_id) == pip_id,
                    "a wire with two drivers"
                );
                at = Some(pip.dst_wire);
            }
            assert!(path.is_empty() || at == Some(sink));
            grown.extend(path.iter().map(|&p| device.pip(p).unwrap().dst_wire));
        }

        // Around a wire another net holds: the first wire of the first path
        let first = path_to(&device, sinks[1], &tree, &branches).unwrap();
        let held = device.pip(first[0]).unwrap().dst_wire;
        let taken: HashMap<WireId, GateNetId> = HashMap::from_iter([(held, GateNetId(1))]);
        let around = branches_from(&device, &[source], &tree, &sinks, &taken);
        for sink in sinks {
            let path = path_to(&device, sink, &tree, &around).expect("a path around");
            assert!(path
                .iter()
                .all(|&p| device.pip(p).unwrap().dst_wire != held));
        }
    }

    #[test]
    fn a_pad_without_a_dedicated_path_enters_the_clock_network() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let wire = |x, y, name: &str| {
            device
                .wire_by_name(&node_name(&resolve_wire(x, y, name).unwrap()))
                .unwrap()
        };
        let sinks = [wire(40, 20, "JCLK_SLICEA"), wire(60, 50, "JCLK_SLICEB")];
        // The first left-edge pad that cannot reach the sinks on dedicated wires
        let pad = (1..60u32)
            .filter_map(|y| {
                let key = resolve_wire(0, y, "JPADDI_SEIO33_CORE_IOA")?;
                device.wire_by_name(&node_name(&key))
            })
            .find(|&pad| {
                let reached = reach_from(&device, pad, &HashMap::new());
                !sinks.iter().all(|s| reached.contains_key(s))
            })
            .expect("a left-edge pad with no dedicated clock path");

        let (path, entry, reached) =
            enter_network(&device, pad, &sinks, &HashMap::new(), &|_| false)
                .expect("an entry point");
        assert!(path.len() <= 8, "{} fabric PIPs", path.len());
        assert!(!device.is_general_routing_wire(entry));
        for sink in sinks {
            let tail = path_to(&device, sink, &HashSet::from_iter([entry]), &reached)
                .expect("a dedicated path from the entry");
            let names: Vec<&str> = tail
                .iter()
                .map(|&p| {
                    device
                        .wire(device.pip(p).unwrap().dst_wire)
                        .unwrap()
                        .name
                        .as_str()
                })
                .collect();
            assert!(
                names.iter().all(|n| !is_general(&device, n)),
                "general wire after the entry: {names:?}"
            );
            assert!(
                names.iter().any(|n| n.contains("DCC")),
                "the path skips the clock buffers: {names:?}"
            );
        }
    }

    /// The nearest free entry is found however many entries nearer the
    /// source other clocks hold: the search used to give up after 32
    /// entries, leaving the clock to general routing that cannot reach a
    /// clock pin on this device.
    #[test]
    fn a_clock_enters_through_the_one_entry_left_free() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let wire = |x, y, name: &str| {
            device
                .wire_by_name(&node_name(&resolve_wire(x, y, name).unwrap()))
                .unwrap()
        };
        // A slice output: a clock made in the fabric
        let source = wire(30, 30, "JF0");
        let sinks = [wire(40, 20, "JCLK_SLICEA"), wire(60, 50, "JCLK_SLICEB")];
        let free = HashMap::new();
        let common: HashSet<WireId> = entries_to(&device, sinks[0], &free)
            .intersection(&entries_to(&device, sinks[1], &free))
            .copied()
            .collect();
        assert!(
            common.len() > 32,
            "{} entries reach both sinks",
            common.len()
        );
        let (_, nearest, _) = enter_network(&device, source, &sinks, &free, &|_| false).unwrap();

        // Another clock holds every entry but the one farthest from the
        // nearest (by tile), so the search passes all the others first
        let tile_of = |w: WireId| {
            let name = &device.wire(w).unwrap().name;
            let (r, c) = name[1..].split_once('C').unwrap();
            let c: String = c.chars().take_while(|ch| ch.is_ascii_digit()).collect();
            (r.parse::<i64>().unwrap(), c.parse::<i64>().unwrap())
        };
        let (nr, nc) = tile_of(nearest);
        let farthest = *common
            .iter()
            .max_by_key(|&&w| {
                let (r, c) = tile_of(w);
                ((r - nr).abs() + (c - nc).abs(), w.0)
            })
            .unwrap();
        let other = GateNetId(u32::MAX);
        let taken: HashMap<WireId, GateNetId> = common
            .iter()
            .filter(|&&w| w != farthest)
            .map(|&w| (w, other))
            .collect();
        let (path, entry, reached) =
            enter_network(&device, source, &sinks, &taken, &|_| false).expect("the free entry");
        assert_eq!(entry, farthest);
        assert!(path
            .iter()
            .all(|&p| !taken.contains_key(&device.pip(p).unwrap().dst_wire)));
        for sink in sinks {
            assert!(reached.contains_key(&sink));
        }
    }

    /// A clock made in the fabric enters the network past a nearer entry
    /// whose switches the timing data has no delay for, and takes the
    /// nearest entry only when no entry is timed all the way.
    #[test]
    fn a_clock_enters_where_every_switch_is_timed() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let wire = |x, y, name: &str| {
            device
                .wire_by_name(&node_name(&resolve_wire(x, y, name).unwrap()))
                .unwrap()
        };
        let source = wire(30, 30, "JF0");
        let sinks = [wire(40, 20, "JCLK_SLICEA"), wire(60, 50, "JCLK_SLICEB")];
        let free = HashMap::new();
        let (_, nearest, _) = enter_network(&device, source, &sinks, &free, &|_| false).unwrap();

        // Every switch out of the nearest entry has no delay
        let untimed = |pip: PipId| device.pip(pip).is_some_and(|p| p.src_wire == nearest);
        let entry = enter_network(&device, source, &sinks, &free, &untimed).unwrap();
        assert_ne!(entry.1, nearest);
        assert!(entry_is_timed(&device, &entry, &sinks, &untimed));
        assert!(!entry.0.iter().any(|&p| untimed(p)));

        // Nothing timed anywhere: the nearest entry still routes the clock
        let (_, fallback, _) = enter_network(&device, source, &sinks, &free, &|_| true).unwrap();
        assert_eq!(fallback, nearest);
    }

    /// With every entry above a clock pin held by other clocks, the pin
    /// cannot be reached from the fabric at all, and that is known at once
    /// instead of after general routing gives up.
    #[test]
    fn a_clock_pin_with_every_entry_taken_is_reported_unreachable() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let wire = |x, y, name: &str| {
            device
                .wire_by_name(&node_name(&resolve_wire(x, y, name).unwrap()))
                .unwrap()
        };
        let source = wire(30, 30, "JF0");
        let sinks = [wire(40, 20, "JCLK_SLICEA"), wire(60, 50, "JCLK_SLICEB")];
        let other = GateNetId(u32::MAX);
        let taken: HashMap<WireId, GateNetId> = entries_to(&device, sinks[1], &HashMap::new())
            .into_iter()
            .map(|w| (w, other))
            .collect();
        assert!(entries_to(&device, sinks[1], &taken).is_empty());
        match enter_network(&device, source, &sinks, &taken, &|_| false) {
            Err(NoEntry::Unreachable(sink)) => assert!(sinks.contains(&sink)),
            other => panic!("expected an unreachable sink, got {:?}", other.map(|r| r.1)),
        }
    }

    /// The clock pins of a tile take their clocks from the same eight
    /// lines, the tiles along a stretch of the row share them, and the next
    /// row has its own
    #[test]
    fn clock_pins_along_a_stretch_of_a_row_share_their_lines() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let lines = |x, y, name: &str| {
            let wire = device
                .wire_by_name(&node_name(&resolve_wire(x, y, name).unwrap()))
                .unwrap();
            clock_pin_lines(&device, wire)
        };
        let here = lines(40, 20, "JCLK_SLICEA");
        assert_eq!(here.len(), 8, "{here:?}");
        for w in &here {
            assert!(!device.is_general_routing_wire(*w));
        }
        assert_eq!(lines(40, 20, "JCLK_SLICED"), here);
        assert_eq!(lines(41, 20, "JCLK_SLICEA"), here);
        assert_ne!(lines(40, 21, "JCLK_SLICEA"), here);
    }

    /// A clock a LUT makes, on the clock pins of two flip-flops and on an
    /// input of a LUT at each of `readers`' tiles: the netlist as it is
    /// routed, its placement, and the readers' cells
    fn clock_with_readers(
        device: &NexusDevice,
        readers: &[(u32, u32)],
    ) -> (
        GateNetlist,
        PlacementResult,
        Vec<skalp_lir::gate_netlist::CellId>,
    ) {
        use crate::bitstream::prepare::prepare_for_routing;
        use crate::device::BelType;
        use crate::placer::PlacementLoc;
        use skalp_lir::gate_netlist::{Cell, CellId, GateNet};

        let mut n = GateNetlist::new("t".to_string(), "test".to_string());
        let net = |n: &mut GateNetlist, name: &str| {
            n.add_net(GateNet::new(GateNetId(0), name.to_string()))
        };
        let cell = |kind: &str, name: &str, inputs: Vec<GateNetId>, out: GateNetId| {
            Cell::new_comb(
                CellId(0),
                kind.to_string(),
                "nexus".to_string(),
                0.0,
                name.to_string(),
                inputs,
                vec![out],
            )
        };
        let mut placement = PlacementResult::new();
        let mut put = |id: CellId, x: u32, y: u32, ff: bool| {
            let bels = device.tile_at(x, y).unwrap().bels();
            let bel = bels
                .iter()
                .position(|b| {
                    if ff {
                        b.bel_type.is_ff()
                    } else {
                        b.bel_type == BelType::Lut4
                    }
                })
                .unwrap();
            let t = if ff { BelType::Dff } else { BelType::Lut4 };
            placement
                .placements
                .insert(id, PlacementLoc::new(x, y, bel, t));
        };
        let a = net(&mut n, "a");
        n.inputs.push(a);
        let clk = net(&mut n, "clk");
        let osc = n.add_cell(cell("OXIDE_COMB", "osc", vec![a], clk));
        put(osc, 40, 20, false);
        for (k, (x, y)) in [(30, 30), (50, 40)].into_iter().enumerate() {
            let q = net(&mut n, &format!("q{k}"));
            n.outputs.push(q);
            let mut ff = cell("OXIDE_FF", &format!("ff{k}"), vec![a], q);
            ff.clock = Some(clk);
            ff.function = Some(skalp_lir::tech_library::CellFunction::Dff);
            let ff = n.add_cell(ff);
            put(ff, x, y, true);
        }
        let mut cells = Vec::new();
        for &(x, y) in readers {
            let o = net(&mut n, &format!("o{x}_{y}"));
            n.outputs.push(o);
            let lut = n.add_cell(cell("OXIDE_COMB", &format!("r{x}_{y}"), vec![clk], o));
            put(lut, x, y, false);
            cells.push(lut);
        }
        let (routable, _) = prepare_for_routing(&n, device);
        (routable, placement, cells)
    }

    /// A clock whose driver and clock pins are where they were keeps its
    /// way onto the network and to every clock pin when the logic that
    /// reads it changes: a reader that is gone loses its branch, and a new
    /// one is branched off the wires kept
    #[test]
    fn a_clock_keeps_its_route_when_the_logic_reading_it_changes() {
        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let clock_of = |n: &GateNetlist| {
            n.nets
                .iter()
                .find(|net| net.fanout.iter().any(|&(_, pin)| is_clock_pin(pin)))
                .unwrap()
                .clone()
        };
        let input_wire = |placement: &PlacementResult, n: &GateNetlist, cell| {
            let pin = clock_of(n)
                .fanout
                .iter()
                .find(|&&(c, _)| c == cell)
                .unwrap()
                .1;
            clock_pin_wire(&device, placement, cell, CellPin::Input(pin)).unwrap()
        };
        let pips_to = |route: &Route, sinks: &[WireId]| -> HashSet<PipId> {
            cut_back_to(&device, route, sinks)
                .pips
                .into_iter()
                .collect()
        };

        // First with readers at two tiles
        let (first, placed, readers) = clock_with_readers(&device, &[(42, 22), (36, 24)]);
        let routing = route_clock_nets(&device, &first, &placed, &|_| false).unwrap();
        assert_eq!(routing.routes.len(), 1);
        let route = routing.routes[0].clone();
        let clock = clock_of(&first);
        let clock_sinks: Vec<WireId> = clock
            .fanout
            .iter()
            .filter(|&&(_, pin)| is_clock_pin(pin))
            .map(|&(c, pin)| clock_pin_wire(&device, &placed, c, CellPin::Input(pin)).unwrap())
            .collect();
        assert_eq!(clock_sinks.len(), 2);
        let stay = input_wire(&placed, &first, readers[0]);
        let gone = input_wire(&placed, &first, readers[1]);
        assert!(route.wires.contains(&stay) && route.wires.contains(&gone));
        assert!(
            route
                .wires
                .iter()
                .any(|&w| w != route.source && device.is_general_routing_wire(w)),
            "the clock did not enter through the fabric"
        );

        // Then with the second reader gone and a new one elsewhere (cells
        // are numbered as they are made, so the first reader is the same)
        let (second, placed, readers) = clock_with_readers(&device, &[(42, 22), (45, 17)]);
        let new = input_wire(&placed, &second, readers[1]);
        let stay_pin = clock_of(&second)
            .fanout
            .iter()
            .find(|&&(c, _)| c == readers[0])
            .copied()
            .unwrap();
        let kept = |id: GateNetId| {
            let mut route = route.clone();
            route.net_id = id;
            Some(KeptClockNet {
                route: Some(route),
                dedicated_inputs: vec![stay_pin],
                inputs_changed: true,
            })
        };
        let again = route_clock_nets_keeping(&device, &second, &placed, &|_| false, &kept).unwrap();
        assert_eq!(again.routes.len(), 1);
        let rerouted = &again.routes[0];
        // The same switches to the clock pins and to the reader that stayed
        let mut keep = clock_sinks.clone();
        assert_eq!(pips_to(rerouted, &keep), pips_to(&route, &keep));
        keep.push(stay);
        assert_eq!(pips_to(rerouted, &keep), pips_to(&route, &keep));
        // The old reader's branch is gone, and the new reader has one
        assert!(!rerouted.wires.contains(&gone));
        assert!(rerouted.wires.contains(&new));
        assert!(rerouted.sinks.contains(&new));
        assert!(again.dedicated_inputs.contains(&stay_pin));
        assert!(again.dedicated_inputs.iter().any(|&(c, _)| c == readers[1]));
        // One driver per wire, every wire claimed but the source
        let mut driven: HashSet<WireId> = HashSet::default();
        for &pip in &rerouted.pips {
            assert!(driven.insert(device.pip(pip).unwrap().dst_wire));
        }
        assert_eq!(rerouted.wires.last(), Some(&rerouted.source));
        for &w in &rerouted.wires {
            assert_eq!(again.claimed.contains(&w), w != rerouted.source);
        }

        // Unchanged, the route is kept as it is
        let same = |id: GateNetId| {
            let mut route = rerouted.clone();
            route.net_id = id;
            Some(KeptClockNet {
                route: Some(route),
                dedicated_inputs: again.dedicated_inputs.iter().copied().collect(),
                inputs_changed: false,
            })
        };
        let third = route_clock_nets_keeping(&device, &second, &placed, &|_| false, &same).unwrap();
        assert_eq!(third.routes[0].pips, rerouted.pips);
    }

    fn is_general(device: &NexusDevice, name: &str) -> bool {
        device
            .wire_by_name(name)
            .is_some_and(|w| device.is_general_routing_wire(w))
    }
}
