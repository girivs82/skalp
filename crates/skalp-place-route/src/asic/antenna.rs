//! The antenna rules: what a gate bears of its net's metal while the
//! chip is made
//!
//! The layers of a chip are made one after another, from the lowest up,
//! and each is shaped by an etch that charges the metal it works on. At
//! the moment a layer is made, a net is only as much of itself as that
//! layer and the layers under it join: a long wire that will later hang
//! on its driver may then hang on nothing but the thin oxide of a gate,
//! and the charge it collects has no other way out. A PDK therefore
//! limits, for each layer, the metal joined to a gate through the layers
//! made so far, by the area of the gate: the area of the wires' sides
//! (their length around times the layer's thickness, which is what the
//! etch works on), or their area seen from above, or for a cut layer the
//! area of the cuts. A diffusion on the same metal (the output of the
//! cell that drives the net, or a diode put there for it) lets the
//! charge go, and the rules allow more, often very much more, by the
//! area of the diffusion (see [`Antenna`](super::lef::Antenna)).
//!
//! [`check`] measures the wires as drawn against these rules the way
//! OpenROAD's antenna checker states them (its `AntennaChecker.cc`): for
//! each layer, each piece of a net that the layers up to that one join
//! and that has a gate on it is taken together; the gates on it share
//! its metal of that layer, and the diffusions on it relieve them.
//! OpenROAD follows each of the layer's polygons down to its gates
//! separately; the pieces here are whatever is joined at that moment,
//! which is the same wherever a net's metal of one layer is joined
//! through the layers below only at its gates. Measured against
//! OpenROAD's `check_antennas` with the limits lowered until both had
//! gates to list, the two named the same 1762 and gave 1753 the same
//! ratio; the other 9 (gf180mcu, Metal2, one of them a small closed
//! ring of a net's metal) are 0.5 to 1.5% lower here.
//!
//! The router keeps the rules where it can by drawing a net another way
//! (see [`wiring`](super::wiring)). Where that does not do it (a rule
//! that adds up over the layers is not helped by moving metal from one
//! to another, and a net may find no other way) [`add_diodes`] puts an
//! antenna diode of the library on the net beside the gate: a cell with
//! one pin on a diffusion, which lets the charge go as a driver's output
//! would and is on the gate's metal from the lowest layer on.

use super::design::{Design, NetPin};
use super::lef::{Antenna, Lef};
use super::wiring::{placed, Box, NetWiring, Wired};
use crate::collections::HashMap;
use skalp_lir::gate_netlist::{Cell, CellId, GateNetlist};
use skalp_lir::pdk_netlist::{instance_name, PhysicalNetlist};
use skalp_lir::tech_library::{CellFunction, TechLibrary};

/// A gate that bears more metal than a rule allows
#[derive(Debug, Clone, PartialEq)]
pub struct Finding {
    /// The net, as the design counts them, and its name
    pub net: usize,
    pub name: String,
    /// The gate: the component's name and its pin
    pub component: String,
    pub pin: String,
    /// The layer whose making it is
    pub layer: String,
    /// The piece of the net's metal the gate is on while that layer is
    /// made: gates of one net and layer with the same number here are on
    /// the same metal
    pub piece: usize,
    /// Which ratio: of the metal's sides, or of its (or the cuts') area
    pub sides: bool,
    /// Whether it is what the gate has borne of this layer and those
    /// like it below, added up, and not of this layer alone
    pub cumulative: bool,
    /// The ratio found and the most allowed
    pub ratio: f64,
    pub limit: f64,
}

/// What [`check`] found
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Antennas {
    /// Whether the LEF files give any layer a ratio to keep
    pub rules: bool,
    /// Gates measured (each once, however many layers its net is on)
    pub gates: usize,
    /// What is over a limit, the furthest over first
    pub findings: Vec<Finding>,
}

/// A set of shapes joined step by step
struct Joined {
    parent: Vec<usize>,
}

impl Joined {
    fn find(&mut self, mut x: usize) -> usize {
        while self.parent[x] != x {
            self.parent[x] = self.parent[self.parent[x]];
            x = self.parent[x];
        }
        x
    }

    fn join(&mut self, a: usize, b: usize) {
        let (a, b) = (self.find(a), self.find(b));
        if a != b {
            self.parent[a] = b;
        }
    }
}

fn touch(a: &Box, b: &Box) -> bool {
    a.0 <= b.2 && b.0 <= a.2 && a.1 <= b.3 && b.1 <= a.3
}

/// The area of rectangles taken together, and the length around them
/// (around their holes too), in database units
/// What is left of rectangles outside others, as rectangles that do
/// not overlap the others (they may each other, as `rects` may)
pub(super) fn outside(rects: &[Box], others: &[Box]) -> Vec<Box> {
    let mut left: Vec<Box> = rects.to_vec();
    for other in others {
        let mut next = Vec::with_capacity(left.len());
        for r in left {
            let (x0, y0, x1, y1) = (
                r.0.max(other.0),
                r.1.max(other.1),
                r.2.min(other.2),
                r.3.min(other.3),
            );
            if x0 >= x1 || y0 >= y1 {
                next.push(r);
                continue;
            }
            // Below and above over the whole width, then the two sides
            for part in [
                (r.0, r.1, r.2, y0),
                (r.0, y1, r.2, r.3),
                (r.0, y0, x0, y1),
                (x1, y0, r.2, y1),
            ] {
                if part.0 < part.2 && part.1 < part.3 {
                    next.push(part);
                }
            }
        }
        left = next;
    }
    left
}

pub(super) fn outline(rects: &[Box]) -> (f64, f64) {
    let mut xs: Vec<i64> = rects.iter().flat_map(|r| [r.0, r.2]).collect();
    let mut ys: Vec<i64> = rects.iter().flat_map(|r| [r.1, r.3]).collect();
    xs.sort_unstable();
    xs.dedup();
    ys.sort_unstable();
    ys.dedup();
    if xs.len() < 2 || ys.len() < 2 {
        return (0.0, 0.0);
    }
    let (columns, rows) = (xs.len() - 1, ys.len() - 1);
    let mut filled = vec![false; columns * rows];
    for r in rects {
        let (c0, c1) = (
            xs.partition_point(|x| *x < r.0),
            xs.partition_point(|x| *x < r.2),
        );
        let (r0, r1) = (
            ys.partition_point(|y| *y < r.1),
            ys.partition_point(|y| *y < r.3),
        );
        for row in r0..r1 {
            filled[row * columns + c0..row * columns + c1].fill(true);
        }
    }
    let at = |column: usize, row: usize| filled[row * columns + column];
    let (mut area, mut around) = (0.0, 0.0);
    for row in 0..rows {
        for column in 0..columns {
            if !at(column, row) {
                continue;
            }
            let (w, h) = (
                (xs[column + 1] - xs[column]) as f64,
                (ys[row + 1] - ys[row]) as f64,
            );
            area += w * h;
            if column == 0 || !at(column - 1, row) {
                around += h;
            }
            if column + 1 == columns || !at(column + 1, row) {
                around += h;
            }
            if row == 0 || !at(column, row - 1) {
                around += w;
            }
            if row + 1 == rows || !at(column, row + 1) {
                around += w;
            }
        }
    }
    (area, around)
}

/// A ratio against its rule: `metal` (an area in square microns, with
/// its factor not yet applied) on gates of area `gate`, with diffusions
/// of area `diff` on the same metal. `plain` and `by_diff` are the
/// rule's limit without and with diffusion, `factor` what the metal is
/// multiplied by. `None` where the rule gives no limit that applies.
pub(super) fn against(
    rule: &Antenna,
    metal: f64,
    gate: f64,
    diff: f64,
    plain: Option<f64>,
    by_diff: &[(f64, f64)],
    factor: (f64, bool),
) -> Option<(f64, f64)> {
    let reduce = Antenna::at(&rule.area_diff_reduce, diff).unwrap_or(1.0);
    // A factor stated for diffusions only is 1 without one
    let plain_factor = if factor.1 { 1.0 } else { factor.0 };
    if diff != 0.0 || plain.is_none() {
        // With a diffusion, or no rule without: the rule by diffusion
        let limit = Antenna::at(by_diff, diff)?;
        let ratio = if diff != 0.0 {
            (factor.0 * metal * reduce - rule.area_minus_diff * diff)
                / (gate + rule.gate_plus_diff * diff)
        } else {
            plain_factor * metal * reduce / gate
        };
        Some((ratio, limit))
    } else {
        Some((plain_factor * metal / gate, plain?))
    }
}

/// The two ratios a gate's metal comes to, whatever the rule allows:
/// as counted with no diffusion on the metal, and as counted with the
/// diffusions of area `diff` that are on it (see [`against`])
pub(super) fn ratios(
    rule: &Antenna,
    metal: f64,
    gate: f64,
    diff: f64,
    factor: (f64, bool),
) -> (f64, f64) {
    let reduce = Antenna::at(&rule.area_diff_reduce, diff).unwrap_or(1.0);
    let plain_factor = if factor.1 { 1.0 } else { factor.0 };
    if diff != 0.0 {
        (
            factor.0 * metal / gate,
            (factor.0 * metal * reduce - rule.area_minus_diff * diff)
                / (gate + rule.gate_plus_diff * diff),
        )
    } else {
        (
            plain_factor * metal / gate,
            plain_factor * metal * reduce / gate,
        )
    }
}

/// What has added up against its rule: `sums` are the two sums of
/// [`ratios`] over the layers so far, `plain` and `by_diff` the rule's
/// limit without and with diffusion. `None` where the rule gives no
/// limit that applies.
pub(super) fn added_up(
    sums: (f64, f64),
    diff: f64,
    plain: Option<f64>,
    by_diff: &[(f64, f64)],
) -> Option<(f64, f64)> {
    if diff != 0.0 || plain.is_none() {
        Some((sums.1, Antenna::at(by_diff, diff)?))
    } else {
        Some((sums.0, plain?))
    }
}

/// Measure the wires of a design against the antenna rules of its LEF
/// files (see the module). A net without wires is not measured.
pub fn check(design: &Design, lef: &Lef, wired: &Wired) -> Antennas {
    check_nets(design, lef, &wired.vias, &wired.nets)
}

/// [`check`] of wires not yet a [`Wired`]: `vias` are the names of the
/// vias the wires name by index, `nets` the wires per net of the design
pub fn check_nets(
    design: &Design,
    lef: &Lef,
    vias: &[String],
    nets: &[Option<NetWiring>],
) -> Antennas {
    let via_names = vias;
    let mut found = Antennas {
        rules: lef
            .layers
            .iter()
            .any(|l| l.antenna.any() || l.cut_above.as_ref().is_some_and(|c| c.antenna.any())),
        ..Default::default()
    };
    if !found.rules {
        return found;
    }
    let dbu = design.dbu as f64;
    // A layer's level: twice its index for a routing layer, one more
    // for the cut layer over it
    let level_of = |name: &str| {
        lef.layers.iter().enumerate().find_map(|(index, layer)| {
            if layer.name == name {
                Some(2 * index)
            } else if layer.cut_above.as_ref().is_some_and(|cut| cut.name == name) {
                Some(2 * index + 1)
            } else {
                None
            }
        })
    };
    // Each via's shapes by level, relative to its middle
    let vias: Vec<Vec<(usize, Box)>> = via_names
        .iter()
        .map(|name| {
            lef.vias
                .get(name)
                .map(|via| {
                    via.shapes
                        .iter()
                        .filter_map(|(layer, r)| {
                            Some((
                                level_of(layer)?,
                                (
                                    design.to_dbu(r.x0),
                                    design.to_dbu(r.y0),
                                    design.to_dbu(r.x1),
                                    design.to_dbu(r.y1),
                                ),
                            ))
                        })
                        .collect()
                })
                .unwrap_or_default()
        })
        .collect();

    for (n, net) in design.nets.iter().enumerate() {
        let Some(wiring) = nets.get(n).and_then(|w| w.as_ref()) else {
            continue;
        };
        // The gate and the diffusion on each pin of the net
        let pins: Vec<(f64, f64)> = net
            .pins
            .iter()
            .map(|pin| match pin {
                NetPin::Cell { component, pin } => lef
                    .macros
                    .get(&design.components[*component].cell)
                    .and_then(|cell| cell.pins.get(pin))
                    .map_or((0.0, 0.0), |pin| (pin.gate_area, pin.diff_area)),
                NetPin::Port(_) => (0.0, 0.0),
            })
            .collect();
        if pins.iter().all(|(gate, _)| *gate == 0.0) {
            continue;
        }
        found.gates += pins.iter().filter(|(gate, _)| *gate > 0.0).count();
        // The net's shapes by level; a pin is where the wires meet it
        let mut shapes: Vec<(usize, Box)> = Vec::new();
        for segment in &wiring.segments {
            let half = design.to_dbu(lef.layers[segment.layer].width) / 2;
            let ((ax, ay), (bx, by)) = (segment.from, segment.to);
            shapes.push((
                2 * segment.layer,
                (
                    ax.min(bx) - half,
                    ay.min(by) - half,
                    ax.max(bx) + half,
                    ay.max(by) + half,
                ),
            ));
        }
        for via in &wiring.vias {
            let (x, y) = via.at;
            for (level, (a, b, c, d)) in vias.get(via.via).into_iter().flatten() {
                shapes.push((*level, (x + a, y + b, x + c, y + d)));
            }
        }
        for (layer, rect) in &wiring.patches {
            shapes.push((2 * layer, *rect));
        }
        // The metal of the net's cell pins themselves, by level: it is
        // the cell's, and no wire where a wire's shape lies on it
        let mut of_pins: Vec<(usize, Box)> = Vec::new();
        for pin in &net.pins {
            let NetPin::Cell { component, pin } = pin else {
                continue;
            };
            let Some(pin) = lef
                .macros
                .get(&design.components[*component].cell)
                .and_then(|cell| cell.pins.get(pin))
            else {
                continue;
            };
            for (layer, rect) in &pin.shapes {
                if let Some(level) = level_of(layer).filter(|level| level % 2 == 0) {
                    of_pins.push((level, placed(design, *component, rect)));
                }
            }
        }
        let first_pin = shapes.len();
        // One more element for each pin of the net: its own metal
        let mut joined = Joined {
            parent: (0..first_pin + net.pins.len()).collect(),
        };
        let top = shapes.iter().map(|(level, _)| *level).max().unwrap_or(0);
        let mut there: Vec<usize> = Vec::new();
        // Per pin what has added up over the layers so far: of the
        // routing layers and of the cut layers, each the areas' two sums
        // and the sides' two
        let mut sums = vec![[[(0.0f64, 0.0f64); 2]; 2]; net.pins.len()];
        for level in 0..=top {
            let new: Vec<usize> = (0..first_pin).filter(|s| shapes[*s].0 == level).collect();
            for &a in &new {
                // What touches on the level itself, and what lies on
                // the level below where this lies
                for &b in &there {
                    let near = shapes[b].0 == level || shapes[b].0 + 1 == level;
                    if near && touch(&shapes[a].1, &shapes[b].1) {
                        joined.join(a, b);
                    }
                }
                there.push(a);
            }
            if level % 2 == 0 {
                for at in wiring.pins.iter().filter(|at| 2 * at.layer == level) {
                    let point = (at.at.0, at.at.1, at.at.0, at.at.1);
                    for &shape in &new {
                        if touch(&shapes[shape].1, &point) {
                            joined.join(first_pin + at.pin, shape);
                        }
                    }
                }
            }
            if new.is_empty() {
                continue;
            }
            let (rule, thickness, name) = match level % 2 {
                0 => {
                    let layer = &lef.layers[level / 2];
                    (&layer.antenna, layer.thickness, &layer.name)
                }
                _ => match &lef.layers[level / 2].cut_above {
                    Some(cut) => (&cut.antenna, 0.0, &cut.name),
                    None => continue,
                },
            };
            // Each piece with metal of this level and a gate on it
            let mut pieces: Vec<usize> = new.iter().map(|s| joined.find(*s)).collect();
            pieces.sort_unstable();
            pieces.dedup();
            for piece in pieces {
                let on: Vec<usize> = (0..net.pins.len())
                    .filter(|pin| joined.find(first_pin + pin) == piece)
                    .collect();
                let gate: f64 = on.iter().map(|pin| pins[*pin].0).sum();
                let diff: f64 = on.iter().map(|pin| pins[*pin].1).sum();
                if gate == 0.0 {
                    continue;
                }
                let rects: Vec<Box> = new
                    .iter()
                    .filter(|s| joined.find(**s) == piece)
                    .map(|s| shapes[*s].1)
                    .collect();
                // Less what lies on the net's pins (a via's pad inside
                // the pin it comes down on is no metal added to it)
                let pins_here: Vec<Box> = of_pins
                    .iter()
                    .filter(|(at, _)| *at == level)
                    .map(|(_, rect)| *rect)
                    .collect();
                let rects = if pins_here.is_empty() {
                    rects
                } else {
                    outside(&rects, &pins_here)
                };
                let (area, around) = outline(&rects);
                let area = area / (dbu * dbu);
                let sides = around / dbu * thickness;
                let checks = [
                    (
                        false,
                        against(
                            rule,
                            area,
                            gate,
                            diff,
                            rule.area_ratio,
                            &rule.diff_area_ratio,
                            rule.area_factor,
                        ),
                    ),
                    (
                        true,
                        against(
                            rule,
                            sides,
                            gate,
                            diff,
                            rule.side_ratio,
                            &rule.diff_side_ratio,
                            rule.side_factor,
                        ),
                    ),
                ];
                let mut find =
                    |pin: usize, sides: bool, cumulative: bool, ratio: f64, limit: f64| {
                        if pins[pin].0 == 0.0 {
                            return;
                        }
                        if let NetPin::Cell { component, pin } = &net.pins[pin] {
                            found.findings.push(Finding {
                                net: n,
                                name: net.name.clone(),
                                component: design.components[*component].name.clone(),
                                pin: pin.clone(),
                                layer: name.clone(),
                                piece,
                                sides,
                                cumulative,
                                ratio,
                                limit,
                            });
                        }
                    };
                for (sides, measured) in checks {
                    let Some((ratio, limit)) = measured else {
                        continue;
                    };
                    if sides && level % 2 == 1 || ratio <= limit {
                        continue;
                    }
                    for pin in &on {
                        find(*pin, sides, false, ratio, limit);
                    }
                }
                // What each gate on the piece has borne so far, with this
                // layer's share: the routing layers add up among
                // themselves, and the cut layers among themselves
                let of_area = ratios(rule, area, gate, diff, rule.area_factor);
                let of_sides = ratios(rule, sides, gate, diff, rule.side_factor);
                for pin in &on {
                    let sum = &mut sums[*pin][level % 2];
                    sum[0] = (sum[0].0 + of_area.0, sum[0].1 + of_area.1);
                    sum[1] = (sum[1].0 + of_sides.0, sum[1].1 + of_sides.1);
                    let checks = [
                        (
                            false,
                            added_up(sum[0], diff, rule.cum_area_ratio, &rule.cum_diff_area_ratio),
                        ),
                        (
                            true,
                            added_up(sum[1], diff, rule.cum_side_ratio, &rule.cum_diff_side_ratio),
                        ),
                    ];
                    for (sides, measured) in checks {
                        let Some((ratio, limit)) = measured else {
                            continue;
                        };
                        if sides && level % 2 == 1 || ratio <= limit {
                            continue;
                        }
                        find(*pin, sides, true, ratio, limit);
                    }
                }
            }
        }
    }
    found.findings.sort_by(|a, b| {
        (b.ratio / b.limit)
            .total_cmp(&(a.ratio / a.limit))
            .then_with(|| (&a.name, &a.component, &a.pin).cmp(&(&b.name, &b.component, &b.pin)))
    });
    found
}

/// What [`add_diodes`] did
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Diodes {
    /// Diodes added to the netlist
    pub added: usize,
    /// Where each would stand best, by the name of its instance: beside
    /// the pin of its gate (the lower left corner, in database units)
    pub hints: HashMap<String, (i64, i64)>,
}

/// Put an antenna diode on the net of each gate in `findings` (what
/// [`check`] found on the wires of `design`, the placement of `netlist`,
/// whose view for the layout is `view`), beside the gate.
///
/// The diode is the smallest cell of the library that is one
/// ([`CellFunction::Diode`]) and whose pin the LEF files give a
/// diffusion; with none, nothing is added. Of several gates that are on
/// the same piece of metal while a layer is made, one gets the diode:
/// the diffusion is then on the metal of all of them. Only the netlist
/// is changed; the design is not (see [`Diodes::hints`]).
pub fn add_diodes(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    findings: &[Finding],
) -> Diodes {
    let mut done = Diodes::default();
    let site = design.rows.first().map(|row| row.site.as_str());
    let diode = library
        .find_cells_by_function(&CellFunction::Diode)
        .into_iter()
        .filter(|entry| entry.inputs.len() == 1 && entry.outputs.is_empty())
        .filter_map(|entry| {
            let cell = lef.macros.get(entry.physical_name())?;
            let on_diffusion = cell
                .pins
                .get(&entry.inputs[0])
                .is_some_and(|pin| pin.diff_area > 0.0);
            (on_diffusion && cell.site.as_deref() == site).then_some((entry, cell))
        })
        .min_by(|(a, x), (b, y)| x.width.total_cmp(&y.width).then(a.name.cmp(&b.name)));
    let Some((entry, cell)) = diode else {
        return done;
    };
    let (width, height) = (design.to_dbu(cell.width), design.to_dbu(cell.height));
    let components = design.component_index();
    // The gates that get one: the furthest over first, and no second on
    // a piece of metal, nor a second for a gate over on several layers
    let mut pieces: Vec<(usize, &str, usize)> = Vec::new();
    let mut gates: Vec<(usize, &str, &str)> = Vec::new();
    for finding in findings {
        let piece = (finding.net, finding.layer.as_str(), finding.piece);
        let gate = (
            finding.net,
            finding.component.as_str(),
            finding.pin.as_str(),
        );
        if pieces.contains(&piece) || gates.contains(&gate) {
            continue;
        }
        pieces.push(piece);
        gates.push(gate);
    }
    let library_name = netlist.library_name.clone();
    for (net, component, pin) in gates {
        let (Some(&source), Some(&component)) = (view.net_ids.get(net), components.get(component))
        else {
            continue;
        };
        // In the gate's row, on the side of the gate its pin is nearer
        let gate = &design.components[component];
        let pin_x = lef
            .macros
            .get(&gate.cell)
            .and_then(|cell| cell.pins.get(pin))
            .and_then(|pin| pin.shapes.first())
            .map_or(gate.x + gate.width / 2, |(_, rect)| {
                let (x0, _, x1, _) = placed(design, component, rect);
                (x0 + x1) / 2
            });
        let x = if 2 * pin_x < 2 * gate.x + gate.width {
            gate.x - width
        } else {
            gate.x + gate.width
        };
        let name = &netlist.nets[source.0 as usize].name;
        let mut diode = Cell::new_comb(
            CellId(0),
            entry.name.clone(),
            library_name.clone(),
            entry.fit,
            format!("{name}.diode{}", done.added),
            vec![source],
            Vec::new(),
        );
        diode.function = Some(CellFunction::Diode);
        let id = netlist.add_cell(diode);
        done.hints.insert(
            instance_name(&netlist.cells[id.0 as usize]),
            (x, gate.y + (gate.height - height) / 2),
        );
        done.added += 1;
    }
    if done.added > 0 {
        netlist.rebuild_net_connectivity();
    }
    done
}

impl Antennas {
    /// The gates over a limit: each once, on however many layers and by
    /// however many rules it is
    pub fn over(&self) -> usize {
        let mut gates: Vec<(usize, &str, &str)> = self
            .findings
            .iter()
            .map(|f| (f.net, f.component.as_str(), f.pin.as_str()))
            .collect();
        gates.sort_unstable();
        gates.dedup();
        gates.len()
    }

    /// The findings as lines of a report
    pub fn text(&self) -> String {
        use std::fmt::Write as _;
        let mut out = String::new();
        if !self.rules {
            return "The LEF files give no antenna rules\n".to_string();
        }
        let _ = writeln!(
            out,
            "Gates measured against the antenna rules: {}; over a limit: {}",
            self.gates,
            self.over()
        );
        for f in &self.findings {
            let _ = writeln!(
                out,
                "  net {} at {}/{}: {} {}{} ratio {:.2}, allowed {:.2}",
                f.name,
                f.component,
                f.pin,
                f.layer,
                if f.cumulative { "cumulative " } else { "" },
                if f.sides { "side area" } else { "area" },
                f.ratio,
                f.limit
            );
        }
        out
    }
}
