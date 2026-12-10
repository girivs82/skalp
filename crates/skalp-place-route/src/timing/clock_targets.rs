//! The frequency each clock of a design runs at, for timing analysis.
//!
//! A clock's frequency is fixed by where it comes from: a board oscillator on
//! a clock pin, an on-chip oscillator, or a PLL output derived from its
//! reference clock. Those are properties of the hardware, so they win over a
//! configured target, which applies only to clocks whose source is unknown.

use crate::collections::{HashMap, HashMapExt};
use skalp_lir::gate_netlist::{ff_timing_exception, Cell, GateNetId, GateNetlist, TimingException};
use skalp_lir::tech_library::CellFunction;

/// How a clock net stands to the clock it is made from by divider
/// registers of the design ([`TimingException::DividesClock`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Relation {
    /// The clock net the family of clocks is made from
    pub root: GateNetId,
    /// Periods of `root` in one period of this clock (1 for `root` itself
    /// and its buffered copies)
    pub ratio: u32,
}

/// Frequencies, in MHz, to time each clock net against.
#[derive(Debug, Clone)]
pub struct ClockTargets {
    /// For clocks whose source frequency is unknown
    pub default_mhz: f64,
    /// Clocks whose frequency is known from their source
    pub per_net: HashMap<GateNetId, f64>,
    /// Clocks made from one another by divider registers, and the clock
    /// they are made from: their edges keep a fixed place to one another,
    /// so a path between two of them has the time between a launching
    /// edge and the next capturing one ([`ClockTargets::path_period_ns`])
    pub related: HashMap<GateNetId, Relation>,
    /// Taken off every clock period before paths are checked, in ns: clock
    /// jitter and uncertainty plus the user's setup margin
    pub uncertainty_ns: f64,
    /// Added to every hold requirement, in ns
    pub hold_margin_ns: f64,
}

impl ClockTargets {
    /// Every clock at one frequency.
    pub fn uniform(mhz: f64) -> Self {
        Self {
            default_mhz: mhz,
            per_net: HashMap::new(),
            related: HashMap::new(),
            uncertainty_ns: 0.0,
            hold_margin_ns: 0.0,
        }
    }

    /// Frequency of a clock net, in MHz: that of its source, over its
    /// ratio for a clock a divider register makes.
    pub fn mhz(&self, net: GateNetId) -> f64 {
        let known = |net: GateNetId| self.per_net.get(&net).copied().unwrap_or(self.default_mhz);
        match self.related.get(&net) {
            Some(relation) => known(relation.root) / f64::from(relation.ratio.max(1)),
            None => known(net),
        }
    }

    /// The frequency, in MHz, of the fastest clock that can launch a path
    /// into a register on `net`: the clock a divided clock is made from,
    /// and the net's own otherwise. An estimate that does not tell paths
    /// by their launching clock (placement, retiming) is safe with it.
    pub fn fastest_launch_mhz(&self, net: GateNetId) -> f64 {
        match self.related.get(&net) {
            Some(relation) => self.mhz(relation.root),
            None => self.mhz(net),
        }
    }

    /// The time, in ns, between an edge of the clock `launch` and the next
    /// edge of the clock on `capture`, and how many of those times one
    /// period of `capture` holds. Two clocks made from one source by
    /// dividers have edges on multiples of the source's period: a path
    /// from a clock at `a` periods of the source to one at `b` has
    /// `gcd(a, b)` of them (one period of the faster clock when one is a
    /// multiple of the other). Any other path has the capturing clock's
    /// period, as has every path when `launch` is `None`.
    pub fn path_period_ns(&self, launch: Option<Relation>, capture: GateNetId) -> (f64, f64) {
        match (launch, self.related.get(&capture)) {
            (Some(launch), Some(capture)) if launch.root == capture.root => {
                let shared = gcd(launch.ratio.max(1), capture.ratio.max(1));
                (
                    1000.0 / self.mhz(launch.root) * f64::from(shared),
                    f64::from(capture.ratio.max(1) / shared),
                )
            }
            _ => (1000.0 / self.mhz(capture), 1.0),
        }
    }

    /// Time a path on a clock net may take, in ns: the period less the
    /// uncertainty.
    pub fn required_ns(&self, net: GateNetId) -> f64 {
        1000.0 / self.mhz(net) - self.uncertainty_ns
    }

    /// Time, in ns, the paths into `cell` may take when it samples on a
    /// clock of `mhz`: the period less the uncertainty, and less `half_ns`
    /// where the data was launched on the clock's other edge. The design
    /// can say otherwise of a register (see [`TimingException`]):
    /// `#[multicycle(N)]` gives its paths `N` periods, `#[max_delay(T)]`
    /// the time `T` whatever the clock and its edges.
    pub fn capture_budget_ns(&self, cell: &Cell, mhz: f64, half_ns: f64) -> f64 {
        let period_ns = 1000.0 / mhz;
        match ff_timing_exception(cell) {
            Some(TimingException::MaxDelay(picoseconds)) => {
                picoseconds as f64 / 1000.0 - self.uncertainty_ns
            }
            Some(TimingException::Multicycle(cycles)) => {
                cycles.max(1) as f64 * period_ns - self.uncertainty_ns - half_ns
            }
            _ => period_ns - self.uncertainty_ns - half_ns,
        }
    }

    /// The clock period, in ns, that a path of `delay_ns` into `cell`
    /// allows, less the uncertainty (so a path that takes one whole period
    /// allows its own delay); `None` for a register whose paths have a
    /// fixed time (`#[max_delay]`), which bound no clock. `half` says the
    /// data was launched on the clock's other edge.
    pub fn period_allowed_ns(&self, cell: &Cell, delay_ns: f64, half: bool) -> Option<f64> {
        let cycles = match ff_timing_exception(cell) {
            Some(TimingException::MaxDelay(_)) => return None,
            Some(TimingException::Multicycle(cycles)) => cycles.max(1) as f64,
            _ => 1.0,
        };
        Some(match (cycles == 1.0, half) {
            (true, false) => delay_ns,
            // A half-period path allows the period that is twice its delay
            // and uncertainty
            (true, true) => 2.0 * delay_ns + self.uncertainty_ns,
            (false, _) => {
                let periods = cycles - if half { 0.5 } else { 0.0 };
                (delay_ns + self.uncertainty_ns) / periods - self.uncertainty_ns
            }
        })
    }

    /// Follow clock frequencies through a netlist. `source` gives the
    /// frequencies a cell drives, by output index, given the frequencies
    /// already known on its input nets: a clock pad gives its board
    /// frequency, a PLL its outputs from its reference clock. Plain buffers
    /// pass their input's frequency on.
    ///
    /// A register the design divides a clock with
    /// ([`TimingException::DividesClock`]) relates the clock it makes to
    /// its own ([`ClockTargets::related`]), at its frequency over the
    /// register's ratio.
    pub fn derive(
        netlist: &GateNetlist,
        default_mhz: f64,
        source: impl Fn(&Cell, &dyn Fn(GateNetId) -> Option<f64>) -> Vec<(usize, f64)>,
    ) -> Self {
        let mut per_net: HashMap<GateNetId, f64> = HashMap::new();
        // Each pass settles at least one more stage of a clock chain (pad,
        // PLL, buffer); real chains are a few stages deep.
        loop {
            let mut found = Vec::new();
            for cell in &netlist.cells {
                let known = |net: GateNetId| per_net.get(&net).copied();
                let driven: Vec<(usize, f64)> = match cell.function {
                    Some(CellFunction::Buf) | Some(CellFunction::ClkBuf) => cell
                        .inputs
                        .first()
                        .and_then(|&net| known(net))
                        .map(|mhz| vec![(0, mhz)])
                        .unwrap_or_default(),
                    _ if divider_of(cell).is_some() => Vec::new(),
                    _ => source(cell, &known),
                };
                for (output, mhz) in driven {
                    if let Some(&net) = cell.outputs.get(output) {
                        if !per_net.contains_key(&net) {
                            found.push((net, mhz));
                        }
                    }
                }
            }
            if found.is_empty() {
                break;
            }
            per_net.extend(found);
        }
        Self {
            default_mhz,
            per_net,
            related: related_clocks(netlist),
            uncertainty_ns: 0.0,
            hold_margin_ns: 0.0,
        }
    }
}

fn gcd(a: u32, b: u32) -> u32 {
    if b == 0 {
        a
    } else {
        gcd(b, a % b)
    }
}

/// The clock a register divides and its ratio, when the design uses the
/// register as a clock divider
pub(crate) fn divider_of(cell: &Cell) -> Option<(GateNetId, u32)> {
    match (cell.clock, ff_timing_exception(cell)) {
        (Some(clock), Some(TimingException::DividesClock(ratio))) if ratio >= 2 => {
            Some((clock, ratio))
        }
        _ => None,
    }
}

/// Whether `cell` passes a clock on unchanged
pub(crate) fn is_clock_buffer(cell: &Cell) -> bool {
    matches!(
        cell.function,
        Some(CellFunction::Buf) | Some(CellFunction::ClkBuf)
    ) && !cell.inputs.is_empty()
}

/// The clocks of `netlist` that divider registers relate: each divider's
/// output and own clock, back through buffers and further dividers to the
/// clock they all come from, and the buffered copies of all of these.
fn related_clocks(netlist: &GateNetlist) -> HashMap<GateNetId, Relation> {
    // The net each clock net is made from, and by how much it is divided
    let mut made_from: HashMap<GateNetId, (GateNetId, u32)> = HashMap::new();
    let mut divided: Vec<GateNetId> = Vec::new();
    for cell in &netlist.cells {
        let Some(&output) = cell.outputs.first() else {
            continue;
        };
        if let Some((clock, ratio)) = divider_of(cell) {
            made_from.insert(output, (clock, ratio));
            divided.push(output);
        } else if is_clock_buffer(cell) {
            made_from.insert(output, (cell.inputs[0], 1));
        }
    }
    let mut related: HashMap<GateNetId, Relation> = HashMap::new();
    for output in divided {
        // Up to the net nothing here makes, then down again with the
        // ratios multiplied: (net, what divides its source into it)
        let mut chain: Vec<(GateNetId, u32)> = Vec::new();
        let mut net = output;
        while let Some(&(source, ratio)) = made_from.get(&net) {
            if chain.len() > netlist.cells.len() {
                break;
            }
            chain.push((net, ratio));
            net = source;
        }
        let root = net;
        related.entry(root).or_insert(Relation { root, ratio: 1 });
        let mut ratio = 1u32;
        for &(net, step) in chain.iter().rev() {
            ratio = ratio.saturating_mul(step);
            related.entry(net).or_insert(Relation { root, ratio });
        }
    }
    if related.is_empty() {
        return related;
    }
    // Buffered copies of a related clock are that clock
    loop {
        let mut found = Vec::new();
        for cell in &netlist.cells {
            if !is_clock_buffer(cell) {
                continue;
            }
            let Some(&output) = cell.outputs.first() else {
                continue;
            };
            if let (Some(&relation), false) =
                (related.get(&cell.inputs[0]), related.contains_key(&output))
            {
                found.push((output, relation));
            }
        }
        if found.is_empty() {
            break;
        }
        related.extend(found);
    }
    related
}

#[cfg(test)]
mod tests {
    use super::*;
    use skalp_lir::gate_netlist::{CellId, GateNet};

    fn cell(id: u32, function: Option<CellFunction>, inputs: &[u32], outputs: &[u32]) -> Cell {
        let mut cell = Cell::new_comb(
            CellId(id),
            format!("C{id}"),
            "lib".into(),
            0.0,
            format!("top.c{id}"),
            inputs.iter().map(|&n| GateNetId(n)).collect(),
            outputs.iter().map(|&n| GateNetId(n)).collect(),
        );
        cell.function = function;
        cell
    }

    fn netlist(cells: Vec<Cell>, nets: u32) -> GateNetlist {
        let mut netlist = GateNetlist::new("top".into(), "lib".into());
        for n in 0..nets {
            netlist
                .nets
                .push(GateNet::new(GateNetId(n), format!("n{n}")));
        }
        netlist.cells = cells;
        netlist
    }

    #[test]
    fn frequencies_follow_pads_buffers_and_generators() {
        // pad -> n0 -> doubler -> n1 -> buffer -> n2; n3 has no known source
        let design = netlist(
            vec![
                cell(0, Some(CellFunction::InputPad), &[], &[0]),
                cell(1, None, &[0], &[1]),
                cell(2, Some(CellFunction::ClkBuf), &[1], &[2]),
                cell(3, Some(CellFunction::InputPad), &[], &[3]),
            ],
            4,
        );
        let targets = ClockTargets::derive(&design, 50.0, |cell, known| match cell.id.0 {
            0 => vec![(0, 25.0)],
            1 => known(cell.inputs[0]).map_or(vec![], |mhz| vec![(0, mhz * 2.0)]),
            _ => vec![],
        });
        assert_eq!(targets.mhz(GateNetId(0)), 25.0);
        assert_eq!(targets.mhz(GateNetId(1)), 50.0);
        assert_eq!(targets.mhz(GateNetId(2)), 50.0);
        assert_eq!(targets.mhz(GateNetId(3)), 50.0, "unknown source: default");
        assert!(!targets.per_net.contains_key(&GateNetId(3)));
    }

    /// A register the design divides a clock with relates the clock it
    /// makes to its own: through buffers, behind another divider and
    /// whatever the order of the cells. The made clock runs at its
    /// source's frequency over the ratio, also where the source's
    /// frequency is the default.
    #[test]
    fn divider_registers_relate_the_clocks_they_make() {
        let divider = |id: u32, clock: u32, output: u32, ratio: u32| {
            let mut cell = Cell::new_seq(
                CellId(id),
                format!("C{id}"),
                "lib".into(),
                0.0,
                format!("top.c{id}"),
                vec![GateNetId(output)],
                vec![GateNetId(output)],
                GateNetId(clock),
                None,
            );
            cell.function = Some(CellFunction::Dff);
            cell.parameters.insert(
                skalp_lir::gate_netlist::FF_TIMING_PARAM.to_string(),
                TimingException::DividesClock(ratio).param(),
            );
            cell
        };
        // pad -> n0 -> /4 -> n1 -> buffer -> n2 -> /2 -> n3, n0 -> buffer -> n6;
        // n4 (unknown source) -> /5 -> n5; pad -> n7 with no divider
        let design = netlist(
            vec![
                divider(3, 2, 3, 2),
                cell(2, Some(CellFunction::ClkBuf), &[1], &[2]),
                divider(1, 0, 1, 4),
                cell(0, Some(CellFunction::InputPad), &[], &[0]),
                divider(4, 4, 5, 5),
                cell(5, Some(CellFunction::ClkBuf), &[0], &[6]),
                cell(6, Some(CellFunction::InputPad), &[], &[7]),
            ],
            8,
        );
        let targets = ClockTargets::derive(&design, 50.0, |cell, _| match cell.id.0 {
            0 => vec![(0, 200.0)],
            6 => vec![(0, 80.0)],
            _ => vec![],
        });
        let mhz: Vec<f64> = (0..8).map(|n| targets.mhz(GateNetId(n))).collect();
        assert_eq!(mhz, [200.0, 50.0, 50.0, 25.0, 50.0, 10.0, 200.0, 80.0]);
        let relation = |net: u32| targets.related.get(&GateNetId(net)).copied();
        let of = |root: u32, ratio: u32| {
            Some(Relation {
                root: GateNetId(root),
                ratio,
            })
        };
        assert_eq!(
            (0..8).map(relation).collect::<Vec<_>>(),
            [
                of(0, 1),
                of(0, 4),
                of(0, 4),
                of(0, 8),
                of(4, 1),
                of(4, 5),
                of(0, 1),
                None
            ]
        );
        // Estimates that do not know the launching clock take the source's
        let fastest: Vec<f64> = (0..8)
            .map(|n| targets.fastest_launch_mhz(GateNetId(n)))
            .collect();
        assert_eq!(
            fastest,
            [200.0, 200.0, 200.0, 200.0, 50.0, 50.0, 200.0, 80.0]
        );

        // The time a path has, and the capturing clock's periods in it:
        // within a clock its period; between a clock and one made from it
        // the faster one's; between /4 and /8 the /4 period; between /6
        // and /4 two periods of the source; unrelated or unknown launch:
        // the capturing clock's period
        let period = |launch: Option<(u32, u32)>, capture: u32| {
            targets.path_period_ns(
                launch.map(|(root, ratio)| Relation {
                    root: GateNetId(root),
                    ratio,
                }),
                GateNetId(capture),
            )
        };
        assert_eq!(period(Some((0, 1)), 0), (5.0, 1.0));
        assert_eq!(period(Some((0, 1)), 1), (5.0, 4.0));
        assert_eq!(period(Some((0, 4)), 0), (5.0, 1.0));
        assert_eq!(period(Some((0, 4)), 2), (20.0, 1.0));
        assert_eq!(period(Some((0, 4)), 3), (20.0, 2.0));
        assert_eq!(period(Some((0, 8)), 1), (20.0, 1.0));
        assert_eq!(period(Some((0, 6)), 1), (10.0, 2.0));
        assert_eq!(period(Some((4, 1)), 1), (20.0, 1.0));
        assert_eq!(period(None, 3), (40.0, 1.0));
        assert_eq!(period(Some((0, 1)), 7), (12.5, 1.0));
    }
}
