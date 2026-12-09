//! Clocks a design makes for itself with a register
//!
//! A register whose output clocks other registers (`half = toggle as
//! clock`) is a clock source inside the design. Static timing needs to be
//! told of it (`create_generated_clock`), with the number of periods of
//! the register's own clock that one period of the made clock takes.
//!
//! [`settle`] finds these register bits in a whole design's LIR and
//! settles that number for each:
//!
//! - It is *measured* where the divider is closed: the register and the
//!   registers it depends on read nothing but each other, constants and
//!   their reset. The states are run from reset until they repeat, and the
//!   periods between rising edges of the bit are counted.
//! - A ratio the source declares (`'slow: 'fast / 4`: the frequencies of
//!   the made clock's signal and of the register's own clock, carried on
//!   the LIR signals) has to agree with the measured one: a constraint
//!   looser than the circuit lets every path on the made clock pass a
//!   check it would fail.
//! - A divider that cannot be measured (it reads a port, an enable from
//!   elsewhere) keeps what the source declares, and is taken to halve its
//!   clock where the source declares nothing: a register's output rises at
//!   most every second period.
//!
//! [`mark`] marks the registers alone, entity by entity
//! ([`TimingException::DividesClock`]), which keeps retiming from moving
//! a clock source in every flow.

use crate::gate_netlist::TimingException;
use crate::lir::{Lir, LirNode, LirOp, LirSignalId};
use crate::ncl_wants::eval_op;
use std::collections::{HashMap, HashSet};

/// A clock made by a register of the design.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MadeClock {
    /// The register bit, as its flip-flop's output net is named
    /// (`toggle`, `count[2]`)
    pub register: String,
    /// The clock signal the source declares for it (`half`), or the
    /// register bit's own name where its output is used as it is
    pub name: String,
    /// Periods of the register's clock in one period of the made clock
    pub ratio: u32,
    /// Whether `ratio` was measured on the divider's logic
    pub measured: bool,
}

/// Evaluations of one operation a measurement may spend
const WORK_LIMIT: usize = 50_000_000;
/// Clock periods a measurement runs for at most
const STEP_LIMIT: usize = 1 << 20;

/// A register bit that clocks other registers
struct Source {
    /// The register's node
    register: usize,
    bit: u32,
    /// The clock signal the source declares for it, when it does
    clock: Option<LirSignalId>,
    /// The ratio its declared frequency and that of the register's own
    /// clock give
    declared: Option<u32>,
}

fn is_copy(node: &LirNode) -> bool {
    matches!(node.op, LirOp::Buf { .. } | LirOp::Buffer { .. }) && node.inputs.len() == 1
}

/// The signals from `start` back through plain copies, `start` first
fn copies_back(lir: &Lir, driver: &HashMap<u32, usize>, start: LirSignalId) -> Vec<LirSignalId> {
    let mut chain = vec![start];
    let mut signal = start;
    for _ in 0..lir.nodes.len() {
        match driver.get(&signal.0).map(|&index| &lir.nodes[index]) {
            Some(node) if is_copy(node) => {
                signal = node.inputs[0];
                chain.push(signal);
            }
            _ => break,
        }
    }
    chain
}

/// The register bits of `lir` whose output reaches the clock of a
/// register through plain copies and the selection of the bit
fn sources(lir: &Lir, driver: &HashMap<u32, usize>) -> Vec<Source> {
    let constant = |signal: LirSignalId| match driver.get(&signal.0).map(|&i| &lir.nodes[i].op) {
        Some(LirOp::Constant { value, .. }) => Some(*value),
        _ => None,
    };
    // From a clock signal back to (register node, bit), with the signals
    // passed on the way
    let trace = |start: LirSignalId| -> Option<(usize, u32, Vec<LirSignalId>)> {
        let mut passed = Vec::new();
        let mut signal = start;
        let mut bit = 0u32;
        for _ in 0..=lir.nodes.len() {
            passed.push(signal);
            let index = *driver.get(&signal.0)?;
            let node = &lir.nodes[index];
            match &node.op {
                LirOp::Reg { width, .. } => return (bit < *width).then_some((index, bit, passed)),
                LirOp::RangeSelect { low, .. } => bit = bit.checked_add(*low)?,
                LirOp::BitSelect { .. } => {
                    let index = constant(*node.inputs.get(1)?)?;
                    bit = bit.checked_add(u32::try_from(index).ok()?)?;
                }
                _ if is_copy(node) => {}
                _ => return None,
            }
            // One bit is followed: a wider signal on the way is the
            // register read whole, of which the clock is bit 0 only when
            // nothing selects
            signal = *node.inputs.first()?;
        }
        None
    };
    let hz_of = |clock: Option<LirSignalId>| {
        copies_back(lir, driver, clock?)
            .into_iter()
            .find_map(|signal| lir.signals[signal.0 as usize].clock_hz)
    };

    let mut found: Vec<Source> = Vec::new();
    for node in &lir.nodes {
        if !matches!(node.op, LirOp::Reg { .. }) {
            continue;
        }
        let Some(start) = node.clock else { continue };
        if lir.signals[start.0 as usize].width != 1 {
            continue;
        }
        let Some((register, bit, passed)) = trace(start) else {
            continue;
        };
        if found.iter().any(|s| s.register == register && s.bit == bit) {
            continue;
        }
        // The clock signal nearest the register names the clock
        let clock = passed
            .iter()
            .rev()
            .copied()
            .find(|signal| lir.signals[signal.0 as usize].is_clock);
        let made_hz = passed
            .iter()
            .rev()
            .find_map(|signal| lir.signals[signal.0 as usize].clock_hz);
        let own_hz = hz_of(lir.nodes[register].clock);
        // A domain made from another has its frequency in whole hertz
        // (a third of 100 MHz is 33,333,333 Hz): the ratio is the whole
        // number that rounding down explains
        let declared = match (own_hz, made_hz) {
            (Some(own), Some(made)) if made > 0 => {
                let ratio = own / made;
                (ratio >= 2 && own / ratio == made)
                    .then(|| u32::try_from(ratio).ok())
                    .flatten()
            }
            _ => None,
        };
        found.push(Source {
            register,
            bit,
            clock,
            declared,
        });
    }
    found
}

fn driver_of(lir: &Lir) -> HashMap<u32, usize> {
    lir.nodes
        .iter()
        .enumerate()
        .map(|(index, node)| (node.output.0, index))
        .collect()
}

/// Put `ratio` on the register that makes a clock, unless the source
/// gives the register an exception of its own.
fn mark_register(lir: &mut Lir, register: usize, ratio: u32) {
    let output = lir.nodes[register].output;
    let slot = &mut lir.signals[output.0 as usize].timing_exception;
    if slot.is_none() {
        *slot = Some(TimingException::DividesClock(ratio));
    }
}

/// Mark the registers of one entity that make a clock, with the ratio the
/// source declares (two where it declares none), so that no pass moves
/// them. [`settle`] sets the ratios the timing constraints are written
/// from, on the whole design.
pub fn mark(lir: &mut Lir) {
    let driver = driver_of(lir);
    // A register with several bits used as clocks carries the smallest
    // ratio: the fastest of the clocks it makes
    let mut ratios: Vec<(usize, u32)> = Vec::new();
    for source in sources(lir, &driver) {
        let ratio = source.declared.unwrap_or(2);
        match ratios
            .iter_mut()
            .find(|(register, _)| *register == source.register)
        {
            Some((_, least)) => *least = (*least).min(ratio),
            None => ratios.push((source.register, ratio)),
        }
    }
    for (register, ratio) in ratios {
        mark_register(lir, register, ratio);
    }
}

/// Find the register bits that make clocks in a whole design and settle
/// each one's ratio. Fails where the source declares a ratio the divider
/// does not have.
pub fn settle(lir: &mut Lir) -> Result<Vec<MadeClock>, Vec<String>> {
    let driver = driver_of(lir);
    let mut made = Vec::new();
    let mut registers = Vec::new();
    let mut problems = Vec::new();
    for source in sources(lir, &driver) {
        let node = &lir.nodes[source.register];
        let signal = &lir.signals[node.output.0 as usize];
        // As the flip-flop's output net is named
        let register = if signal.width == 1 {
            signal.name.clone()
        } else {
            format!("{}[{}]", signal.name, source.bit)
        };
        let name = match source.clock {
            Some(clock) => lir.signals[clock.0 as usize].name.clone(),
            None => register.clone(),
        };
        let measured = measure(lir, &driver, source.register, source.bit);
        let ratio = match (source.declared, measured) {
            (Some(declared), Some(measured)) if declared != measured => {
                problems.push(format!(
                    "the clock `{name}` is declared {declared} times slower than the clock of \
                     the register `{register}` that makes it, but that register divides its \
                     clock by {measured}: declare the clock's domain as that clock \
                     `/ {measured}`, or build the divider for {declared}"
                ));
                continue;
            }
            (_, Some(measured)) => measured,
            (Some(declared), None) => declared,
            (None, None) => 2,
        };
        registers.push((source.register, ratio));
        made.push(MadeClock {
            register,
            name,
            ratio,
            measured: measured.is_some(),
        });
    }
    if !problems.is_empty() {
        return Err(problems);
    }
    for (register, ratio) in registers {
        mark_register(lir, register, ratio);
    }
    Ok(made)
}

/// What a signal of a divider's logic is, for its simulation
enum Value {
    /// A register of the divider: its position in the state
    State(usize),
    /// A reset of one of its registers, held at one level
    Reset,
    /// Combinational logic: its node
    Logic(usize),
}

/// The divider around the register at node `register`, when it is closed
struct Divider<'a> {
    lir: &'a Lir,
    /// Its registers; the first makes the clock
    registers: Vec<usize>,
    sources: HashMap<u32, Value>,
    /// Its combinational nodes, inputs before readers
    order: Vec<usize>,
}

impl<'a> Divider<'a> {
    fn around(lir: &'a Lir, driver: &HashMap<u32, usize>, register: usize) -> Option<Self> {
        let resets: HashSet<u32> = lir.resets.iter().map(|s| s.0).collect();
        let clock_root = |node: &LirNode| -> Option<u32> {
            copies_back(lir, driver, node.clock?).last().map(|s| s.0)
        };
        let clock = clock_root(&lir.nodes[register])?;

        let mut divider = Divider {
            lir,
            registers: Vec::new(),
            sources: HashMap::new(),
            order: Vec::new(),
        };
        // Depth first from the register, so that a node comes after all
        // it reads; (signal, whether its inputs are done)
        let mut stack: Vec<(LirSignalId, bool)> = Vec::new();
        let add_register = |divider: &mut Divider,
                            stack: &mut Vec<(LirSignalId, bool)>,
                            index: usize|
         -> Option<()> {
            let node = &lir.nodes[index];
            if clock_root(node)? != clock || lir.signals[node.output.0 as usize].width > 64 {
                return None;
            }
            divider
                .sources
                .insert(node.output.0, Value::State(divider.registers.len()));
            divider.registers.push(index);
            let LirOp::Reg {
                has_enable,
                has_reset,
                ..
            } = node.op
            else {
                return None;
            };
            stack.push((*node.inputs.first()?, false));
            if has_enable {
                stack.push((*node.inputs.get(1)?, false));
            }
            if has_reset {
                if let Some(reset) = node.reset {
                    // The register's reset pin: whatever drives it, it is
                    // not asserted while the divider runs
                    divider.sources.entry(reset.0).or_insert(Value::Reset);
                }
            }
            Some(())
        };
        add_register(&mut divider, &mut stack, register)?;
        while let Some((signal, done)) = stack.pop() {
            if done {
                divider.order.push(driver[&signal.0]);
                continue;
            }
            if divider.sources.contains_key(&signal.0) {
                continue;
            }
            if lir.signals[signal.0 as usize].width > 64 {
                return None;
            }
            if resets.contains(&signal.0) {
                divider.sources.insert(signal.0, Value::Reset);
                continue;
            }
            // A port or an undriven signal: the divider is not closed
            let index = *driver.get(&signal.0)?;
            let node = &lir.nodes[index];
            match node.op {
                LirOp::Reg { .. } => add_register(&mut divider, &mut stack, index)?,
                LirOp::Latch { .. } => return None,
                _ => {
                    divider.sources.insert(signal.0, Value::Logic(index));
                    stack.push((signal, true));
                    for &input in &node.inputs {
                        stack.push((input, false));
                    }
                }
            }
        }
        Some(divider)
    }

    /// The registers' values a period after `state`, with every reset at
    /// `reset_level`; `None` where an operation is not modelled
    fn step(&self, state: &[u64], reset_level: u64) -> Option<Vec<u64>> {
        let mut values: HashMap<u32, u64> = HashMap::with_capacity(self.sources.len());
        for (signal, source) in &self.sources {
            match source {
                Value::State(position) => {
                    values.insert(*signal, state[*position]);
                }
                Value::Reset => {
                    values.insert(*signal, reset_level);
                }
                Value::Logic(_) => {}
            }
        }
        for &index in &self.order {
            let node = &self.lir.nodes[index];
            let mut args = Vec::with_capacity(node.inputs.len());
            for input in &node.inputs {
                args.push((
                    *values.get(&input.0)?,
                    self.lir.signals[input.0 as usize].width,
                ));
            }
            let width = self.lir.signals[node.output.0 as usize].width;
            values.insert(node.output.0, eval_op(&node.op, &args)? & mask(width));
        }
        let mut next = Vec::with_capacity(state.len());
        for (position, &index) in self.registers.iter().enumerate() {
            let node = &self.lir.nodes[index];
            let LirOp::Reg {
                width,
                has_enable,
                has_reset,
                reset_value,
                ..
            } = node.op
            else {
                return None;
            };
            let mut value = *values.get(&node.inputs.first()?.0)?;
            if has_enable && values.get(&node.inputs.get(1)?.0)? & 1 == 0 {
                value = state[position];
            }
            // The reset pin is asserted high, whatever level its port has
            if has_reset {
                if let Some(reset) = node.reset {
                    let asserted = match self.sources.get(&reset.0) {
                        Some(Value::Reset) => false,
                        _ => values.get(&reset.0)? & 1 == 1,
                    };
                    if asserted {
                        value = reset_value.unwrap_or(0);
                    }
                }
            }
            next.push(value & mask(width));
        }
        Some(next)
    }

    /// Where the registers start: at their reset value, or the value they
    /// power up with
    fn start(&self) -> Vec<u64> {
        self.registers
            .iter()
            .map(|&index| {
                let node = &self.lir.nodes[index];
                let signal = &self.lir.signals[node.output.0 as usize];
                match node.op {
                    LirOp::Reg {
                        has_reset: true,
                        reset_value,
                        width,
                        ..
                    } => reset_value.unwrap_or(0) & mask(width),
                    _ => signal.initial.unwrap_or(0) & mask(signal.width),
                }
            })
            .collect()
    }

    /// The periods between rising edges of `bit` of the first register once the
    /// states repeat, when they are evenly spaced
    fn period(&self, bit: u32, reset_level: u64) -> Option<u32> {
        let steps = STEP_LIMIT.min(WORK_LIMIT / (self.order.len() + self.registers.len()).max(1));
        let mut visited: HashMap<Vec<u64>, usize> = HashMap::new();
        let mut outputs: Vec<bool> = Vec::new();
        let mut state = self.start();
        let first_repeat = loop {
            if let Some(&earlier) = visited.get(&state) {
                break earlier;
            }
            if outputs.len() >= steps {
                return None;
            }
            visited.insert(state.clone(), outputs.len());
            outputs.push((state[0] >> bit) & 1 == 1);
            state = self.step(&state, reset_level)?;
        };
        let cycle = &outputs[first_repeat..];
        let rises = (0..cycle.len())
            .filter(|&i| cycle[i] && !cycle[(i + cycle.len() - 1) % cycle.len()])
            .count();
        if rises == 0 || !cycle.len().is_multiple_of(rises) {
            return None;
        }
        let period = cycle.len() / rises;
        let even = (0..cycle.len()).all(|i| cycle[i] == cycle[(i + period) % cycle.len()]);
        if even {
            u32::try_from(period).ok()
        } else {
            None
        }
    }
}

/// The ratio of the divider around `bit` of the register at node
/// `register`, when it is closed and that bit is a regular clock
fn measure(lir: &Lir, driver: &HashMap<u32, usize>, register: usize, bit: u32) -> Option<u32> {
    let divider = Divider::around(lir, driver, register)?;
    // A reset port read by the logic itself (`if (rst) ...` kept as a
    // multiplexer) is held at the level at which the divider runs: low
    // for a reset asserted high, high for one asserted low
    match (divider.period(bit, 0), divider.period(bit, 1)) {
        (Some(low), Some(high)) if low != high => None,
        (Some(ratio), _) | (None, Some(ratio)) => Some(ratio),
        (None, None) => None,
    }
}

fn mask(width: u32) -> u64 {
    if width >= 64 {
        u64::MAX
    } else {
        (1u64 << width) - 1
    }
}
