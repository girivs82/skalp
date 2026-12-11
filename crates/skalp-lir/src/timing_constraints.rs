//! Timing constraints of a design, as its source declares them
//!
//! A clock port's period comes from its domain (`<'clk: 100MHz>`); domains
//! made from one another (`'slow: 'fast / 2`) keep a fixed phase and are
//! timed together, and all others are asynchronous. A data port's delay
//! outside the design comes from its `@ { input_delay: ... }` block or the
//! entity's `constraint timing { io_delay: ... }`, against the clock of the
//! port's domain. [`crate::pdk_netlist::write_sdc`] writes them for the
//! tools that read the netlist.

use indexmap::IndexMap;
use skalp_frontend::hir::{DelayAmount, IoDelay};
use skalp_mir::mir::{DataType, Module};

/// Share of the clock period the world outside the design takes on each
/// data port that declares nothing: an input arrives that long after its
/// clock edge, and an output is needed that long before the next. The
/// design has the rest. What is really outside is not known then, and a
/// port without any delay is a path no tool checks; a fifth of the period
/// is the default of the open flows (LibreLane's `IO_DELAY_CONSTRAINT`).
pub const IO_DELAY_SHARE_OF_PERIOD: f64 = 0.2;

/// A clock port and what its domain says of it.
#[derive(Debug, Clone, PartialEq)]
pub struct ClockConstraint {
    /// The clock port's name
    pub port: String,
    /// Its period, when its domain gives a frequency
    pub period_ps: Option<f64>,
    /// Clocks of one group keep a fixed phase (one is made from another);
    /// clocks of different groups are asynchronous
    pub group: usize,
}

/// A data port's declared timing.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct PortConstraint {
    /// The clock port of the port's domain, when it has one
    pub clock: Option<String>,
    pub input_delay: Option<IoDelay>,
    pub output_delay: Option<IoDelay>,
    /// The port does not change while the design runs
    pub is_static: bool,
    /// How long an input's edge takes at the port, in picoseconds
    pub input_transition_ps: Option<f64>,
}

/// The timing constraints of a design's top entity.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct TimingConstraints {
    /// Its clock ports
    pub clocks: Vec<ClockConstraint>,
    /// Its other ports that declare a clock, a delay or `static`, by name
    pub ports: IndexMap<String, PortConstraint>,
    /// The period of a clock whose domain gives no frequency (from the
    /// command line)
    pub fallback_period_ps: Option<f64>,
    /// The clocks the design makes with a register, by the name of that
    /// register's output net (from [`crate::clock_dividers::settle`]).
    /// A register found clocking others that has no entry is named after
    /// its net and divides by what its flip-flop says, or two.
    pub made_clocks: IndexMap<String, crate::clock_dividers::MadeClock>,
    /// The library cell taken to drive every input that does not say how
    /// sharp its edge is (from the command line: a cell's name belongs to
    /// a library, not to the design). With neither, an input is a perfect
    /// source: a clean step, however much it has to drive.
    pub driving_cell: Option<String>,
}

impl TimingConstraints {
    /// Every clock at one period, and nothing declared on any port.
    pub fn uniform(period_ps: f64) -> Self {
        Self {
            fallback_period_ps: Some(period_ps),
            ..Self::default()
        }
    }

    /// With the library cell that drives the inputs which do not say how
    /// sharp their edges are.
    pub fn with_driving_cell(mut self, cell: Option<String>) -> Self {
        self.driving_cell = cell;
        self
    }

    /// With the clocks the design makes for itself, as settled on its
    /// logic.
    pub fn with_made_clocks(mut self, made: &[crate::clock_dividers::MadeClock]) -> Self {
        self.made_clocks = made
            .iter()
            .map(|clock| (clock.register.clone(), clock.clone()))
            .collect();
        self
    }

    /// What the top module declares. `fallback_period_ps` is the period of
    /// clocks whose domain gives no frequency.
    pub fn from_module(top: &Module, fallback_period_ps: Option<f64>) -> Self {
        // A clock port's domain is named by its lifetime; VHDL names it
        // after the clock signal itself
        let domain_of = |port: &skalp_mir::mir::Port| {
            let by_lifetime = port
                .clock_domain_name
                .as_ref()
                .and_then(|name| top.clock_domains.iter().find(|d| d.name == *name));
            by_lifetime.or_else(|| top.clock_domains.iter().find(|d| d.name == port.name))
        };
        // The domain a clock is ultimately made from names its group
        let root_of = |start: &str| {
            let mut name = start.to_string();
            for _ in 0..=top.clock_domains.len() {
                let source = top
                    .clock_domains
                    .iter()
                    .find(|d| d.name == name)
                    .and_then(|d| d.derived_from.as_ref())
                    .map(|relation| relation.source.clone());
                match source {
                    Some(source) => name = source,
                    None => break,
                }
            }
            name
        };

        let mut roots: Vec<String> = Vec::new();
        let mut clocks = Vec::new();
        for port in &top.ports {
            if !matches!(port.port_type, DataType::Clock { .. }) {
                continue;
            }
            let domain = domain_of(port);
            // A clock port of no named domain is a group of its own
            let root = match (&port.clock_domain_name, domain) {
                (Some(name), _) => root_of(name),
                (None, Some(domain)) => root_of(&domain.name),
                (None, None) => format!("port {}", port.name),
            };
            let group = roots.iter().position(|r| *r == root).unwrap_or_else(|| {
                roots.push(root);
                roots.len() - 1
            });
            clocks.push(ClockConstraint {
                port: port.name.clone(),
                period_ps: domain
                    .and_then(|d| d.frequency_hz)
                    .filter(|hz| *hz > 0)
                    .map(|hz| 1e12 / hz as f64),
                group,
            });
        }

        let clock_ports: Vec<&skalp_mir::mir::Port> = top
            .ports
            .iter()
            .filter(|p| matches!(p.port_type, DataType::Clock { .. }))
            .collect();
        let mut ports = IndexMap::new();
        for port in &top.ports {
            if matches!(port.port_type, DataType::Clock { .. }) {
                continue;
            }
            let clock = match &port.clock_domain_name {
                Some(domain) => clock_ports
                    .iter()
                    .find(|c| c.clock_domain_name.as_ref() == Some(domain))
                    .map(|c| c.name.clone()),
                None => match clock_ports.as_slice() {
                    [only] => Some(only.name.clone()),
                    _ => None,
                },
            };
            let timing = port
                .physical_constraints
                .as_ref()
                .and_then(|c| c.timing.as_ref());
            // A port of an entity with one clock that declares nothing is
            // left to the netlist: it may reach no register at all
            if timing.is_none() && port.clock_domain_name.is_none() {
                continue;
            }
            ports.insert(
                port.name.clone(),
                PortConstraint {
                    clock,
                    input_delay: timing.and_then(|t| t.input_delay),
                    output_delay: timing.and_then(|t| t.output_delay),
                    is_static: timing.is_some_and(|t| t.is_static),
                    input_transition_ps: timing.and_then(|t| t.input_transition_ps),
                },
            );
        }

        Self {
            clocks,
            ports,
            fallback_period_ps,
            made_clocks: IndexMap::new(),
            driving_cell: None,
        }
    }

    /// The period of the clock on `port`: its domain's, or the fallback.
    pub fn period_ps(&self, port: &str) -> Option<f64> {
        self.clocks
            .iter()
            .find(|c| c.port == port)
            .and_then(|c| c.period_ps)
            .or(self.fallback_period_ps)
    }

    /// The group of the clock on `port`, when the source declares the port
    /// a clock.
    pub fn group(&self, port: &str) -> Option<usize> {
        self.clocks.iter().find(|c| c.port == port).map(|c| c.group)
    }

    /// The shortest period any clock has: what the logic must fit.
    pub fn tightest_period_ps(&self) -> Option<f64> {
        let declared = self.clocks.iter().filter_map(|c| c.period_ps);
        // The fallback counts when some clock takes it, or none is declared
        let fallback = self.fallback_period_ps.filter(|_| {
            self.clocks.is_empty() || self.clocks.iter().any(|c| c.period_ps.is_none())
        });
        declared.chain(fallback).min_by(f64::total_cmp)
    }

    /// Whether the fallback period is given but no clock takes it
    pub fn fallback_is_unused(&self) -> bool {
        self.fallback_period_ps.is_some()
            && !self.clocks.is_empty()
            && self.clocks.iter().all(|c| c.period_ps.is_some())
    }

    /// The declared constraint of the port a port net belongs to: the
    /// netlist has a net per bit (`data[3]`), the source a port (`data`).
    pub fn port(&self, net_name: &str) -> Option<&PortConstraint> {
        self.ports.get(net_name).or_else(|| {
            let (base, rest) = net_name.rsplit_once('[')?;
            rest.strip_suffix(']')?.parse::<usize>().ok()?;
            self.ports.get(base)
        })
    }
}

/// The default delay of a port that declares none
pub fn default_io_delay() -> IoDelay {
    IoDelay::exactly(DelayAmount::ShareOfPeriod(IO_DELAY_SHARE_OF_PERIOD))
}
