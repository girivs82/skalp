# Changelog

All notable changes to SKALP will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- **Lattice Nexus (CertusPro-NX) backend** — native synthesis,
  place and route, bitstream and JTAG programming, verified on silicon
  - CCU2 carry chains, 5-input LUTs, clock-enable flip-flops, DSP tiling for
    wide multiplies, distributed RAM (DPR16X4), block RAM and large RAM (LRAM)
  - I/O from the device's own data: bank voltages, VREF rails and generators,
    on-die termination, LVSTL and differential pads, DDR hard blocks, edge
    clocks and PLL placement, ADC
  - Hard PCIe controller and SERDES quads
  - On-chip logic analyzer (`synth --debug`, `skalp debug`), debug scan of
    async blocks (`skalp scan`) and host UART (`skalp uart`)
- **Place and route** — deterministic, timing-driven and routability-driven
  placement (measured connection delays, congestion-aware annealing,
  high-fanout and wide-LUT replication, floorplan regions), a timing-driven
  router with measured lookahead and kept routes across restarts, a balanced
  preset, and large designs placed and routed in minutes
- **Static timing** — per-clock frequencies, clock skew and uncertainty, a
  fast-corner hold check, DDR-aware paths, and quasi-static registers and
  synchronizer stages as timing exceptions
- **LPDDR4** — DFI controller, write training and a Nexus PHY that run at
  1066 Mbps on silicon, with a behavioural PHY and channel model
- **Self-timed (NCL / bundled-data) blocks** — async instances under clocked
  parents, stream channels with arbiters and clocked endpoints, `taken`/`ready`,
  registered wants, LUT latches for block state, matched delays fitted to
  routing across corners, late-arrival detectors, and per-die calibration
  with path rings (`skalp path-rings`), delay taps and power-up tap selection
- **Timed simulation** — event-driven gate simulation with routed delays from
  every FPGA family (`skalp timed-sim`), `--skew`/`--jitter` sensitivity
  runs, a switching-energy estimate, vendor primitive models for gate-level
  simulation, and one front end shared with the cycle simulator
- **`#[pipeline]`** — pipelines entities with retiming, across entity
  boundaries and again after placement, with a lock file for the chosen
  latencies
- **Board declarations** — bind ports to board pins in the source
- **Associated constants** on traits and impls
- **`skalp lint`** — unused and undriven signals, multiple drivers, silent
  truncation and long logic paths
- **Renamed imports** — `use module::Name as Alias`
- **Verification layer** — SVA sequences and properties, `formal` blocks and
  covergroups (with array bins) emitted as SystemVerilog, sv-hir, VHDL (PSL
  comments) and skalp; top-level immediate checks become `assert final`
- **Git dependencies** — git and path packages resolve transitively, commits
  are pinned in `skalp.lock`, `use dep::Name` imports from them,
  `skalp add --git/--path` and `skalp update` manage them, and
  `SKALP_OFFLINE=1` builds from the cache only
- The standard library is embedded in the compiler
- **Placement on an open PDK's standard cells** — `skalp build -t gates`
  with a Liberty `--library` and the PDK's LEF files (`--lef`) places the
  netlist into rows and writes `design_placed.def` for the PDK's own tools:
  floorplan with well taps (`--tap-cell`, `--tap-distance`) and edge pins,
  global placement, legalization and wirelength refinement, checked legal
  before it is written. `skalp check-placement` checks and measures any
  DEF placement; `skalp place-def` places the cells of another tool's
  floorplan
- **Load repair after placement** — with `--lef`, a net that loads its
  driver beyond a clean transition (Liberty transition tables and
  `max_capacitance`, pin loads plus wire capacitance from the LEF) gets a
  stronger driver of the same function or, where no size will do, buffers
  placed among the readers they drive. The Verilog, SDC and DEF are written
  after the repair. `--max-slew <ns>` sets the target (default: half the
  library's `default_max_transition`); `--no-repair` places the netlist as
  synthesized. Clock nets are left for the clock tree
- **Wire capacitance before routing, from the PDK's extraction rules** —
  `--extraction-rules <file>` (OpenRCX format) weighs each net's wire from
  its tree over the placed pins, the routing layers above the cells' pins,
  and the expected distance to neighbouring wires given how full the
  tracks are around it, with nothing fitted to routed designs.
  `skalp check-placement --wire-report nets.csv` writes the estimate per
  net
- **Timing analysis of the placed netlist** — with `--lef`, every path is
  timed from the library's delay, transition and setup/hold tables, pin
  loads, and wire resistance and capacitance estimated from the placement
  (Elmore delay over each net's tree), against the clocks, port delays and
  exceptions the source declares (the same ones `design.sdc` states):
  related and divided clocks, multicycle, max-delay and false paths,
  recovery and removal of asynchronous resets. Writes `design_timing.rpt`
  (worst paths), `design_timing.csv` (every end) and `design_placed.spef`
  (the estimated wires, for other timing tools)
- **One analytical placement core for FPGAs and standard cells** — the
  FPGA placer and the standard-cell placer were the same method written
  twice. The nets as springs (clique or star, and bound-to-bound), the
  solver, the rounds that pull a placement for the least wire and a spread
  placement together, and the weight a net gains with its timing
  criticality are now `skalp_place_route::analytic`, and both placers are
  built on it. What differs stays with each target: what it has room for
  (BELs per tile, row area), making a placement legal, timing and routing.
  FPGA placements are unchanged
- **Timing-driven placement on a PDK** — when the placement for the least
  wire fails a setup check, the design is
  placed again with every net weighed by how close its timing slack is to
  the worst, for up to eight rounds or until timing is met, and the
  placement with the best measured timing is kept (never worse than the
  first). A design that meets its timing keeps the shortest wires.
  `--no-timing-driven` turns it off
- **Clock trees on a PDK** — after placement each clock net becomes a
  tree of buffers, even by construction: its pins are halved by position
  to the same depth everywhere, every group of a level gets the same
  buffer cell within the transition limit, and a clock port drives one
  buffer. The buffers are legalized into the rows and written to the
  netlist and the DEF. Timing analysis then follows each clock through
  its tree (late and early arrival and transition at every clock pin) and
  reports latency and skew; `design.sdc` gains `set_propagated_clock`.
  `--clock-buffer` names the library's clock buffers, `--max-clock-slew`
  the clocks' own transition limit, `--no-clock-tree` keeps ideal clocks.
  Trees are as light as the limit allows, and are built again tighter
  only when a setup or hold check fails with them
- **Hold repair on a PDK** — where data comes too early for the
  flip-flop that reads it once the clocks are in their trees, delay is
  added in front of a cell input on its path: where no other way into
  the end is as early, for several ends at once where their inputs are
  on one net, and never more than an input has to spare against its
  setup checks. With a margin, the checks that fail outright come
  first. The delay is a row of the cells that take the least area
  for it (a row that several inputs share ends in a cell that drives
  them with an edge no slower than they had), from the library's buffers and the delay cells `--hold-buffer`
  names; the cells are legalized into the rows and the design timed
  again, round by round. A round that fails a setup check, or crowds the
  rows so that hold is no better, is taken back. `--hold-margin` asks
  for room beyond the check, `--no-hold-repair` turns it off
- **Timing from the routes on a PDK** — once the nets are routed, the
  design is timed again with every net's wire as its route lays it: the
  stretches on each layer from the driver to each pin, the resistance of
  the vias (the technology LEF's cut `RESISTANCE`), and capacitance to
  what lies on the tracks beside it once the routed stretches are given
  tracks, and to what the routes put under and over it. Global routing
  now prices a via as the track its pads take, not as a whole step of
  wire: routes no longer go round to save vias. Within its grid cells a
  routed wire is laid as short as its route allows: pins join the
  nearest stretch passing by, and a stretch that passes no pin hugs the
  side of its grid cells nearest what it joins. A routed wire also has
  the capacitance the extraction rules give it to the wires running the
  same way on the layers under it (their `DIAGUNDER` tables), which is
  much of what a wire on the upper layers weighs. The
  timing report is then of the routed wires, with the figures from
  before routing beside it; `design_routed.spef` holds the wires and
  `design_routed_wires.csv` what each comes to
- **A power grid on a PDK** — the floorplan lays supply and ground over
  the rows: the cells' rails, straps across them on the upper layers
  (sky130: met4 and met5), and vias wherever a strap crosses a rail or a
  strap of its net, sized from the technology LEF's cut rules. Written
  to the DEF as special nets with their vias and a pin each, read back
  from a DEF that has one, and counted as metal in the way of routing.
  `--power-strap-pitch`, `--power-strap-width`, `--no-power-grid`
- **A library's `slew_derate_from_library` is applied** — a library may
  state a transition time as the time between its thresholds divided
  by a factor (gf180mcu: 30% to 70%, divided by 0.5; sky130: 1). The
  edge a wire had shaped was taken as measured and the cells' tables
  read with it, too sharp by that factor: on gf180mcu's ALU the first
  gate behind an input port came out 47 ps early against OpenSTA. Wire
  delay, the edge at a pin, what a driver sees of its net and clock
  trees now state transitions as the library does. Libraries with a
  factor of 1 are timed as before
- **Wires are covered, and weigh on the wire above, as extraction
  counts it** — against OpenRCX on gf180mcu a routed wire on Metal3 came
  out 9 to 11% light, and the slowest nets 1.5% fast. What a wire has
  under and over it was taken as the share of the area the next layers'
  metal takes up. A wire that crosses now keeps the whole of its track
  (a pitch, not its width), a rail or strap every track it touches, a
  wire that runs the same way none, and the cells' own metal none. The
  steps a detailed router draws from one track to the next, which run
  the same way as the wires of the layer over them, now weigh on those
  wires by the rules' diagonal tables. Against OpenRCX, Metal3 is then
  2 to 5% light on gf180mcu, the slowest nets within 1%, and a design's
  wires together 1 to 4% heavier (on sky130 2 to 9%), the safe side:
  what is over is the metal of via pads and patches, which the
  extractor gives nothing
- **Hold repair says when the rows had no room** — the report went by
  the last round alone, and a last round held to fewer cells than the
  rows would take said nothing of room: a repair that had run out of it
  rounds before was reported as short for no reason. It now goes by the
  last round that had all the free room to use
- **No wire runs under two vias of its own net** — a pin below the
  routing layers and between two tracks is reached through two vias on
  each other, whose pad between them is on no place of the routing
  grid. A net's first way, which begins on such a pair, could come down
  beside it and run along the track through where it stands: joined to
  the net twice there, a ring of wire (one net of sky130's ALU with a
  3.0 ns hold margin, 0.17 um of met2). A way now keeps off the spots
  where its net has two vias on each other, the pair it began on
  included
- **IHP SG13G2** — the ASIC flow runs on a third open PDK, IHP's
  130 nm `sg13g2_stdcell`. What it lacked: (1) the library has no
  flip-flop without a reset, and its import was refused; a register
  without a reset is now a flip-flop with one whose reset pin is held
  off by a tie cell of its own, and a reset pin left open fails the
  netlist check. (2) The technology LEF writes keywords in mixed case
  and gives cut layers no `WIDTH` (taken from the vias' cuts now).
  (3) The cell LEF marks no pin `USE CLOCK`, so a clock net was
  repaired as a data net; clock nets are found from the library's
  clock pins too. (4) Many pins are smaller than any via's pad (0.16
  um wide under a cut of 0.19): the cut now stands inside such a pin
  and the pad reaches beyond it, as metal of the net that keeps the
  layer's spacing; lone pads between stacked vias are lengthened to
  the least area in any split the manufacturing grid allows. (5) Its
  antenna rules are cumulative (`ANTENNACUM...`): they are read, and
  a gate's ratios are added up over the layers as OpenROAD adds them;
  a gate over a cumulative limit is reported, not repaired. (6) Its
  library gives every pin a range of capacitance
  (`rise_capacitance_range`, `fall_capacitance_range`): the latest
  arrivals are timed with the most and the earliest with the least,
  as OpenSTA does. With the one figure between, setup slack was up to
  0.45 ns better than OpenSTA's on the same wires (ALU: 1.307 against
  0.859 ns after extraction), and three nets were over the transition
  limit by 0.03 to 0.04 ns. (7) `--fill-cell` fills the sites no cell
  stands on once the wires are drawn: KLayout reported the n-well gap
  of every single free site between two cells (rule NW.b). (8) A
  power strap is drawn on over a via's pad that reaches beyond its
  end where the pad is narrower than the layer's least width (rule
  TM1.a on TopMetal1, at one end of every strap). At 100 MHz with
  clocks built to 0.15 ns and the rows filled, measured with the open
  tools: all five example designs are equivalent to their RTL (Yosys)
  with no opens or shorts (Magic); KLayout's main, minimal, maximal
  and antenna decks, Magic's rules and OpenROAD's router and placement
  checks leave no mark on any of them (the density rules aside, which
  want metal fill that this flow does not add); OpenROAD's
  `check_antennas` finds nothing, and with the limits divided by 4,
  16 and 64 it and this flow's check list the same 20, 737 and 4401
  gates at the same ratios. Setup / hold slack on the drawn wires,
  and after OpenRCX and OpenSTA: counter 7.651 / 0.291 ns (7.651 /
  0.297), clock domain crossing 6.708 / 0.256 (6.709 / 0.262), FIFO
  6.046 / 0.247 (6.046 / 0.262), hierarchical ALU 1.370 / 2.046
  (1.359 / 2.044), ALU 0.705 / 2.020 (0.693 / 2.020): setup within
  12 ps, capacitance within 0.9% in total, every clock within 0.12 ns
  at its flip-flops. The layouts of the 14 sky130 and 5 gf180mcu
  builds are the same byte for byte
- **Clock paths that launch and reading share** — with a library that
  gives its pins a range of capacitance (IHP's), a clock's edge can be
  at a pin of its tree later than its earliest, and a check set the
  latest of the launching edge against the earliest of the reading
  edge (or the other way round) over the whole of both ways, the part
  they have in common too. What the two are apart at the last pin both
  pass is now taken out of each check, by OpenSTA's rule (clock
  reconvergence pessimism removal: the lesser of the two edges' spread
  there; through a clock a register makes, on into its master's
  tree). The data launched behind each net of a tree is followed on
  its own for that, only where a clock has any spread: with sky130's
  and gf180mcu's libraries nothing changes (all 19 layouts and timing
  reports the same byte for byte). On IHP at 100 MHz hold slack is
  0.297, 0.262 and 0.261 ns on the counter, the synchronizer and the
  FIFO where it was 0.291, 0.256 and 0.247: the 5.4, 5.7 and 14.5 ps
  that OpenSTA on extracted wires had it better by. The ALUs' worst
  paths start at input ports, which share nothing with the clock, and
  keep their slack. `design_timing.rpt` says on each worst path how
  much was taken out. A flip-flop that reads its own data shares the
  clock with itself down to its own pin, more than with another behind
  the same buffer: beside each arrival the best of another flip-flop's
  data is kept, and an end is checked against both. Measured against
  OpenSTA end by end (first version, which took a flip-flop's own data
  only as far as the buffer): what is taken out is within 0.3 ps of
  OpenSTA's between two flip-flops, and was up to 3.3 ps short for a
  flip-flop's own data; hold slack over all ends is within 0.4 ps on
  the counter and the synchronizer, and on the FIFO the median end is
  1.1 ps strict where it was 16.1, with 3 of 178 ends more than 5 ps
  off where there were 159. The two ends still more than 10 ps strict
  (45 and 13 ps) are the clock-to-output delay of flip-flops driving
  a net of some 300 fF: this flow has the same delay there as OpenSTA
  with its default delay calculator (468.1 against 468.0 ps), and 40
  ps less than OpenSTA with `arnoldi`, which the measurements here
  use. All layouts are unchanged.
- **Cells on failing paths are sized for timing** — load repair leaves
  a net alone once it switches within the transition target, and such
  a net can be slow all the same: on gf180mcu at `--max-slew 3` a
  `dffq_2` into 36 pins took 2.3 ns and a `clkinv_2` into 33 pins 2.0
  ns of one 5.9 ns path. Where timing is met that costs nothing, and
  nothing is changed. When a setup check fails on the first placement,
  the driver of each net on a failing path is now replaced by the cell
  of its kind through which the path is soonest by the library's
  figures (what it gains into the net's load, less what its heavier
  inputs cost the cells before it on the same paths), the loads are
  repaired, and the round is kept if timing measures it better; a
  round that is not is tried again on the worse half of the failing
  paths. This comes before placement for timing, moves no cell far and
  lengthens no wire, and where it is enough no cell is placed again.
  Of the 24 builds 18 meet their timing as first placed and are byte
  for byte as before. Six failed there and were placed again for
  timing; they are now sized instead, all clean: gf180mcu ALU 4.488 ns
  of setup slack (was 1.368; 33 cells), hierarchical ALU 4.489 ns
  (1.544; 25 cells), sky130 ALU behind a driving cell 1.098 ns (0.619;
  49 cells), hierarchical ALU 1.115 ns (0.868; 27 cells). On 15 builds
  made at clock rates they fail (the ALUs at 130 and 160 MHz on
  sky130, 70 and 90 MHz on gf180mcu, 170 and 220 MHz on IHP; the FIFO
  at 400, 180 and 500 MHz), the worst setup slack is better on 14: by
  3.2 to 3.7 ns on the gf180mcu ALUs (both meet 70 MHz, which they
  missed by 1.2 and 1.7 ns), by 1.6 ns on its FIFO, by 0.4 to 0.9 ns
  on the sky130 ALUs at 130 MHz (both now met) and the ALU at 160, by
  0.1 to 0.3 ns elsewhere, and 0.027 ns worse on the IHP ALU at 170
  MHz. IHP gains little: its library has one size of most cells, and
  the ALU's longest path is a chain of 38 of them. Buffers are not
  added for timing. `--no-timing-driven` turns sizing off together
  with placement for timing
- **Dense builds route clean and finish** — the detailed router left
  faults on builds made denser or at clock rates they fail (searched
  over 109 of them: the ALUs and the FIFO on sky130, gf180mcu and IHP
  at 50 and 65% utilization over a range of rates): 11 had one, now
  none has.
  - *Too little metal on a track with neighbours.* A pad smaller than
    its layer's least area was lengthened along its track or reported;
    between neighbours on the same track that were lengthened first
    (sky130 met3: 0.71 um left where 0.8 were wanted) it now takes the
    length there is and makes up the rest across the track
    (0.655 by 0.370 um). 3 builds on sky130; a fourth, on IHP, is
    clean now as well.
  - *A pin under two vias on each other left unrouted.* Such vias
    cannot follow a way that comes up from right under them (it would
    close a ring), and that was the one way the search kept to their
    place; a pin that nothing else reached had no way at all. The
    search is made again with no wire through where the stacks stand.
    4 builds on IHP (5 nets); on the standard IHP builds, 5 fewer
    nets leave their global route.
  - *A gap in a net's own metal left open.* A via pad laid beside
    patches that its own way had just laid needed more pieces to join
    it than the search allows a place (eight, with the same piece
    counted once for every copy of a pad), and got none: 7 spacing
    markers on one gf180mcu build. What is laid is now joined with
    as many pieces as it takes, a piece is laid once, and one that
    lies wholly inside another is not laid. The
    repeated `RECT`s this wrote into routed DEF files are gone (the
    only change on 15 of the 24 standard builds).
  - *`Error: the rows have no room left`.* Placing again for timing
    after cells were sized wider, and building clock trees again
    tighter for a failing check, each stopped the build when the rows
    were too full for it (2 gf180mcu builds at 65%). Both now keep
    what fits and say so; only the first placement and the first
    trees must fit.
  The 24 standard builds are all clean as before; timing is unchanged
  on sky130 and gf180mcu and within 0.02 ns on IHP
- **A build placed again for timing no longer follows the last digit
  of the mathematics library** — builds that meet their timing came
  out byte for byte alike on x86 Linux and on an arm64 Mac, but of 15
  made at rates they fail, 5 differed on the Mac (each machine
  repeated its own result). Timing is worked out with exponentials,
  powers and logarithms, which two systems' mathematics libraries
  give differently in the last digit of some results. That shows in
  no printed figure, but when a design is placed again for timing a
  net's slack sets its weight, and the placer makes another layout
  of weights that differ in their last digit. A net's criticality is
  now told apart in steps of a part in 1024 of the longest path's
  delay before it becomes a weight, which is exact arithmetic on any
  machine. With a second mathematics library emulated on x86
  (results one unit in the last place off), 5 of the 15 builds
  changed before, by up to 0.1 ns, and none of 159 builds does now.
  The steps themselves move the builds that are placed again for
  timing by some tens of picoseconds either way (12 of the 15:
  -0.016 to +0.126 ns); the 24 standard builds are byte for byte as
  before. Whether this was all of the Mac's difference is still to
  be run on the Mac.
- **Building for corners** — `--setup-corner <name>` and
  `--hold-corner <name>` name the `--corner` whose library the setup
  and the hold checks are timed with while the design is built. Sizing,
  buffers and placement for timing, load repair and hold repair then
  work on the paths that are slow at the slow corner and the data that
  is too early at the fast one; each corner is timed as a whole of its
  own. `--hold-corner` may be given more than once: a slow corner
  slows clock trees, and an input can be early against them there. On sky130 the example FIFO at 150 MHz, which failed the slow
  corner by 0.94 ns built for the typical one, meets all three.
  An end short of hold at several corners is repaired on its path at
  each. A round of hold repair on the routed wires is now drawn as
  other changes that may be taken back are, and is taken back when the
  wires of its cells find no way among those drawn: one such round
  kept a build for a hold margin out of reach routing for over 45
  minutes; it finishes in 5.
- **Timing at other corners** — a design was timed only with the
  library it was built with, one corner of process, voltage and
  temperature. `--corner <name>=<file.lib>` (repeatable) names the
  PDK's library of the same cells at another: the finished design is
  timed again with it, same cells, places, wires and constraints, and
  the result is printed and written as `design_timing_<name>.rpt` and
  `.csv`. Nothing is repaired for a corner yet; a library of other
  cells is refused.
- **The wires of two pads keep apart** — side by side on neighbouring
  tracks from the ring to the core, pads' wires bore more than twice
  what they would alone, which put input pads over the load their
  library allows and made outputs slow. The router now prices a
  pad's wire within two tracks of another pad's, so they spread
  where the space between ring and core has room. A chip's layout
  with a pad ring changes; a block's does not
- **Pads repaired by their routed wires' weight** — a pad's net was
  repaired by its wire as placed, which a long way across the ring
  can leave far lighter than the routed wire. The repairs on the
  placed design and on the routed wires now take a pad's net by the
  load timing analysis measured, and start for a pad over its limit
  as they do for a slow net: the pad gets its buffer, or a buffer of
  the same kind with a lighter pin where the pin is what puts it over
- **Load repair knows the input pads** — with `--pad-library`, an
  input port's net is repaired for what its pad drives: the pad's own
  transition tables and its `max_capacitance` (an input port was
  taken as the library's strongest buffer, whatever pad it sat on). A
  net too heavy for its pad gets one buffer where the pad's wire
  enters the core, with all its readers behind it; where the wire to
  the core alone is more than the pad may drive, the pad is named and
  nothing is added
- **Timing through the pads** — a chip's paths were timed from and to
  its pads' pins on the core's side, the pads themselves left out.
  `--pad-library <file>` gives the pad cells' Liberty library
  (`--pad-corner NAME=<file>` at each `--corner`), and timing runs
  from bond pad to bond pad: an input's pad drives the port's net and
  its delay comes first, a clock starts at its bond pad, an output's
  pad loads its net and its delay into `--pad-load <pF>` comes last.
  The reports' paths begin and end at `<port>_PAD`. A pad with more
  to drive than its library allows is named, and so is a pad's pin
  with a slower edge than it allows. Where the pads' library measures
  an edge between other points of the swing than the cells' (IHP: 10%
  to 90% against 20% to 80%), an edge that passes between the two is
  restated
- **Bond pads, and the PDK's own finishing steps** — a chip with a pad
  ring had no bond pads, no seal ring and no density fill, and its
  layout could not go to a foundry's checks as it was. `bond_pad
  <cell> <x> <y>` in the pad ring's file sets a bond pad cell on every
  pad, turned with it: a component `IO_BOND_<pad>` on the net of the
  pad's pin its metal lies on (a port's `_PAD` net or a supply), the
  chip's pin on its metal, in the DEF, the netlist for LVS and the
  GDS. `--finish-step <command>` runs a step of the PDK's own flow on
  `design_routed.gds`, each on what the one before wrote, the last
  writing `design_chip.gds`: the seal ring and the density fill are
  drawn by the PDK's KLayout scripts (IHP's `sealring.py` and
  `filler.py`), not a second time by Skalp. KLayout must be installed
  where such a build runs; a step that cannot start, fails or writes
  nothing stops the build with what it printed
- **Power from the pad ring to the core** — a chip's core had its
  power grid and its ring had supply pads, but no metal ran from the
  one to the other: the DEF and the netlist said one net, the layout
  had two pieces. With `core_supply` in the pad ring's file the grid
  is now joined to the rails those pins make round the ring: wires on
  the grid's top layer go out from the straps over the pads to the
  highest rail of their net the pads' blocked metal lets them reach,
  with vias down onto it. A net no wire of which reaches a rail stops
  the build with the reason. The wires are wider than the straps
  where the next strap's line leaves room (up to half the distance to
  it), with as many cuts at both ends as then fit, and the joint at
  the end of a strap below the top layer lies beyond the core where
  the ring leaves room for it.
- **A pad ring round the core** — a build on a PDK made a block, its
  ports pins on the core's edge; a chip of its own needs pad cells
  round the core, and placing them, their corners and fillers was
  another tool's work. `--pad-ring <file>` builds the design inside a
  ring: the file names the pads' site, the corner and filler cells,
  the space to the chip's edge, and side by side each pad with the
  port it carries. The pads of a side are spread evenly, every gap is
  filled, the core stands in the middle, each port's net is routed to
  its pad's pin, and the DEF, the GDS and the netlist for LVS carry
  the ring with the chip's pins (`<port>_PAD`) on the pads' bond
  side. Not yet: timing through the pads, bond pads, the seal ring
  and density fill.
- **A netlist with power for layout-versus-schematic checks** — the
  gate netlist has no power pins, no well taps and no fill cells, so
  an LVS tool given it and the layout found devices and nets the
  netlist did not have, and a script had to add them. The build now
  writes `design_routed_powered.v` beside the routed DEF: every
  component of the layout, taps and fill cells included, with its
  signal pins on the design's nets and its power, ground and well pins
  on the power grid's nets, which are ports of the module.
- **Fill cells with metal of their own** — a fill cell had to have no
  metal but its power and ground pins, so sky130's fill cells (which
  carry the local interconnect of their rails as an obstruction) and
  every PDK's decoupling cells were refused, and a sky130 layout had
  its wells open at every free site: the n-well rules broken there and
  LVS finding the wells in pieces. A fill cell may now have metal that
  is no pin. Such a cell is put only where that metal keeps its
  layer's spacing from every drawn wire, patch and via; where it does
  not, the next cell that fits is taken, and a site none can take is
  left free and counted. Of two cells as wide the one named first is
  taken, so `--fill-cell '..decap_*' --fill-cell '..fill_*'` puts
  decoupling cells wherever they fit.
- **The routed design as GDS** — a build on a PDK ended at
  `design_routed.def`, and the GDS a layout is checked and made from
  had to come from Magic or KLayout. With `--cell-gds` (the PDK's cell
  layouts) and `--gds-layer-map` (its stream-out layer map, the file
  its own flows read) the build writes `design_routed.gds` itself: the
  structures of the cells in use copied as they stand in the PDK's
  file, and a top structure with a reference for every component, the
  wires, patches and vias of the nets and of the power grid, the pins
  with their names and the die's outline, each on the GDS layer the
  map gives. A cell without a layout, or a layer of wires or vias the
  map has no line for, stops the build. The same design gives the same
  file.
- **A round of sizing on the wires is routed only if it has a chance** —
  sizing on the routed wires routed every round it tried, and most
  were not kept: on 124 builds at rates they fail or in dense rows,
  120 rounds were routed for nothing beside the 22 that were kept. A
  round is now timed first with the wires as placement estimates them,
  and not routed where that is already more than 5 ps worse than the
  design as it is, or where it changes the same cells as a round
  already tried (measured on 66 rounds: the estimate and the drawn
  wires agreed on a round's gain or loss within some 20 ps for all but
  two, and none of the 31 rounds the estimate timed worse by more than
  7 ps was better on its wires). The same 22 rounds are kept, 28 are
  still routed and not kept, and every one of the 159 layouts (24
  standard, 11 with tight clock transitions, 15 at failing rates, 109
  dense) is byte for byte as before. The build says how many rounds
  it did not route
- **Cells sized for timing on their routed wires** — sizing for timing
  was decided on wires as placement estimates them, and a path that met
  its timing there can fail by a little once its wires are drawn. Where
  a setup check fails on the wires, the cells on the failing paths are
  now sized once more by the slack each net has there: the cells stay
  in place, the nets a round touched are routed again, and the round is
  kept only if timing on the wires is better and no net is slower than
  its transition target, left without wires or over an antenna limit
  for it; at most twelve rounds are routed, and the build says how many
  were routed and not kept. Routing for such a trial takes other nets up only
  as often as it has nets of its own to route
  (`WiringOptions::sparing`): with the whole design's allowance one
  dense sky130 ALU did not finish in a quarter of an hour. Of 15 builds
  at rates they fail, 4 gain and 2 that failed by 12 and 20 ps now meet
  their timing (a gf180mcu hierarchical ALU at 90 MHz and IHP's FIFO at
  500 MHz); of 109 dense builds 15 gain (0.001 to 0.137 ns) and 2 more
  meet theirs. None loses, and all route clean. This helps a path that
  fails by tens of picoseconds; a design that fails by much more gains
  little, since most rounds the library's figures choose measure slower
  on drawn wires and are not kept. Those trials cost time: the 15
  builds at failing rates take 8% longer in sum (314 s from 290, one
  after another on one machine), and the worst case seen, a sky130 ALU
  at 180 MHz, 48 seconds instead of 35 for no gain. The 24
  standard builds and the 11 with tight clock transitions meet their
  timing and are byte for byte as before
- **Cells for timing leave room to place again** — in rows nearly
  full, the cells sized and the buffers added for timing could take
  the room the design is placed again in, so that step no longer ran
  and the build ended worse than before it had buffers (a gf180mcu
  ALU at 110 MHz in rows 65% full: 0.40 ns). When placing again finds
  no room in its first round, the latest sizes or buffers are now
  taken back, round by round, until it has; what was placed again
  stands only if it times better than all the cells did unplaced, and
  the build says how many cells were taken back. That ALU has its
  0.40 ns again (35 buffers taken back), and a gf180mcu hierarchical
  ALU at 90 MHz gains 0.35 ns and now meets its timing (1 buffer).
  One build loses: a gf180mcu hierarchical ALU at 80 MHz times 0.43
  ns better as placed with 3 buffers taken back, but 0.23 ns worse on
  its drawn wires (1.10 ns of slack, from 1.33). The other 106 dense
  builds, the 24 standard ones, the 11 with tight clock transitions
  and the 15 at rates they fail are byte for byte as before
- **Buffers for timing** — a design that failed a setup check had the
  cells on its failing paths sized, and was then placed again; no
  buffer was added for timing. A failing net is as late as its latest
  reader needs it, and its other readers load the driver all the
  same. Timing now gives every reader of a net its own slack, and
  where a check still fails after sizing, the readers with slack to
  spare over their net's go behind a buffer beside the driver (the
  buffer that reaches them soonest, or several in their midst), round
  by round, each round kept only if timing measures it better. Where
  a weak driver's readers all wait for it and the library has no
  faster cell of its kind (IHP has one size of `nand4`), all of them
  go behind one buffer if that is sooner by the library's figures.
  The cells are then sized once more. A design that meets its timing
  gets none of this: the 24 standard builds and the 11 with tight
  clock transitions are byte for byte as before. Of 15 builds made at
  rates they fail, 13 gain (worst setup slack +0.14 to +1.46 ns, 6.7
  ns in sum; 4 that failed now meet their timing: the sky130
  ALUs at 160 MHz and IHP's at 170 MHz; IHP's FIFO at 500 MHz goes
  from 129 failing ends to 1) and the two that met theirs as
  first placed stay as they were. Of 109 dense builds, 81 gain, 4 lose (the worst: a
  gf180mcu ALU in rows 65% full loses 0.40 ns, because the buffers
  take the room it was placed again in before) and 17 more meet
  their timing. All route clean. The 13 have 1 to 8% more cells
- **A placement for timing is kept only if its wires fit** — placing
  again for timing kept any placement that timed better, whatever
  wire it cost. With buffers in the netlist, two dense sky130 ALUs
  kept a placement with twice the wire of the first one for 0.03 ns;
  global routing left some 900 to 1400 wires beyond the tracks of
  their crossings on it, and the wires were not drawn in a quarter of
  an hour. A round that times better is now routed over the grid
  before it is kept, and may leave no more wires beyond their tracks
  than the placement the rounds began from, or than a hundredth of
  the tracks its wires take (which a detailed router finds a way
  for). Both builds finish clean, their wires drawn in 13 and 7
  seconds, and the 39 dense sky130 builds together are drawn in 298
  seconds, from 445 before the buffers. The build says when a
  placement was refused for this
- **A heavy net goes behind the buffer that reaches it soonest** —
  load repair put each group of a heavy net's readers behind the
  smallest buffer that drives the group within the transition target.
  Small and in time is what a delay cell is too, and a library lists
  its delay cells as buffers. On IHP, whose buffers are all named for
  clock trees (it has no cells of its own for them), load repair had
  nothing but the three `sg13g2_dlygate4sd*_1` cells: every worst path
  of the ALU, the hierarchical ALU and the FIFO went through one of
  them driving 32 to 50 pins, at 0.6 to 0.9 ns each (14, 6 and 3 such
  cells in the three netlists), and an input port with no
  `--driving-cell` was taken to drive what a delay gate does. Now a
  group goes behind the buffer through which it gets its edge soonest
  by the library's figures (what the buffer's input adds to the
  driver's delay, and the buffer's own delay into the group; the
  smallest among equals), and a buffer named with `--clock-buffer`
  that no `--library-exclude` list names is a buffer for a heavy net
  as well (it is still no cell for logic; sky130's `clkbuf` cells are
  on its flow's exclusion list and stay with the clocks). No delay
  gate is left in the IHP netlists, and setup slack there is 1.453 ns
  on the ALU (was 0.725), 1.697 ns on the hierarchical ALU (1.380) and
  6.038 ns on the FIFO (5.877). On the two ALUs the delay gates all
  stood behind input ports (`b[0]` to `b[4]`, `op[0]`, `op[2]`): a
  port is now taken to drive what `sg13g2_buf_16` does, as on the
  other PDKs, so these inputs reach their 30 to 50 pins with no buffer
  at all, and the gain there is that of an input no longer held to a
  delay gate's strength. With `--driving-cell sg13g2_buf_1` the same
  inputs go behind `buf_8` and `buf_16` cells (9 and 7 of them) and
  setup slack is 1.185 and 1.056 ns. On the FIFO the read pointer's
  three delay gates are two `buf_16`. Of the 24 builds 13 are byte for byte
  as before and 11 change, all clean. On sky130 and gf180mcu the
  choice matters less (their smallest buffer in time is seldom late):
  the mean slack over a design's ends moves by -13 to +63 ps, and the
  worst slack with it by -66 to +112 ps, which is what any change of a
  buffer moves these layouts by. Parting a group further wherever two
  buffers would be sooner than one by the same figures was measured on
  all 24 builds and left out: it gained nothing over them. Nets that
  are within the transition target and slow all the same (a weak cell
  into 30 pins at a loose `--max-slew`) are left as they are; a
  tighter `--max-slew` repairs them. Hold repair still takes only the
  library's ordinary buffers and the `--hold-buffer` cells
- **The vias of a wire that is not routed yet** — before routing, a
  net's wire is a spanning tree over its pins, and its resistance was
  its metal's alone. A routed wire goes through vias, and on IHP they
  are most of its resistance (20 ohm a cut between the lower layers:
  the FIFO's routed write clock has 245 ohm of metal and 90 vias).
  Capacitance as placed was within 3% of the routed wires', but the
  delay of a wire to its far pin, summed over the nets of the IHP FIFO
  and ALU, was 15% and 12% of what it is as routed, so clock trees were
  planned on wires that fast and mended once routed, and load repair
  found its slow nets only after routing. The tree now counts the vias
  a route cannot do without, each with its cut's resistance from the
  LEF: the driver's from its pin up to the layer its wire leaves on,
  one where a connection turns its corner, and one where a connection
  leaves a point on the other layer than the wire came to it on (a
  connection round a corner is half one L and half the other, and its
  vias are counted by those shares). The same sums are now 81% and 86%,
  single nets between half and one and a half times: a router's tree
  is not the spanning tree, and its detours add vias of their own. The
  IHP FIFO's write clock at a 0.15 ns limit is planned as a buf_4 and
  four buf_8 and stands as routed (133 ps; it was planned with two
  buffers below the top and mended to four buf_16); over the five IHP
  builds and the six at tighter clock limits, trees are mended after
  routing in two where it was six. Of the 24 builds 12 are byte for
  byte as before and 12 change, all clean: setup on sky130 within
  0.03 ns of before, on gf180mcu the hierarchical ALU 1.544 ns (was
  1.792) and the ALU 1.368 ns (1.411), on IHP the FIFO 5.877 ns
  (5.840) and the ALU 0.725 ns (0.718). The timing tests' by-hand
  figures take an edge behind a wire as a straight ramp; with vias in
  the fixture's wires they and the analysis are three ten-thousandths
  of a picosecond apart, and the comparison allows five parts in a
  million
- **A strong cell's edge behind a wire, read where its tables tell** —
  the three buffers the rules below left on the IHP FIFO's write clock
  (a buf_2, then two buf_16 with 74 flip-flops each over 900 um) read
  133 ps at the slowest flip-flop against a limit of 150 ps. OpenSTA
  had 177 ps and 186 ps there (its two delay calculators), and a
  circuit simulation of the net with the library's capacitances at the
  flip-flops 156 ps: over the limit, unseen. The wire was not at fault
  (the same edge at the buffer's pin gives the same figure on the whole
  extracted net); the buffer's edge was. Timing takes a cell at its
  latest as a transistor whose current is steady until the output is
  within some reach of its rail, and read that reach off the cell's
  tables at the net's load. Under a light load the tables do not hold
  it: a buf_16's first stretch runs from 1 fF to 374 fF, its edge there
  is over in the time the cell's inside takes, and it reads as a
  current that never falls off (delay growing 0.81 to 1.02 times as
  fast as the transition, where every IHP cell has 0.69 rising and 0.74
  falling under a heavy load). Simulated alone, the buffer has the same
  shape of edge into 218 fF as into 2,400 fF. So the reach is now the
  longer of the one the tables give at the load and the one they give
  at their heaviest load for the sharpest input (`Source::alone`,
  passed to `Source::latest_into`), in timing analysis and in the clock
  tree's estimate alike. With the simulated buffer's own tables, the
  far end of 51 fF, 220 ohm, 301 fF reads 159.7 ps rising and 135.4 ps
  falling where the circuit has 152.8 ps and 125.1 ps (it read 143.6 ps
  and 113.8 ps); at the buffer's pin the reading is slow by 11% and
  18%. Edges at their earliest are read as before. The IHP FIFO's
  write clock is planned as a buf_4 and two buf_16 and mended on its
  routed wires to four buf_16: 92 ps at the slowest flip-flop, skew
  49 ps, setup 5.840 ns and hold 0.259 ns (5.838 and 0.260 before all
  of this). At a 0.06 ns limit the IHP ALU's clock, one buf_16 that
  read 57 ps (56 ps in the circuit with the library's capacitances,
  67 ps with real flip-flops), is a buf_8 and two buf_16 at 44 ps. Of
  the 24 builds 18 are byte for byte as before; besides the IHP FIFO,
  five sky130 builds whose load repair works at the edge of the
  transition limit come out differently (setup of the ALU with a
  driving cell 0.559 ns, was 0.501; the hierarchical ALU 0.914 ns, was
  0.907), all clean
- **Clock trees built on what their own levels bring** — a tree's
  estimate took the clock to come into every buffer with the middle
  transition of its tables, which read 13% to 38% slow on IHP's
  tightest trees, and placement then moved the lower buffers off their
  planned places toward the buffer above (the top net of the sky130
  FIFO's write clock at a 0.15 ns limit measured 79 ps where its plan
  said 114). Three rules change:
  - a tree is built again until every level is built on the transition
    the level above brings it, from the source down; a clock port's
    edge is taken as timing takes it (a clean step, its stated
    transition, or its driving cell's);
  - each buffer below the top level is planned on the side of its pins
    that faces the buffer above, as far as it still drives them within
    the limit, and every buffer of a tree now keeps its place when the
    design's wires are shortened (only the one a port drives did);
  - when a failing check has a tree built tighter and the source
    cannot drive the result (a buffer for every other flip-flop, with
    levels of them above), that tree is no longer taken; the one
    before it stands and early data is left to hold repair.
  What a tree was built to bring to its flip-flops is then what timing
  measures on it as placed, to within 0.1% to 1.6% on IHP (clock limits
  0.15, 0.08 and 0.06 ns: 59.6 ps built to and 59.7 measured, 60.4 and
  60.3, 103.6 and 102.0), 0.7% on gf180mcu and 1.6% to 3.5% on sky130
  (limits 0.3 to 0.08 ns), and 4% on the test library. Of the 24
  builds 23 come out byte for byte as before by these rules: their
  trees are one buffer, or one level. The IHP FIFO's write clock, of
  two levels, kept three buffers where the old tree was mended to five
  on its routed wires, and that tree was over its limit, which the
  entry above this one is about. On the suite's 1 GHz shift
  register the tree no longer taken had 252 buffers for 256
  flip-flops; the hold tests now run on 192 flip-flops, where the
  register with a tree its port can drive also meets setup on its
  routed wires
- **Clock trees built by the edge timing follows** — a tree's buffers
  and its depth were chosen by a straight-line figure for the buffer's
  transition and a ramp through one time constant of wire, where timing
  analysis has since moved to the cell's own tables and the edge they
  describe. The tree builder now asks the same model: the buffer's edge
  on its group's net at its latest, followed to each pin, for a clock
  that comes into the buffer with a usual transition (the middle one
  of its tables, as the straight-line figure was fitted). Each tree
  reports what its lowest level was built to bring to the flip-flops
  (`Tree::built_to_ps`). Against what timing then measures on the tree
  as placed that is within 3% on the test library (1051 ps built to
  and 1041 measured, 294 and 302, 105 and 106), within 5% on sky130
  and gf180mcu down to clock limits of 0.08 ns and 0.5 ns, and up to
  9% slow on IHP at 0.15 ns. At IHP's tightest limits (0.08 and
  0.06 ns) it reads 13% to 38% slow: the middle transition of IHP's
  tables is 329 ps, where the clock inside such a tree moves in 30 to
  80 ps. That is on the safe side and costs buffers (the ALU's clock
  at 0.06 ns takes three where one measures 57 ps); following what
  each level really brings to the next is left for later, with where
  placement puts a tree's buffers (it moves the lower ones off their
  planned places, toward the buffer above). All 24 builds come out
  byte for byte as before: where the old figure and the new chose
  differently (the sky130 FIFO's write clock, first built to a tree
  that measured 777 ps against 750), the old one was built again to
  the tree the new one takes at once. A tree found slower than its
  limit is now built again to less than what it was built to, not to
  less than its aim, which the same tree could still meet: with the earlier figure the
  IHP FIFO at 0.06 ns went three rounds to the same tree at 60.16 ps
- **The end of an edge, as a transistor makes it** — on the heaviest
  nets a rising edge at its driver came out 2% to 4% shorter than a
  circuit simulation has it (the known limit of the entry below). New
  simulations of the same IHP stages say where that comes from: not
  from the readers (plain capacitors there give the same) and not
  from the net being reduced to three elements (the whole extracted
  net gives the same edge to half a picosecond), but from the cell.
  Into a plain capacitor the cell's tables and its simulation agree
  (transition within 1.4%, the delay's growth beside the transition's
  within 0.002), and yet the second half of the simulated rising edge
  takes 1.33 times as long as the first where a current that falls off
  by a power gives 1.29; a wire draws that difference out. The tables
  give one figure for how the current falls off, and a power is one
  reading of it. A second is now kept beside it: a transistor's own
  current, steady while it is saturated and from there on down
  `z (2 - z)` of that with the share `z` left of the reach it
  saturates at, the reach read from the same figure (IHP: 0.65 of the
  swing rising, 0.49 falling). An edge at its latest (setup, and the
  transition limits) takes the slower transition time of the two, at
  the driver and at every reader; the delay a wire adds and an edge
  at its earliest stay the first reading's. Transition at the driver,
  simulated / before / now, in ps: ALU `n67_inv` 894.7 / 865.9 /
  884.6 rising and 661.9 / 645.9 / 656.9 falling; hierarchical ALU
  956.9 / 941.9 / 954.7 rising. Of the 24 builds 18 keep their layout
  byte for byte and 6 are repaired differently (sky130: both ALUs and
  both hierarchical ALUs with a driven input, the FIFO with a 0.7 ns
  hold margin; gf180mcu: the hierarchical ALU); all 24 route clean
  and pass the antenna check. Worst setup slack moves by 3 ps or less
  where the layout is kept, and from 0.927 to 0.907 ns (sky130
  hierarchical ALU) and 1.596 to 1.792 ns (gf180mcu's) where it is
  not
- **An edge as its cell makes it, through the wire** — the delay a
  wire adds was the answer of one time constant (the Elmore sum) to a
  straight ramp. Against a circuit simulation of IHP stages (ngspice,
  the PDK's PSP models) that is right to 4 ps for a straight ramp, and
  10 ps early (of 200) at the far readers of nets of seventy pins and
  more behind a kilohm of wire: a cell's edge on such a net still
  bends as it passes its middle, and the wire holds a bending edge up
  for longer. Timing now follows the cell's own edge through the
  wire. The cell is the source its tables describe: a current that
  falls off by a power of what is left of the swing, the power read
  from how fast the delay grows with the load beside the transition
  time (a resistor's half as fast, a steady current's 0.83 as fast;
  IHP's cells 0.69 rising and 0.74 falling). It was taken as a ramp
  behind a resistor, which ends its edge in too long a tail behind a
  wire: transition times at the drivers of IHP's heavy nets came out
  4% to 16% longer than simulated and are now within 4% (FIFO read
  pointer, rising: 824 ps simulated, 893 before, 802 now). The wire
  is a wait and then a time constant, with the mean and the spread of
  its answer at each pin (the tree's first two moments). Wire delay
  to the far reader, simulated / now / before, in ps: FIFO read
  pointer 197.5 / 196.9 / 187.4 rising and 196.1 / 194.7 / 184.2
  falling; ALU `n67_inv` 200.4 / 196.4 / 188.2 and 199.3 / 199.6 /
  190.6; hierarchical ALU 178.2 / 173.7 / 168.4 and 177.0 / 180.0 /
  174.5; nets of 30 to 50 pins within 1 ps. Transition times move
  with this on every PDK, and with them what load repair finds too
  slow: of the 24 builds (14 sky130, 5 gf180mcu, 5 IHP) 14 keep their
  layout byte for byte and 10 are repaired differently; all 24 route
  clean. Worst setup slack moves by less than 40 ps except where the
  repair differs (gf180mcu ALU 1.588 to 1.411 ns with one driver
  fewer sized up and its hierarchical ALU 1.679 to 1.596 ns, IHP FIFO
  6.046 to 5.840 ns, sky130 ALU with a 3 ns hold margin 0.013 to
  0.057 ns). Measured on the Mac against the simulation over
  24 far-reader cases on IHP, mean distance rising / falling: wire
  delay 1.2 / 1.1 ps (before 4.1 / 3.9; OpenSTA's default calculator
  7.3 / 6.9, arnoldi 5.2 / 8.0), transition at the driver 13.3 / 6.1
  ps (before 42.3 / 55.1; 37.7 / 7.6; 20.8 / 56.4). Known limit:
  rising edges on the heaviest nets are now 2 to 4% too fast at the
  driver (the simulated edge has a longer tail beyond 70% of the swing
  than the tables tell of); one sky130 net of 115 readers is at 729 ps
  against a limit of 750 where the simulation suggests about 761 to
  765
- **Antenna diodes** — `--diode-cell` names the library's antenna
  diodes (`sky130_fd_sc_hd__diode_2`, gf180mcu's `__antenna`, IHP's
  `sg13g2_antennanp`): a gate that still bears more of its net's metal
  than the antenna rules allow once the wires are drawn, and the
  router has drawn its net another way where that helps, gets one on
  its net beside it, on free sites. This is what relieves a gate over
  a rule that adds up over the layers (IHP), which no other layer for
  a stretch does. A diode helps only from the layer on that joins it
  to the gate: hung on the net by a wire of the third layer it left
  a gate over on the second as it was (first try: five diodes on one
  net, the gate still over), so the router joins a diode right after
  its gate, to the gate's own wire and on the lowest routing layer
  where there is a way. The library import reads a cell named so as a
  diode (one input pin, no output; a load in timing with its range
  of capacitance, a cell of the written netlist). With the PDKs'
  limits no example design has a gate over and nothing changes. With
  the limits lowered, gates over on the wires as first drawn, and
  diodes: IHP at a quarter, FIFO 2, hierarchical ALU 3, ALU 11, with
  2, 3 and 8; IHP at a sixteenth 160, 99 and 264, with 137, 88 and
  167 in up to six rounds; gf180mcu ALU at an eighth 1 with 1; sky130
  ALU at an eighth 110 with 117 in seven rounds; no gate is left over
  on any of them. Measured with the open tools on the first version
  (four rounds, which left 5 gates on IHP's FIFO at a sixteenth and 2
  on sky130): OpenROAD's `check_antennas` lists the same findings at
  the same ratios as this flow's check, 865 of 865 without diodes and
  7 of 7 with, and lists the relieved gates again once the diodes'
  diffusion is taken out of the LEF; all eight layouts with diodes
  are equivalent to their RTL (Yosys), have no opens or shorts and
  every diode on its net (Magic), and no mark of KLayout's decks, of
  Magic's rules or of OpenROAD's router check comes from a diode;
  setup slack is within 15 ps of OpenRCX and OpenSTA, as without
  diodes. That measurement found hold slack up to 20 ps too good on
  IHP's nets with a diode (the diode pin's range of capacitance was
  dropped and its top used for the earliest arrival too) and the
  rounds running out: the range is kept, the rounds are eight, and
  a diode's way is searched near its gate only, which took a round's
  routing on sky130 from minutes to seconds. Without the option the
  layouts of all builds on the three PDKs are the same byte for byte
- **Fill for the density rules is left to the chip** — IHP's density
  rules are held over a whole chip (and any 800 um square of it), its
  filler fills only inside a seal ring and LibreLane fills in its
  chip flow only, so a block from this flow carries no metal or
  diffusion fill. Measured with the PDK's filler on the five routed
  blocks for what a later fill costs: the other rule decks stay
  clean, wire capacitance grows by 4 to 18% (Magic, fill floating),
  an estimated 5 to 85 ps of setup slack, hold no worse; the filler
  alone leaves Metal2 at 21 to 29% and Metal3 at 17 to 29% of a
  routed block where 35% is wanted. Documented under the IHP section
  of the CLI reference
- **Two pieces of a net's metal joined over less than the least
  width** — a pad lengthened to the layer's least area could overlap
  another pad of its net at a corner only, 0.16 um wide where IHP's
  Metal2 wants 0.20 (KLayout M2.a and OpenROAD's router check on one
  net of the FIFO), and the router's own check did not look for it.
  Such a pair is now found (`Width` in `design_wiring.rpt`) and joined
  by a bar as wide as the layer's least width, as two pieces that lie
  corner to corner already were
- **The antenna check leaves out the pins' own metal** — as OpenROAD
  does: a via's pad inside the pin it comes down on adds nothing to
  what the gate bears. With IHP's limits lowered until both tools had
  gates to list, every cumulative ratio was higher here than
  OpenROAD's by that pad (0.061 um2 over the gate's area), which put
  33 more gates on the list at a sixteenth of the limits; the plain
  ratios of the layers above were the same
- **A load repair before routing that ran out of rounds lost its
  design** — when the last round still changed the netlist, the
  placement was not carried over to it and the build stopped with
  `the placement is not of this netlist: their cells differ` (seen
  first on IHP's FIFO; possible on any PDK)
- **The router keeps the antenna rules** — the LEF files' antenna
  figures were not read, and OpenROAD's `check_antennas` found three
  gates on sky130's ALU behind a driving cell with more metal on them
  than allowed while a layer is made (a ratio of the sides' area to
  the gate's of 675 on met3, 552 on met4 and 427 on met2, against
  400): all on nets of input ports, which have no cell's output to let
  the charge go. The layers' ratios and thickness and the pins' gate
  and diffusion areas are now read (sky130's tables by diffusion area
  and gf180mcu's plain numbers), the drawn wires are measured layer by
  layer as OpenROAD measures them (Skalp's own check finds the same
  three gates at 674.9, 551.7 and 426.8 and no other), and a net with
  too much of a layer on a gate is routed again with a band of that
  layer kept free of it, so that part of the stretch lies on another
  layer. `design_antenna.rpt` lists what is left over. On the 14
  sky130 and 5 gf180mcu builds no gate is over a limit; the wires of
  the two builds that had findings change (a net was routed again
  three times in one and once in the other), the other 17 layouts are
  the same byte for byte. OpenROAD's `check_antennas` finds nothing
  on any of the 20 builds measured (the three gates are at 105, 347
  and 57 or less, the nearest to the limit anywhere on the two builds
  at 368); with the limits divided by 8 and by 40, where not
  everything can be kept, it and Skalp's check list the same 1762
  gates, 1753 at the same ratio and 9 within 1.5%. Slack after
  extraction moves by under 1 ps. No diode
  cell is added where no other layer has room; such gates are reported
- **Clock trees are mended on their routed wires** — a tree is built
  on an estimate of its wires, and nothing looked at it again once the
  wires were drawn: the repair of the loads after routing leaves clock
  nets to their trees. On sky130's ALU behind a driving cell, the one
  `clkbuf_2` of the tree came out at 0.78 ns at the flip-flops against
  the 0.75 ns the tree was built to (0.77 ns after extraction). Now
  each net of a tree that is slower on its wires than the limit, less
  `--slew-margin`, has every buffer of its level changed for the same
  stronger cell; where the library has none, the level is split once
  more, each buffer sharing its pins with a copy beside it, and the
  levels above are strengthened in the same round where they would be
  too slow with the copies. No other cell moves and only the nets that
  changed are routed again. The two ALU builds get a `clkbuf_4` (0.43
  ns at the flip-flops); the 17 other layouts measured before are
  unchanged
- **The capacitance between layers is taken from the drawn pieces** —
  what a wire has to the wires that run its way on other layers and
  are not over it (the rules' `DIAGUNDER` tables) was the last part of
  a drawn wire's weight still estimated from how full the tracks are,
  and all that was left of the difference to extraction: 7 to 10% low
  between neighbouring layers on gf180mcu, up to 54% high two layers
  apart on sky130. It is now paired piece by piece as OpenRCX pairs
  them (its code, checked piece by piece), with one difference kept on
  purpose: OpenRCX walks each upper track with an index that only
  moves forward and misses wires behind it, so that a wire's weight
  depends on unrelated wires along the same line. Skalp counts every
  wire that is there, which puts this term 5 to 12% over OpenRCX's.
  On the 19 layouts measured before, unchanged, the worst setup slack
  is now within 3 ps of the one after extraction (gf180mcu FIFO 8.988
  against 8.986 ns, 8.996 before)
- **A drawn wire is weighed piece by piece as extraction takes it
  apart** — what was over against OpenRCX after the last change was
  not only the metal of via pads and patches. That metal stood in for
  something that was missing: a piece of wire is drawn half its width
  beyond each end, and those ends were weighed nowhere (on gf180mcu,
  with a short step onto most pins, a tenth of the Metal2). Now every
  piece between two vias or branches weighs as it is drawn, ends
  included, and pads and patches weigh nothing, as in extraction. With
  the ends counted, three things that had made up for them had to go
  too. A piece of the wire's own net beside it is no neighbour to
  charge: the two share what one gap gives to everything else. A step
  across the tracks has only other steps for neighbours, and mostly
  weighs as a wire alone. A cell's own metal beside a wire, which the
  extractor never sees, is no neighbour either. And a rail of the power
  grid adds to a wire two layers over it only where a net's wire runs
  beside the rail. And a drawn piece is weighed with what is drawn
  around it where it is, not with how full its part of the chip is:
  the nearest piece on each side at the distance between their edges
  (a rail at its own width), and what is under and over it stretch by
  stretch. Two pieces that face each other are paired as the
  extractor pairs them, from the lower one upward, with what is under
  and over the lower one; where two pieces of a net overlap at their
  ends, a wire beside them is paired with one of them. The pads of the
  power grid's vias cover nothing. And the metal a piece is drawn
  beyond its ends is in the way from one point of the net to the next,
  with its resistance, not a spur beside it. Against OpenRCX and
  OpenSTA on 20 builds of both PDKs, the wires together weigh 0.998 to
  1.003 of the extracted (1.01 to 1.09 before), and the worst setup
  slack is within 5 ps of the one after extraction (one build 10 ps
  better than extracted; it was 2 to 34 ps worse than extracted
  before). What still differs is the capacitance between a wire and
  one on another layer that is not over it
- **Detailed routing draws every net as a tree** — a pin is joined to
  what is drawn of its net on its own branch of the global route, and
  its way could run through a place of another branch on the way,
  closing a ring of wire (on gf180mcu's ALU one link drawn on Metal2
  and on Metal3 with a via at each end, behind which OpenRCX left
  three pins without wire resistance). A way now meets nothing of its
  net but what it starts from, and does not pass under the two vias on
  each other that it ends through. Measured on 14 sky130 and 5
  gf180mcu builds: 36 rings before, none after, all still clean
- **gf180mcu** — the ASIC flow (placement, clock trees, load and hold
  repair, global and detailed routing, timing on the drawn wires) runs
  on GlobalFoundries' open 180 nm PDK beside sky130. `--tracks <file>`
  reads where the routing layers' tracks lie (OpenLane's `tracks.info`)
  where the technology LEF does not say it as the cells are drawn; the
  LEF reader takes `CLASS core` in either case; the detailed router
  reaches pins on a layer below the routing layers through whichever
  of the LEF's vias has its pad inside the pin (on a track where one
  can), and inside the largest rectangles of a pin drawn as a polygon;
  two vias on each other carry the metal their two pads lack of the
  layer's least area, priced with the way; and a pin whose ways all
  end through two such vias is searched for again clear of their cuts
  when the cheapest way to it came through a via beside them
- **`--slew-margin`** — load repair holds nets to the transition
  target less a margin (percent of it, default 1; 0 for the target
  itself), before and after routing. Repair goes by this flow's own
  measure of a wire, and a net left 1 ps within the target was 4 ps
  over it after a sign-off extraction (0.7% more, twice on one net of
  71 pins). Of fourteen sky130 builds the default changes two, the ALU
  behind a driving cell with and without a hold margin: worst setup
  slack 0.02 to 0.03 ns less of 0.70 ns. Nets are reported as too slow
  only beyond the target itself
- **Placement for timing is kept by the steps after it** — the weights
  that placement for timing gives the nets with little time to spare
  were dropped when it was done, and the first step after it that added
  a cell (measured load repair, a clock tree, hold repair) shortened the
  wires again without them, moving the critical paths' cells back. The
  weights now stay on the nets. sky130, on drawn wires: worst setup slack
  of the ALU behind a driving cell 0.533 to 0.696 ns (0.413 to 0.675 ns
  with `--slew-margin 2`), of the hierarchical ALU behind a driving cell
  0.921 to 0.949 ns, with 4 to 5% more wire; designs that meet their
  timing as placed for the least wire are unchanged
- **A clock tree's first buffer stays in the middle of the pins it
  drives** — the refinement that shortens wires after new cells are
  placed moved the buffer a clock's port drives to the port at the edge
  of the die (up to 90 um from where the tree was built for it), which
  left the clock uneven and slower than the tree's own estimate. That
  buffer now keeps its place. sky130, on drawn wires: clock skew of
  the ALU behind a driving cell 0.015 to 0.004 ns, of the asynchronous
  FIFO's write clock 0.134 to 0.033 ns, its slowest edge 0.576 to
  0.496 ns
- **Load repair does not replace a driver by a slower cell** — the
  smallest cell that drives a net in time can be one with a second stage
  inside (sky130's `bufbuf_16` is smaller than `buf_16`), whose output
  switches later than that of the driver it replaces. Such a cell is no
  longer taken: the driver gets a copy or the net a buffer instead. On
  the sky130 hierarchical ALU behind a driving cell the worst path
  arrives 0.07 ns earlier, and with `--slew-margin 2` the ALU's worst
  path is no later than without a margin (it was 0.09 ns later)
- **Every pass of detailed routing is reported** — a build that repairs
  loads or hold on the wires draws them more than once, and only the
  last pass was printed: its time and take-ups said nothing of the first,
  which is nearly all of the work. Every pass is now printed and listed
  in `design_wiring.rpt`, and each layer's line says how the drawn wires
  fill the crossings of the global routes' grid (share of the tracks,
  fullest crossing, crossings with more wires than tracks counted; a
  wire that runs on from its net's own landing rides the landing's
  track and is counted no more than the global routes count it)
- **Detailed routing ends a pair's turns at once** — two nets whose
  pads meet on neighbouring tracks took each other up in turn at the
  same place, up to 17 times on the ALU, until each had been taken up
  eight times and was let out of its plan; every turn could take up
  others. A net taken up by one it took up itself is now routed where
  there is room straight away. Nets taken up fall from 529 to 241 on
  the ALU with a driving cell and a hold margin and by a third to a
  half on the other ALU builds, with shorter wire
- **One piece of metal across each gap in a net's own metal** — where
  the metal that fills a small enclosed space lay a narrow slot away
  from a wire of the same net, the slot was covered by several other
  pieces of the net: one shape as drawn, but OpenROAD's `drt::check_drc`
  measures piece by piece and reported a spacing between the two. Such a
  slot now gets one piece across it, and the router's own check asks
  for that
- **Detailed routing holds a way onto every pin** — wires laid before
  a pin's net was routed could cover every way onto the pin and then
  had to go again; on the ALU that was most of the times a pin's way up
  took another net up. One way onto each pin is now held for its net
  until the net is routed, and others cross it only at the price of
  crowding that net. Nets taken up fall by a quarter on the ALU and
  from 40 to 2 on the async FIFO
- **Repairs after routing move no cell** — a delay cell or buffer added
  once a design had its wires was given room by pushing its neighbours
  aside, and the placement was then refined all over. One flip-flop a
  site aside had its clock net routed again; on the hierarchical ALU
  that moved five other hold checks by up to 7 ps, more than the 2 ps
  the round was to gain, and the round was taken back. Now every cell
  stays where it is and new cells take the nearest free sites
- **Detailed routing takes up only part of a net** — a net in the way
  of another was taken up whole and routed again from its first pin,
  all seventy of them for one crossing. Its pins are joined one after
  the other, each to what is drawn already, so a net is a tree of
  parts: now only the part in the way goes, with the parts that hang
  on it, and only their pins are joined again. Wires kept through a
  repair after routing are taken up the same way; taken up whole, the
  two nets a repair changed on the ALU set off 636 others
- **Detailed routing lets a net leave its plan** — where more nets
  needed a way than fit inside the grid cells of their global routes,
  each found one by taking up another, and none could leave: the ALU
  with a hold margin spent three minutes taking nets up 5,563 times. A
  net that has been taken up eight times is now routed where there is
  room, as a net with no way inside its plan always was (14 s, 578
  times). The nets reported outside their global route are those whose
  wires are
- **Hold repair on routed wires** — hold repair was decided on wires
  estimated before routing, and a repair of the loads after routing
  moved what it had decided on. The hold checks are now made again on
  the routed design: an end whose data comes too early on its wires
  gets delay as before routing, each round is routed (only the nets it
  touched) and kept when the checks are better for it on the new wires,
  for six routings at most
- **Load repair against measured transitions** — load repair held each
  driver to a load read from its table for a sharp edge at its input and
  a wire without resistance. The loads are now looked at again against
  what timing analysis measures on each net, once on the placed design
  and once on the routed wires: a net slower than the target has its
  driver sized up, a buffer or inverter copied beside itself (no path a
  cell longer), or its readers parted behind buffers, and after routing
  the design is routed again: the nets the repair touched anew, the
  others keeping their global routes and their wires as drawn. The
  timing report's data gains each net's slowest transition
- **Input ports with a real drive** — an input was a perfect source: a
  clean step at the port, whatever it drove. `input_transition: <time>`
  on a port (or as the entity's default in `constraint timing { }`) says
  how long its edge takes, and `skalp build --driving-cell <cell>` names
  the library buffer or inverter taken to drive every other input: the
  port's edge and its extra delay then come from that cell's tables at
  the load of the port's net, the load repair holds the net to what
  such a cell may drive, and `design.sdc` carries `set_input_transition`
  and `set_driving_cell`. With neither, nothing changes
- **Detailed routing keeps to the planned layers** — a net is drawn in
  each grid cell no higher than its global route is there, instead of
  anywhere up to its route's highest layer: wire that global routing
  put on the lower layers no longer takes tracks of the upper ones that
  were counted free. Nets that find no way inside their global route
  are listed in `design_wiring.rpt`. On the lowest routing layer a wire
  steps to the track beside it directly, without two vias and a piece
  of the layer above. A net's pins are joined going outward from its
  driver, each through the grid cells its global route leads through
  to it, so no pin hangs behind the wire of a branch that only passes
  close by. Spaces a net's metal encloses that are smaller than the
  layer's `MINENCLOSEDAREA` (now read from the LEF) are filled
- **Timing from the drawn wires** — with detailed routing the design is
  timed once more with the wires as drawn: each piece on its track with
  its neighbours there, every via, the vias' pads and the patches as
  metal. The timing report, `design_routed.spef` and
  `design_routed_wires.csv` are then of the drawn wires, and the worst
  slacks from the global routes are printed beside
- **Detailed routing on a PDK** — after global routing the wires
  themselves are drawn and written to `design_routed.def` (`+ ROUTED`
  nets): pieces of wire on the layers' tracks joined by the vias the
  LEF defines, from pin to pin inside each net's global route. Pins on
  the cells' local interconnect are reached through a via inside their
  metal, stacked up to the next layer where no track passes over them.
  Every shape is measured against the metal on its layer with the LEF's
  spacing rules before it is laid; nets that crowd each other are taken
  up and routed again at rising prices; a gap in one net's own metal
  narrower than the rule is closed with metal; the room of a pin's
  only via is kept for it; shapes below a layer's least area are
  lengthened. `design_wiring.rpt` holds a check of the
  finished wires (shorts, spacing, area, opens). The technology LEF's
  `SPACING`, `SPACINGTABLE PARALLELRUNLENGTH` and `VIA` definitions are
  read for it. `--no-detailed-route` turns it off
- **Global routing on a PDK** — every placed net gets a way over a grid
  of routing tracks, layer by layer: crossings hold the tracks the power
  rails and the cells' metal leave free, nets through crossings that are
  over are routed again against rising prices until all fit (negotiated
  congestion), and what does not fit is reported. Writes
  `design_route.rpt` and `design.guide`, the route guides OpenROAD's
  detailed router follows; `--no-global-route` turns it off. Pin access
  counts against the room: the pad over each pin takes its track from
  the other nets, and a via takes half a track of each crossing beside
  it. A net runs on from its pad along that track for nothing only
  where no other net's pad is in its way to the next grid cell;
  otherwise it takes a track like any other net, and what the lowest
  layer cannot hold among its pins goes to the layers above. Wire that
  joins pins of one net inside a grid cell counts against the crossings
  beside it
- **Output transitions on resistive wires** — timing on a PDK reads a
  cell's transition time off the waveform of the cell (the ramp behind a
  resistor its table describes) driving its net, not from the table at
  one capacitance: on long nets the edge has a slow tail the table does
  not show
- **Timing constraints in the source** — a design declares its timing and
  `design.sdc` is generated from it
  - A clock's frequency (`<'clk: 100MHz>`) or the clock it is made from
    (`'slow: 'fast / 2`) on its domain; related clocks are timed together,
    others are asynchronous
  - Port delays in the port's block: `@ { input_delay: 0.5ns..2ns }`,
    `@ { output_delay: 20% }`, `@ { static }`, against the clock of the
    port's domain; `constraint timing { io_delay: 25% }` as the entity's
    default
  - Exceptions on the register the paths end at: `#[multicycle(2)]`,
    `#[false_path]`, `#[max_delay(3.5ns)]`, written on the pins of its
    flip-flops; `#[cdc]` registers get the `set_false_path` they imply
  - The FPGA flows honour the same exceptions: timing analysis after
    routing, timing-driven placement and retiming (a register with an
    exception stays where it was declared)
  - Mapping onto a Liberty library gives the logic before a register the
    time its exception allows, and so smaller cells
  - A clock made inside the design by a divider register is declared at
    the register's output (`create_generated_clock`) under the clock
    signal's name, with the ratio counted on the divider's logic; a
    declared ratio the divider does not have is a compile error
  - The FPGA timing analysis relates a divided clock to the clock it
    divides: paths inside it have its period, paths across have one
    period of the faster clock, and it arrives its divider's
    clock-to-output delay late for setup and hold; placement and retiming
    time its registers at the dividing clock's frequency
  - A constraint that cannot be honoured is a compile error
  - `--library-frequency` now sets only the clocks that declare no frequency

### Changed

- `skalp fmt` wraps lines longer than 100 columns (it wrapped nothing
  before, and its unused default was 80). A long line is broken where an
  author would break it: after a comma or an operator of the outermost
  bracket that leaves the first line within the width, before the `else`
  of an `if` expression; the content of an instance's, struct literal's,
  block's or constraint block's braces gets lines of its own. Wrapped code
  is laid out exactly like code written that way, so formatting it again
  changes nothing. A line with nowhere to break (a long name, a comment)
  stays as it is
- **SystemVerilog is emitted from HIR** (`-t sv`, the default, #24). One
  `design.sv` as before, with the types package ahead of the modules. The
  hardware MIR passes used to add is now added on HIR first, so every flow
  sees it: NCL handshake bridges and the coalesced async step clock,
  `#[pipeline]` stages, operators on types with operator traits (`fp32`
  arithmetic and comparisons, trait methods called by name) and calls of
  functions whose bodies build such hardware, generic ones included
  (`sqrt` through `FpSqrt`'s CORDIC helpers, chosen by intent). Functions
  with mutable variables, `if`/`else`, early `return`s, `match` and `for`
  over a constant range are inlined too (each reassignment becomes a new
  signal, branches merge through a select, loops unroll), trait associated
  constants (`T::ONE`, `fp<F>::ZERO`) are resolved, and trait methods on
  vector elements (`a[i].sub(b[i])`) are expanded. No example or fixture in
  the repository needs MIR any more, and the MIR SystemVerilog emitter is
  gone (`-t sv-mir` with it). A design that would still need a MIR-only
  pass (today: fp operators in a function that matches on a tuple or an
  enum's payload) is a build error naming what is missing. `-t sv-hir`
  writes one file per module.

### Fixed

- Synthesis with the default preset slowed far more than a design
  grew: every resubstitution was proved over the whole logic back to
  the registers, thousands of nodes for each candidate in a datapath.
  A proof now takes in a window of the 2,000 nodes nearest the
  substitution, the nodes beyond it free. A chain of four
  floating-point multiply-accumulate units (19,500 cells on sky130)
  synthesizes in 234 s where it took 936, with the same cell count;
  designs whose cones fit the window come out as before.
  `examples/asic_scale/` has the designs this was measured on.
- The ASIC router searched the whole chip for every pin of a net that
  was let go of its plan (taken up too often, or with no way inside
  it): minutes for one clock net of a hundred pins on a 120,000-cell
  design, each time it was routed again. Such a net now goes pin by
  pin: a pin with a way near its own stretch of the global route takes
  it (on any layer for a net taken up too often), and only a pin left
  without is searched for further: first round the net (16 grid cells
  beyond its pins), then, unless the net keeps a stretch of a layer
  free for a gate, over the whole chip. On a 33,000-cell design 2,483
  whole-chip searches become one, with the same result. A net left
  without a way so is routed once more as one, as before. The
  router's debug log now ends each pass with its searches and names
  every net that took five seconds or more.
- The ASIC router could run for hours on a design with long wires
  from its ports: a net with too much of a layer's metal on a gate
  keeps a stretch of that layer free of its wires, and the grid cells
  planned for it allowed no layer to cross the stretch on, so the net
  was routed anywhere, at any price to the others; round after round
  it was then kept off the next layer too, until none was left and
  every try searched the whole chip. A net's plan now reaches two
  layers up where it keeps a stretch free, and a stretch that would
  leave no layer of its direction to cross on is not kept free: the
  net stays as it is and its gate is reported. The chain of four units
  with default synthesis, which did not route in two hours, builds in
  twelve minutes.
- The ASIC router left two via pads of one net corner to corner with
  an edge of each on one line, their corners nearer than the layer's
  spacing (0.095 um on sky130 met1, where 0.14 is asked): with no
  space between them to measure, the two were taken as apart. They are
  now joined by a bar, as pads across a corner are, and the router's
  own check reports any left so.
- `reset<'clk>` parses, alone or after a polarity
  (`reset(active_low)<'clk>`), and gives the port its domain, so a reset's
  `input_delay` can name its clock in an entity with several
- `skalp fmt` no longer takes the timing and physical constraint syntax
  apart: a number keeps its unit (`200MHz`, `0.5ns..2ns`, `20%`), a type its
  domain or width (`clock<'clk>`, `bit[8]<'clk>`, `bit<8>`), `key: value`
  its space; `@ { }`, `constraint` and `board` blocks stay on one line when
  written on one, with their commas, and the empty lines that group ports
  are kept. A generic parameter list written over several lines keeps one
  parameter per line (joined, its comments commented parameters out), and
  blank lines no longer carry indentation
- `skalp fmt` moves white space and nothing else. It used to drop the body
  of a `for` loop and the arms of a `match` that began with a comment, let
  a `//` comment swallow the code joined after it, move a comment that
  followed a block into the block, part `pub` from its declaration and a
  doc comment from its item, and drop or add commas and semicolons. Every
  source of the repository that parses now formats to the same code, and
  formatting the result changes nothing (a test holds it to that). Should a
  fault ever make the result differ in more than layout, the file is left
  as it is and the command fails. Empty lines between statements are kept
- `skalp fmt` keeps an `else { if ... } }` chain written flat level instead
  of indenting each link one step further, and a comment that follows a
  statement broken over lines returns to the statement's indentation
- `skalp fmt` keeps the lines their author chose: a line break inside an
  expression, a list of arguments or connections, or a `where` clause
  stays, with what follows indented one step; a block, an `if`/`else`
  chain or an instance written on one line stays on one. Comments that
  trail code on neighbouring lines are brought to one column.
  Concatenations, replications and `use` lists keep their braces tight
  (`{a, b}`, `{4{x}}`), an attribute stays on its declaration, and
  `impl Trait for Type` is no longer split after `impl`
- HIR SystemVerilog, found moving the MIR emitter's tests over: vendor IP
  wrappers carry everything the MIR wrapper did (`xpm_` names, `LOC` as a
  placement comment, a primitive declared under its own name wrapped as
  `NAME_wrap`, simulation-model clocks and model-only modules left out);
  `#[memory]` signals are unpacked arrays with their initial contents;
  array literals and repeats, part-selects of part-selects, bit 0 of a
  one-bit signal, constants of host integer types (`usize`) and assertion
  messages are written correctly
- VHDL to SystemVerilog: generic-dependent widths are kept as parameter
  expressions (`natural(ceil(log2(real(N))))` is `$clog2(N)`), constants
  that copy a generic are the parameter itself and are declared before
  use, enumeration literals assigned to enum signals are their members,
  `unsigned(x)` keeps the width, and `(others => '1')` fits its
  destination. All eight VHDL examples now pass Verilator lint (the MIR
  output did not for `i2c_fsm` and `mux4`, and had no module for
  `spi_master`)
- HIR SystemVerilog: tuples are emitted as packed structs (`_0`, `_1`
  fields) instead of failing
- HIR SystemVerilog: float literals (`0.25fp32`) are written as their IEEE
  754 bits, not as real numbers (which a `logic` vector truncates to 0), and
  `clz`, `ctz`, `popcount`, `is_power_of_2`, `min` and `max` on run-time
  values are defined in the output
- Function-local `const`s (`const W: nat = F.total_bits`) are kept in HIR,
  and a generic function called with a const argument (`fast_sqrt<F>(x)`)
  receives it as a value, not as a type
- An entity whose only parameters are clock or power domain lifetimes is no
  longer copied for each instance: the copy had the same name (two modules
  of one name in the SystemVerilog), and the original could be built as the
  top of the design
- A design flattened for a Liberty library keeps its registers' power-up
  values and timing exceptions
- Silent miscompiles in stdlib operators, concatenation and `match`, wide
  compiled simulation and gate-level stitching
- Replication, call-result indexing, instance-slice indexing, operator
  precedence, parenthesized postfix operands, sized-`let` widths and generic
  match arms
- Flip-flop reset polarity, computed clocks and read-modify-write memories in
  synthesis
- Same-named entities from different files kept apart
- Floating-point min/max and fp32 add in async (NCL) entities: constant
  child ports were left dual-rail undriven
- Imported constants dropped when a design is rebuilt
- Floating-point operators with no trait implementation are compile errors
  instead of silent miscompiles

## [0.2.0] - 2026-03-04

### Added

- **VHDL Frontend** — first-class VHDL-2008/2019 input language
  - Complete lexer and parser for synthesizable VHDL subset
  - HIR lowering from VHDL AST into the shared compiler pipeline
  - VHDL-2019 interfaces and mode views
  - Generic type parameters and generic package instantiation
  - Synthesizable subset enforcement at parse time
  - Rust async testbench support for VHDL designs
  - Hierarchical VHDL-2019 support with end-to-end behavioral simulation
  - VHDL generics wired into native const eval flow
  - Deferred type resolution and attribute evaluation through the generic pipeline
  - VHDL-to-SystemVerilog transpilation
- **Rich Diagnostics** — rustc-style error reporting using `codespan-reporting`
- **VHDL LSP Support** — language server protocol support for VHDL files, including semantic tokens and schematic support
- **VHDL Formatter** — Wadler-Lindig pretty-printing formatter for VHDL source
- **skalp Source Formatter** — `skalp fmt` rewritten with Wadler-Lindig pretty-printing
- **HIR Codegen** — HIR-based code generation for skalp, VHDL, and SystemVerilog with comment preservation, entity deduplication, and per-entity file output
- **InputTiming** — testbench control for waveform-aligned input drives
- **Stack Overflow Protection** — `stacker`-based overflow protection in `skalp-sir` and `skalp-mir`
- **Cross-process Serialization** — `flock`-based compilation serialization replacing in-process `Mutex`
- **Compiler Fingerprinting** — compiler fingerprint included in SIR cache key to prevent stale cache hits
- **VS Code Extension** — `.vsix` included in GitHub releases, with VHDL support, waveform viewer, schematic viewer, debugger, and testbench scaffolding
- VHDL file support in `skalp-debug` server
- VHDL frontend architecture design document

### Fixed

- Async reset pattern causing double-increment in simulator
- Dynamic array read/write and conditional default propagation in hierarchical elaboration
- Multi-entity elaboration bugs causing simulation failures
- Signal initial value propagation in MIR→SIR
- 4 codegen bugs and adder.sk width issue
- Struct literal with entity field access crash (Bug #85)
- CDC clock lifetime parameters: lexer and parser support
- Widening add (`+:`) operator across all compiler stages
- Redundant `if(clk)` in `always_ff` and recursive target collection
- `VariableId` collision in `entity_instance_outputs` across entities
- Parser infinite loop on real-world VHDL
- All VHDL parser gaps found across 6 stress-test projects
- 3 VHDL features to work end-to-end through MIR/codegen
- C++ and Metal shader compilation OOM/SIGKILL via serialization
- Clippy warnings across `skalp-lsp`, `skalp-verify`, `skalp-frontend`, `skalp-vhdl`

### New Crates

- `skalp-vhdl` — VHDL frontend (lex → parse → HIR lowering)
- `skalp-hir-codegen` — HIR-based code generation

## [0.1.1] - 2026-02-23

### Changed

- Rewrote README with accurate project structure, CLI command reference, and correct URLs
- Added CONTRIBUTING.md with build, test, and submission guidelines
- Added GitHub issue templates for bug reports and feature requests
- Set repository topics, homepage, and enabled Discussions

## [0.1.0] - 2026-02-22

Initial release of the SKALP intent-driven hardware synthesis language and compiler.

### Language

- Intent-first hardware design with progressive abstraction from dataflow to cycle-accurate RTL
- Clock domains as compile-time lifetimes preventing CDC bugs automatically
- Modern type system with traits, generics, const generics, and pattern matching
- Trait-based polymorphism for zero-duplication hardware component reuse
- Built-in verification with assertions, assumptions, and formal properties as first-class citizens
- Power intent attributes (`#[retention]`, `#[isolation]`, `#[level_shift]`, `#[pdc]`)
- Memory configuration attributes (block RAM, distributed, UltraRAM, register files)

### Compiler

- Multi-stage compilation pipeline: Frontend -> MIR -> LIR -> SIR -> Backend
- Code generation targeting SystemVerilog, Verilog, and VHDL
- Hierarchical gate-level synthesis with per-instance optimization
- NCL asynchronous circuit support for clockless, delay-insensitive designs
- AIG-based logic optimization with configurable pass sequences
- iCE40 FPGA backend with place-and-route and programmer support
- Clock domain crossing analysis with automatic synchronizer generation

### Simulation

- Compiled CPU simulation via C++ code generation
- Gate-level CPU simulation
- GPU-accelerated simulation via Metal on macOS
- Debug breakpoints with conditions (`#[breakpoint]`)
- Signal tracing with automatic waveform export (`#[trace]`)

### Tooling

- `skalp build` — compile SKALP source to HDL or gate-level netlists
- `skalp sim` — run simulations with CPU or GPU backends
- `skalp lint` — hardware-aware static analysis
- `skalp fmt` — code formatter
- `skalp new` — project scaffolding with starter templates
- `skalp verify` — formal verification via SVA generation
- Package manager with dependency management (`add`, `remove`, `search`, `update`)
- Language Server Protocol implementation for IDE support (VSCode, Vim, Emacs)
- VSCode extension (`vscode-skalp`)

### Standard Library

- Bitwise operations (CLZ, CTZ, popcount, bit reversal)
- Math functions (trigonometric, exponential, logarithmic, roots)
- Vector operations (arithmetic, dot products, cross products, normalization)
- Fixed-point arithmetic with Q-format, saturation, and rounding
- Common hardware primitives (FIFO, counters, UART, I2C, SPI)

### Platform Support

- Linux (x86_64)
- macOS (x86_64 and ARM64)
- Windows (x86_64)

[0.2.0]: https://github.com/girivs82/skalp/releases/tag/v0.2.0
[0.1.1]: https://github.com/girivs82/skalp/releases/tag/v0.1.1
[0.1.0]: https://github.com/girivs82/skalp/releases/tag/v0.1.0
