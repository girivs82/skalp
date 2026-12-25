# SKALP CLI Reference

Complete reference for all `skalp` command-line tools.

---

## Installation and Setup

```bash
# Clone and build
git clone https://github.com/skalp-lang/skalp.git
cd skalp
cargo build --release

# Add to PATH
export PATH=$PATH:$(pwd)/target/release

# Verify installation
skalp --version
```

---

## Global Options

All commands support these global options:

```bash
skalp [OPTIONS] <COMMAND>
```

**Options:**
- `-v, --verbose` - Increase verbosity (can be repeated: `-vv`, `-vvv`)
- `-h, --help` - Print help information
- `-V, --version` - Print version information

**Examples:**
```bash
skalp -v build              # Verbose output
skalp -vv build             # Very verbose (debug info)
skalp --version             # Show version
```

---

## Commands Overview

| Command | Purpose | Example |
|---------|---------|---------|
| `new` | Create new project | `skalp new counter` |
| `build` | Compile design | `skalp build design.sk` |
| `sim` | Simulate design | `skalp sim design.sk -d 100` |
| `synth` | Synthesize for FPGA | `skalp synth design.sk --device ice40-hx8k` |
| `program` | Program FPGA | `skalp program bitstream.bin` |
| `fmt` | Format source files | `skalp fmt src/*.sk` |
| `lint` | Check designs for likely mistakes | `skalp lint src/main.sk` |
| `test` | Run tests | `skalp test` |
| `ec` | Formal equivalence check (RTL vs gates) | `skalp ec design.sk` |

Run `skalp --help` for the full command list (including `pnr`, `analyze`,
`safety`, package management, and more) and `skalp <command> --help` for every
option of a command.

---

## `skalp new` - Create New Project

Create a new SKALP project with scaffolding.

### Usage
```bash
skalp new <NAME>
```

### Arguments
- `<NAME>` - Project name (required)

### Options
- `-h, --help` - Print help
- `-V, --version` - Print version

### Examples

**Basic project:**
```bash
skalp new my_counter
cd my_counter
```

**Creates:**
```
my_counter/
├── skalp.toml          # SKALP manifest ([package], [dependencies], [build])
├── Cargo.toml          # Rust project config (for testbenches)
├── README.md           # Project documentation
├── src/
│   └── main.sk         # Main SKALP source (counter example)
├── tests/              # Test directory
└── examples/           # Examples directory
```

**Generated `skalp.toml`:**
```toml
[package]
name = "my_counter"
version = "0.1.0"

[dependencies]

# Build defaults used by `skalp build` when no source argument is given.
[build]
main = "src/main.sk"
out_dir = "build"
```

**Generated `src/main.sk`:**
```skalp
entity Counter {
    in clk: clock
    in rst: reset
    out count: bit[8]
}

impl Counter {
    signal count_reg: bit[8] = 0

    on(clk.rise) {
        if (rst) {
            count_reg = 0
        } else {
            count_reg = count_reg + 1
        }
    }

    count = count_reg
}
```

---

## `skalp build` - Compile Design

Compile SKALP source to SystemVerilog, VHDL, or intermediate representations.

### Usage
```bash
skalp build [OPTIONS] [SOURCE]
```

The positional form `skalp build design.sk` is the usual way to build a single
file. With no source argument, `skalp build` reads the `[build]` section of
`skalp.toml` (falling back to `src/main.sk`).

### Common Options
- `[SOURCE]` - Source file, positional form: `skalp build design.sk`
- `-s, --source <SOURCE>` - Source file (default: `src/main.sk` / `skalp.toml` `[build] main`)
- `-t, --target <TARGET>` - Target output format (default: `sv`)
- `-o, --output <OUTPUT>` - Output directory (default: `build` / `skalp.toml` `[build] out_dir`)
- `--emit <STAGE>` - Dump an intermediate representation and exit (`hir`, `mir`, `lir`)
- `--optimize <PRESET>` - Synthesis optimization preset (default: `compress2`)
- `--no-synth-opt` - Disable synthesis optimization entirely
- `-h, --help` - Print help (see `skalp build --help` for the full list,
  including safety analysis, ML-guided optimization, and library options)

### Target Formats

| Target | Description | Output File |
|--------|-------------|-------------|
| `sv` | SystemVerilog (default) | `design.sv` |
| `vhdl` | VHDL | `<entity>.vhd` |
| `mir` | Mid-level IR (for debugging) | `design.mir` |
| `gates` | Gate-level netlist | `design_gates.v` + `design_gates.json` |

(`verilog` and `lir` targets are currently disabled — use `sv` and `mir`.)

When the design contains top-level `power_domain` declarations, the `sv`
target additionally writes IEEE 1801 power intent to `design.upf` next to
`design.sv`, reported as:

```
📄 Power intent: "build/design.upf"
```

See the [Power Intent Guide](../guides/power-intent.md). Designs without
`power_domain` declarations produce no UPF file.

### Examples

**Build a file (positional form):**
```bash
skalp build design.sk
# Output: build/design.sv
```

**Build using the project manifest:**
```bash
skalp build
# Uses skalp.toml [build] main / out_dir
```

**Build to VHDL:**
```bash
skalp build src/main.sk -t vhdl
# Output: build/<entity>.vhd
```

**Build to custom output directory:**
```bash
skalp build design.sk -o output/
# Output: output/design.sv
```

**Verbose build (see compiler phases):**
```bash
skalp -v build design.sk
```

### Mapping onto an Open PDK's Cells

`-t gates` maps onto Skalp's generic cell library unless `--library` names
another. Give it a PDK's Liberty file (`.lib`) and the design is mapped onto
that PDK's standard cells and written out with their real names and pins,
as the open ASIC tools (OpenROAD, OpenSTA, Yosys, LibreLane) read them:

```bash
PDK=~/.ciel/ciel/sky130/versions/<version>/sky130A
skalp build design.sk -t gates -o build/gates \
    --library $PDK/libs.ref/sky130_fd_sc_hd/lib/sky130_fd_sc_hd__tt_025C_1v80.lib \
    --library-exclude $PDK/libs.tech/openlane/sky130_fd_sc_hd/no_synth.cells \
    --library-exclude $PDK/libs.tech/openlane/sky130_fd_sc_hd/drc_exclude.cells \
    --library-frequency 100
```

| Option | Meaning |
|--------|---------|
| `--library <file.lib>` | The PDK's Liberty file for the corner to map at |
| `--library-exclude <file>` | Cells not to use: one name per line, `*` matches any text, `#` starts a comment. Repeatable. A flow's own lists (cells kept for clock trees, cells that fail DRC) go here |
| `--corner <name>=<file.lib>` | With `--lef`: the PDK's Liberty file of the same cells at another corner. The finished design is timed again with it and the result written as `design_timing_<name>.rpt`. Repeatable (see "Timing at other corners") |
| `--setup-corner <name>` | The `--corner` the setup checks are timed at while the design is built (sizing, buffers and placement for timing, load repair). Without it, the library of `--library` |
| `--hold-corner <name>` | A `--corner` the hold checks are timed at while the design is built (hold repair). Repeatable: each end is then checked where it has the least to spare. Without it, the library of `--library` |
| `--library-frequency <MHz>` | The frequency of clocks whose domain declares none (`'clk: 100MHz` declares one). The logic is mapped to fit the fastest clock |

It writes:

| File | Contents |
|------|----------|
| `design_gates.v` | Structural Verilog on the PDK's cells |
| `design.sdc` | The timing constraints the source declares (language specification, section 17.2): a `create_clock` for each clock port at its domain's frequency; a `create_generated_clock` at the output of each register that clocks other registers (a divider), named after the clock signal, with the ratio counted on the divider's logic (a declared ratio that disagrees is an error); a `set_clock_groups -asynchronous` over clocks that are not made from one another; for every other port the `set_input_delay` or `set_output_delay` it declares (`@ { input_delay: 2ns }`), against the clock of its domain, or a fifth of the period where it declares nothing (a port without a delay is a path no tool checks); a `set_false_path` through ports declared `static` (with a delay of zero, so that no port is left unconstrained); and on the pins of a register's flip-flops the exception its declaration carries (`#[multicycle(2)]` as `set_multicycle_path`, `#[false_path]` and the first register of a `#[cdc]` synchronizer as `set_false_path`, `#[max_delay(3ns)]` as `set_max_delay`). Not written when a clock has no frequency |
| `liberty_cells_left_out.txt` | Each library cell not used for mapping, with the reason (a scan flip-flop, a tristate buffer, an excluded cell) |

Every combinational cell with one output and at most six inputs is used:
the simple gates, and compound cells such as `a21o`, `o211ai`, `nand2b` and
`mux2i`, matched by their Liberty `function` under any order of their pins.
The mapper weighs cells by the `area` and the delays the library gives.
With a clock frequency it builds the smallest logic whose cells fit in 70%
of the period (the rest is left for wires, setup and I/O delays), or the
fastest it can where that is not enough. Without one it maps for area
alone. It uses the smallest drive strength of each gate; sizing is left to
the place and route flow, which knows the loads.

Each signal is built in the polarity its readers take: a cell may compute a
function or its complement and read each input plain or complemented, so a
value read only inverted comes from a NAND, not an AND and an inverter, and
a chain of multiplexers is one `mux2` a stage. A value read both ways is
one cell and an inverter (two cells where the inverter would miss the
clock period).

A design of several entities is synthesized as one netlist, so logic is
shared and simplified across entity boundaries and an output of a
sub-entity that nothing reads costs no cells. (On an FPGA library each
entity is still synthesized on its own.)

An addition and a subtraction of the same operands, of which a select
picks one (`if sub { a - b } else { a + b }`, or two arms of a `match`),
are built as one adder. An unsigned comparison of the same operands that
is read only on the subtraction's side is that adder's carry out. This holds
for `+` and `-` from the standard library too: its adder, written with a
carry in, is built as the plain addition or subtraction it computes.

A library whose every flip-flop has a reset (IHP's sg13g2 has no
other) still builds registers without one: such a register is a
flip-flop with a reset whose reset pin is held off by a tie cell of its
own (tie-high for a pin that resets when low), on a net named
`<register>.reset_off`. A library with neither a plain flip-flop nor
the tie cell for that is refused, and a netlist in which a reset pin
is left open does not pass the check before it is written.

Things a standard-cell library cannot build are reported as errors, not
approximated: a register that loads on the falling clock edge is one today.
A standard cell powers up holding an unknown value, so a register's start
value (`signal r: bit[4] = 0`) holds on the chip only once the register has
been reset; registers that start at 1 are counted in a warning.

### Placing on an Open PDK's Cells

Add the PDK's LEF files (its technology LEF and its cell LEF) and the
netlist is also placed into standard cell rows:

```bash
skalp build design.sk -t gates -o build/gates \
    --library $PDK/libs.ref/sky130_fd_sc_hd/lib/sky130_fd_sc_hd__tt_025C_1v80.lib \
    --library-exclude $PDK/libs.tech/openlane/sky130_fd_sc_hd/no_synth.cells \
    --library-exclude $PDK/libs.tech/openlane/sky130_fd_sc_hd/drc_exclude.cells \
    --lef $PDK/libs.ref/sky130_fd_sc_hd/techlef/sky130_fd_sc_hd__nom.tlef \
    --lef $PDK/libs.ref/sky130_fd_sc_hd/lef/sky130_fd_sc_hd.lef \
    --tap-cell sky130_fd_sc_hd__tapvpwrvgnd_1 --tap-distance 13
```

| Option | Meaning |
|--------|---------|
| `--lef <file>` | A LEF file of the PDK. Repeatable; the technology LEF (units, sites, layers) must be among them |
| `--tracks <file>` | Where the routing layers' tracks lie, for a PDK whose technology LEF does not say it as its cells' pins are drawn: lines `<layer> X\|Y <offset> <pitch>` in microns, as the `tracks.info` of OpenLane's settings for the PDK. The layers and directions named take these in place of the LEF's `OFFSET` and `PITCH`. See "Another PDK: gf180mcu" below |
| `--utilization <percent>` | How full the rows are to be (default 50): the area of the design's cells over the row area the well taps leave |
| `--tap-cell <cell>` and `--tap-distance <microns>` | The well tap cell to put in the rows, and the largest distance the process allows from any point of a row to a tap. Without them no taps are placed |
| `--max-slew <ns>` | The slowest transition a cell's output may have once the design is placed (default: half the library's `default_max_transition`). See "Repairing the loads" below |
| `--slew-margin <percent>` | How far below `--max-slew` the loads are repaired to, in percent of it (default 1; 0 repairs to the limit itself). See "Repairing the loads" below |
| `--extraction-rules <file>` | The PDK's parasitic extraction rules in OpenRCX's format (sky130: `libs.tech/openlane/rules.openrcx.sky130A.nom.calibre`), from which each net's wire is weighed. See "What a wire weighs" below |
| `--driving-cell <cell>` | The library cell taken to drive every input port that states no `input_transition` in the source: a buffer or an inverter of the `--library`. Works with `--library` alone too (it is then only written to `design.sdc`). See "What drives the inputs" below |
| `--no-repair` | Place the netlist as synthesized: no drivers sized up, no buffers added |
| `--no-timing-driven` | Place for the least wire alone: when a setup check fails, do not size the cells on the failing paths and do not place again with the nets weighed by their timing slack. See "Sizing for timing" and "Placing for timing" below |
| `--clock-buffer <cell>` | Cells of the library to build clock trees from; `*` matches any text (sky130: `'sky130_fd_sc_hd__clkbuf_*'`). Repeatable. They are read even when a `--library-exclude` list names them, and are then for clocks alone; named by no such list they also serve load repair as buffers for heavy nets (see "Repairing the loads"), and are still no cells for logic. Without it the trees take the library's ordinary buffers. See "Clock trees" below |
| `--max-clock-slew <ns>` | The slowest transition a clock net may have: the trees are built to it (default: the target of `--max-slew`) |
| `--no-clock-tree` | Leave each clock as one net, and time the design with ideal clocks |
| `--fill-cell <cell>` | Cells of the LEF files to fill the rows with once the wires are drawn; `*` matches any text. Repeatable (sky130: `'sky130_fd_sc_hd__decap_*'` and `'sky130_fd_sc_hd__fill_*'`; gf180mcu: `'..__fillcap_*'` and `'..__fill_*'`; IHP: `'sg13g2_fill_*'`). Every site no cell stands on gets one in `design_routed.def` and `design_routed.gds`, the widest that fits first, and of two as wide the one whose name was given first; the netlist does not name them. A fill cell must be of class `CORE SPACER` with no pin but power and ground. One with metal that is no pin (the plates of a decoupling cell, the local interconnect of sky130's fill cells) is put only where that metal keeps its layer's spacing from every drawn wire; where it does not, the next cell that fits is taken, and a site no cell can take is left free and counted in the build's output. Without fill cells the PDKs' well and implant rules are broken at every free site, and LVS finds the wells in pieces |
| `--diode-cell <cell>` | Antenna diodes of the library; `*` matches any text (sky130: `sky130_fd_sc_hd__diode_2`, gf180mcu: `'*__antenna'`, IHP: `sg13g2_antennanp`). Repeatable. A gate that still bears more of its net's metal than the antenna rules allow once the wires are drawn gets one on its net, beside it. They are read for that alone, even when a `--library-exclude` list names them or the library marks them not to be used. Without the option no diode is added. See "Antenna rules" below |
| `--hold-buffer <cell>` | Cells of the library to add delay with where data comes too early for a hold check; `*` matches any text (sky130: `'sky130_fd_sc_hd__dlygate4sd*'`). Repeatable. They are read for that alone, even when a `--library-exclude` list names them, and are used beside the library's ordinary buffers. See "Hold repair" below |
| `--hold-margin <ns>` | How much later than its hold check asks the earliest data must come (default 0): delay is added to that, as room for what routing changes |
| `--no-hold-repair` | Add no delay where data comes too early: hold violations are reported only |
| `--no-global-route` | Do not route the nets over the routing grid: no congestion report, no `design.guide`, and timing stays that of the placement's estimated wires. See "Global routing" below |
| `--pad-ring <file>` | A pad ring to set round the core: a file that names the pad cells' site, the corner and filler cells, the space to the chip's edge, and side by side each pad with the port it carries. The pad cells' LEF goes with `--lef`, their GDS with `--cell-gds`. See "A pad ring" below |
| `--pad-library <file>` | The pad cells' Liberty library, at the corner of `--library` (with `--pad-ring`): timing then runs from bond pad to bond pad. See "Timing through the pads" below |
| `--pad-corner <name>=<file>` | The pad cells' library at the `--corner` of that name. With `--pad-library` every `--corner` needs one. Repeatable |
| `--pad-load <picofarads>` | What each output's bond pad drives outside the chip (default 0), with `--pad-library` |
| `--cell-gds <file>` | The PDK's GDS file of its cells' layouts (`CELL_GDS` or `GDS_FILES` in a LibreLane PDK configuration). Repeatable. With `--gds-layer-map` the routed design is written as `design_routed.gds`. See "The layout as GDS" below |
| `--gds-layer-map <file>` | The PDK's stream-out layer map: the GDS layer for the wires, vias, pins and pin names on each LEF layer (`KLAYOUT_DEF_LAYER_MAP` in a LibreLane PDK configuration) |
| `--finish-step <command>` | A step of the PDK's own flow to run on `design_routed.gds`, as a command line; in it `{in}` is the layout to read, `{out}` the one to write, `{width}` and `{height}` the chip's size in microns. Repeatable: each step reads what the one before wrote, and the last writes `design_chip.gds`. Needs `--cell-gds`. A chip's seal ring and density fill are drawn this way by the PDK's KLayout scripts; the program a step names must be installed where the build runs. See "Finishing the chip" below |
| `--no-detailed-route` | Do not draw the routed nets' wires on the tracks: no `design_routed.def`. See "Detailed routing" below |
| `--power-strap-pitch <microns>` | The most from one power strap to the next of the same net (default: ten row heights): as many straps as keep within it are spread evenly over the core. See "The power grid" below |
| `--power-strap-width <microns>` | The least width of a power strap (default: what the layer and the vias need) |
| `--no-power-grid` | Lay no power grid: the DEF has no power nets, straps or vias |

It writes `design_placed.def`: the die, the rows, the routing tracks, every
cell of `design_gates.v` under the same instance name on a site of a row,
the well taps (fixed), and a pin for every port bit on a routing track at
the die's edge. OpenROAD reads it with `read_def` after the LEF files.

The steps are a floorplan (a core sized from the cells' area, rows turned
alternately, taps at both ends of every row and in a checkerboard between,
pins on the two lowest routing layers above the cells' own), global
placement for the least wire (SimPL: a wirelength-only placement pulled
together with one spread evenly over the rows), legalization onto the rows
with the least movement (Abacus), and local moves, swaps and mirrorings
that shorten the wires further. The placement is checked before it is
written: every cell on sites of a row, turned as the row is, overlapping
nothing.

**Repairing the loads.** Synthesis maps each gate at its smallest size
without knowing its wires, so a net with many readers, or a long one, can
load its driver beyond what switches cleanly, and the PDK's timing analysis
then reports slew and capacitance violations. Once the cells have places
the loads are known (the capacitance of the pins a net reaches, plus that
of its wire), and each net is checked against what its driver's Liberty
transition tables and `max_capacitance` allow:

- a driver over its load is replaced by the smallest cell of the same
  function and pins that drives the load in time and is no slower into
  it than the driver is (a buffer with a second stage inside drives a
  large load at a sharp edge, but its output switches later than that of
  the plain buffer it would replace);
- where no such cell is, the net's readers are split into groups by where
  they are, each small enough for a buffer, and a buffer is placed in the
  middle of each group: of the buffers that drive the group within the
  transition target, the one through which the group gets its edge
  soonest by the library's figures, counting what the buffer's input
  adds to the driver's delay and the buffer's own delay into the group
  (the smallest among equals). A delay cell the library lists as a
  buffer drives a load in time and a nanosecond late, so it is taken
  only where there is nothing else. The buffers are the library's
  ordinary ones and, of those named with `--clock-buffer`, the ones no
  `--library-exclude` list names: a library with no cells of its own
  for clock trees (IHP's) has all its buffers named for them, and they
  are its buffers for a heavy net as well. An input port with no
  `--driving-cell` is taken to drive what the strongest of these
  buffers does;
- the new and the widened cells are legalized with as little movement of
  the rest as possible, and the loads are looked at again, until nothing
  is over.

The netlist changes, so `design_gates.v`, `design.sdc` and
`design_placed.def` are all written after the repair and describe the same
cells; a buffer's net is named after the net it repeats (`n42_buf0`).
Clock nets are left as they are: a clock tree is built for them once the
design is placed for good (see "Clock trees" below). The build prints what
it did:

```
🔧 Load repair (transitions within 0.75 ns, repaired to 0.7425 ns): 2 nets over their driver's load, 1 drivers sized up, 1 buffers added
```

The target is deliberately tighter than the library's limit, because
clock trees and routing detours add load later. A library that gives no
`default_max_transition` is placed without repair unless `--max-slew`
is given.

The loads are repaired to a little less than the target, by
`--slew-margin <percent>` (1 by default): every net, measured on its
estimated and then on its drawn wires, is repaired to 99% of it, and
the line reads `transitions within 0.75 ns, repaired to 0.7425 ns`.
The repair goes by this flow's own measure of each wire, and a sign-off
extraction measures a little differently, so a net left just within
the target here can be just over it there: on sky130 a net of 71 pins
that this flow measured at 0.7453 and 0.7488 ns was 0.7504 and
0.7540 ns after extraction, 0.7% more. Nets are reported as too slow
only beyond the target itself, and `--slew-margin 0` repairs to the
target. A margin is not free: every net inside it is another repair,
and another cell on a path that sets the clock's period can cost slack
there. Measured on fourteen sky130 builds against no margin: 1% changes
the two with a net inside it (the ALU behind a driving cell, worst
setup slack 0.02 to 0.03 ns less of 0.70 ns); 2% also buffers one more
input of the hierarchical ALU behind a driving cell (0.04 ns less); 5%
costs that design 0.14 ns.

What a driver can drive is read there from a straight line through its
transition table: for a sharp edge at the driver's own input, and a wire
without resistance. Timing analysis knows more, so the loads are looked
at twice again, against the transitions it measures on every net (at the
driver and at the slowest pin along the wire):

- once the design is placed and timed, with the edges each cell really
  gets at its inputs: a buffer behind a slow input port is slower than
  its load alone says;
- once the wires are routed (drawn, unless `--no-detailed-route`), with
  each net's wire as it is: the nets with the most pins are the ones
  whose wire is hardest to foresee.

A net measured slower than the target is held to as much less than the
target as the measurement was over the line. Its driver is sized up
where a stronger cell will do. Where none will, a buffer or an inverter
gets a copy of itself beside it (reading what it reads, net
`<net>_copy0`) that takes the readers far from it, so no path is a cell
longer; behind any other driver the readers are parted behind buffers.
The design is then measured again, for up to four rounds each. After
routing that means routing again, but only what the repair touched: a
net whose ends are in the same grid cells keeps its global route, and a
net with the same global route and every pin where it was keeps its
wires as drawn, so long as they are still clear of everything else
where they lie. The nets of the changed and the moved cells are routed
anew, and take up kept wires where they find no way past them. A net
still slower then is
named in a warning. Clock nets are their trees' business (they are
measured on the routed wires too: see "Clock trees"), and the net of
a port that declares an `input_transition` slower than the target is
not counted for that edge.

```
   Measured on the placed design, 1 nets were still slower than that: 1 cells sized, 0 copied, 0 buffers added
   On their routed wires 2 nets were slower than that: 1 cells sized, 1 copied, 0 buffers added, and the design routed again once
```

**What a wire weighs.** No wire exists when the loads are repaired, so a
net's wire capacitance is worked out from what placement tells of the wire
it will get. Nothing in it is fitted to routed designs; the inputs are the
placement, the LEF's geometry and the PDK's own extraction tables.

- *Length and layers.* A spanning tree over the net's pins, each
  connection one horizontal and one vertical run, on the lowest horizontal
  and vertical routing layers above the layer the cells' signal pins are
  on (met1 and met2 on sky130).
- *Vias.* A routed wire goes through vias, and on a process with thick
  metal and small cuts they are most of its resistance (IHP's lower
  cuts are 20 ohm each, as much as 40 um of wire: the routed write
  clock of the FIFO has 245 ohm of metal and 90 vias). The tree counts
  the ones a route cannot do without, each with its cut's resistance
  from the LEF: the driver's own, from its pin up to the layer its wire
  leaves on; one between the two layers where a connection turns its
  corner; and one where a connection leaves a point on the other layer
  than the wire came to it on. A connection round a corner may be
  routed as either L, so it leaves and arrives on either layer, half
  each, and the vias are counted by those shares. A reader's own vias
  down to its pin carry that pin alone and are left out. A router's
  detours and jogs add more, and its tree is not this one: summed over
  the nets of IHP's FIFO and ALU, the delay of a wire to its far pin as
  placed is 81% and 86% of what it is as routed (15% and 12% before
  the vias were counted), with single nets between half and one and a
  half times.
- *Neighbours.* In a dense process close to half of a routed wire's
  capacitance is to the wires beside it, so how near those are matters as
  much as the length. Every net's tree, every cell's own metal (pins and
  internal wiring) and the power rails along every row are laid over a
  grid, each shape on every track whose centre line it covers; the share
  of a grid square's track length they take up is the chance that any one
  track beside a wire there holds metal. The nearest neighbour on a side is then
  one pitch away with that chance, two pitches away with the chance that
  the first track is free and the second is not, and so on.
- *The process.* The extraction rules (`--extraction-rules`, the file the
  PDK's parasitic extractor reads) tabulate, from a field solver, the
  capacitance per length of a wire on each layer against the distance to
  its neighbour, for each combination of layers under and over it. The
  estimate is the expectation of those tables over the neighbour distances
  above, and over how much of the wire the adjacent layers cover. Cover
  is counted as the extractor counts it: a wire that crosses on the next
  layer keeps the whole of its track, a pitch wide, from the wire over
  or under it, and a rail or strap of the power grid the whole of every
  track it touches; a wire that runs the same way is no cover, and
  neither is the cells' own metal, which the extractor never sees.

Checked against OpenROAD's routing and OpenRCX's extraction of three
sky130 designs (2,393 nets): the estimated share of occupied tracks
matches the routed one (met1 43 to 48%, met2 20 to 32%), and length is
within 1% in total. Two things are left out and make the capacitance read
somewhat low: wire a full layer pushes onto higher layers, and the
extractor's diagonal coupling between parallel wires two layers apart.

Without `--extraction-rules` a wire is weighed as if it were alone over
the substrate, from the LEF's `CAPACITANCE` and `EDGECAPACITANCE`. That
leaves the neighbours out and reads low (by about half on sky130), and the
build warns of it.

`skalp check-placement` prints the same estimate for any placement, and
writes it per net with `--wire-report nets.csv` (net, pins, microns on
the horizontal and the vertical layer, femtofarads), to compare with a
parasitic extraction of the routed design.

**Timing after placement.** When the design has a clock with a known
period, the placed netlist is timed, and the build writes
`design_timing.rpt` (the clocks, the worst slack of each kind, and the
worst paths pin by pin), `design_timing.csv` (every end checked: pin,
check, edge, launching and reading clock, arrival, required time and
slack in nanoseconds) and `design_placed.spef` (the wires it was timed
with). Once the nets are routed the timing reported and written is that
of the routed wires (see "Timing from the routes" below). Like the wire
estimate, nothing in it is fitted:

- *Cells.* A cell's delay and its output's transition time are read from
  the library's tables at the transition on its input and the load on its
  output, for a rising and a falling output apart. A table is followed on
  straight lines between and beyond its points, as the PDK's own timing
  tools read it.
- *Loads and wires.* A net's load is the capacitance of the pins it
  reaches (the library's figure for a rising and for a falling net) plus
  that of its wire, estimated as above. Where the library gives a pin a
  range (`rise_capacitance_range`, `fall_capacitance_range`: what the
  pin takes moves with the state of the cell's other pins; IHP's sg13g2
  does for every pin), the latest arrivals are timed with the most of
  it and the earliest with the least, as OpenSTA times them, and the
  limits on a net's load and transition are kept with the most. A real
  gate is no capacitor, and that is a known limit of what a library of
  tables can say: against a circuit simulation of IHP's cells a reader
  takes about 1.2 times its library figure over the whole edge when
  its own output switches with the net, and about 0.83 times when its
  other inputs hold the output still; the difference is taken in the
  second half of the edge, as the output moves, and the range's ends
  describe the first half. With the most of the range at every reader
  (as here and in OpenSTA) the middle of the driver's edge on a heavy
  net comes 10% to 14% later than with the real gates (safe for
  setup), and its transition time is off by 4% to 5% on average, too
  slow or too fast with what the readers' other inputs are at (worst
  seen: 9% too slow, 5% too fast). The wire's resistance comes from
  the LEF (sheet resistance over the wire's width). Each pin is, from
  the driver, a wait and then one time constant: the two have the mean
  of the wire's answer there (the Elmore sum over the tree: each
  connection's resistance times the capacitance beyond it) and its
  spread about that mean (from the tree's second moment). A pin near
  the driver is all time constant; the far end of a long wire waits
  first, then rises. The driver's edge goes through that as it is at
  the driver's pin (see the next point; a port's edge, of which only a
  transition time is known, as a straight ramp), and its delay and its
  transition time at the pin are read between the library's own
  thresholds. A sharp edge is through one time constant in 0.69 of
  it, a slow straight one in all of it, and an edge that is still
  bending as it passes its middle takes longer than that: a cell's
  output on a heavy net is such an edge, and on the far readers of a
  net of seventy pins behind a kilohm of wire that is a twentieth of
  the wire's delay (10 ps of 200 on IHP's sg13g2, against a circuit
  simulation of the same stage).
  A library may state its transition times as the time between
  its thresholds divided by a factor (`slew_derate_from_library`:
  gf180mcu measures from 30% to 70% and divides by 0.5); the edge a
  wire has shaped is then stated the same way, since the cells' tables
  are read with such figures.
- *What a driver sees.* A wire's resistance hides the far part of a net
  from a fast edge. The net is reduced to a capacitor at the driver and
  one behind a resistor (matching the first three moments of the tree),
  and the driver's tables are read at the capacitance that takes the
  charge the net really takes in the stretch of the edge that decides
  the figure: up to the edge's middle for the delay, between the slew
  thresholds for the transition time. On such a net the output also
  moves differently than into any one capacitor: fast at first, then in
  a slow tail as the far part follows. So the cell is taken as the
  source its tables describe around that load: a current that follows
  a ramp at the cell's input and falls off as the output nears its
  rail, by a power of what is left of the swing. The power is read off
  the two tables side by side. A resistor's delay grows half as fast
  with its load as its transition time (20% to 80%); a current that
  stays as it is to the end of the edge, 0.83 as fast; a real cell is
  between the two (IHP's sg13g2: 0.69 rising and 0.74 falling, on
  every cell). That source drives the reduced net, step by step in
  time, and the edge at the cell's pin is what goes on through the
  wire to each reader. On a short wire its transition time is the
  table's value. Taken as a resistor (as delay calculators that fit a
  resistor to the tables take it), a cell ends its edge too slowly
  behind a wire: on IHP's heavy nets the transition at the driver came
  out 4% to 16% longer than a circuit simulation has it. One figure
  from the tables leaves the shape of the falling off open, though, and
  a second reading of the same figure is kept beside the first: a
  transistor's own current, steady while it is saturated and falling
  off below that as a transistor's does, which ends as a resistor and
  draws a longer tail behind a wire. The delay a wire adds is the first
  reading's. The transition time of an edge at its latest (for setup,
  and for the transition limits) is the slower of the two, at the
  driver and at every reader; an edge at its earliest keeps the first.
  On IHP's heaviest nets that is within about 1% of the simulation,
  rising and falling, where the first reading alone ended rising edges
  2% to 4% too soon.
  Where a transistor's current begins to fall off is the cell's own,
  whatever it drives, but its tables tell it only where the output is
  slow against everything before it in the cell. Under a light load (a
  strong buffer on a clock net, in the first stretch of a table that
  begins at 1 fF) the edge is over in the time the cell's inside takes,
  and the tables read there as a current that never falls off. So the
  second reading takes the later of two beginnings: the one the tables
  give at the net's load, and the one they give at the heaviest load
  they hold, for the sharpest edge at the input. Simulated alone, IHP's
  sg13g2_buf_16 has the same shape of edge into 218 fF as into 2,400 fF;
  into 51 fF at its pin and 301 fF behind 220 ohm, the far end's
  transition is 152.8 ps rising and 125.1 ps falling in the circuit,
  159.7 ps and 135.4 ps as read from the simulated cell's own tables
  (143.6 ps and 113.8 ps with the beginning read at the load alone: too
  sharp, and a clock tree was built over its limit on it). At the
  driver's pin the reading is on the slow side: 102 ps and 70 ps against
  92 ps and 59 ps.
- *Checks.* Arrivals are followed from every flip-flop's clocked output
  and every input port to every flip-flop input and output port, the
  latest and the earliest apart, once for each clock edge that launches
  data. The latest must leave the flip-flop's setup time (from the
  library, at the data's transition) before the next edge that reads it;
  the earliest must stay its hold time after the edge that launched it. An
  asynchronous reset's release is checked the same way against its
  recovery and removal times.
- *Constraints.* The clocks, the ports' delays and the exceptions are
  those `design.sdc` states, taken from the same place: a path between a
  clock and one divided from it is checked over the nearest pair of their
  edges, paths between unrelated clocks are not checked, a
  `#[multicycle(N)]` register has `N` periods, a `#[max_delay(T)]`
  register has `T`, and nothing is checked into a `#[false_path]` or
  `#[cdc]` register or out of a `static` port.

While the design is placed, clocks are ideal: every flip-flop sees its
clock's edge at the same moment, sharp, which is what can be said before
a clock tree is built. The timing the build reports and writes is taken
after the trees are built, with each clock followed through its tree (see
"Clock trees" below). Pulse widths, clocks gated by logic, and paths
that start at a clock used as data are not looked at. A design that
fails its timing is still written, with a warning.

`design_placed.spef` holds each net's estimated wire as the tree of
resistors and capacitors the analysis used, in the format extraction
tools write routed wires in, so another timing tool can time the
placement with the same wires:

```tcl
read_liberty cells.lib
read_verilog build/gates/design_gates.v
link_design Counter
read_sdc build/gates/design.sdc
read_spef build/gates/design_placed.spef
report_checks
```

**Sizing for timing.** Load repair leaves a net alone once it switches
within the transition target, and such a net can still be slow: a small
cell into thirty pins switches cleanly and late. Where every setup check
is met that costs nothing, and the cells stay as synthesis and load
repair left them (slack a design does not need is not worth the area).
When a setup check fails on the first placement, the cells on the
failing paths are sized before any cell is moved:

- the placed netlist is timed, which gives every net its slack;
- the driver of each net on a failing path is replaced by the cell of
  the same function and pins through which the path is soonest by the
  library's figures: what the cell gains into the net's load as placed,
  less what its heavier inputs cost the cells that drive them, where
  those are on a failing path too. The cell must drive the load within
  the transition target and gain more than a fiftieth of the driver's
  delay;
- the new cells are legalized, the loads are repaired for what they
  weigh, and the result is timed. A round is kept only if timing
  measures it better (worst setup slack, then total negative slack). A
  round that is not, because every stronger cell also loads the one
  before it, is tried again on the worse half of the failing paths, and
  so on to the worst eighth;
- this goes on for up to twelve rounds, until timing is met, no cell
  gains, or the rows have no room for wider cells.

Where a setup check still fails then, buffers take load off the failing
nets, round by round in the same way (each round legalized, repaired,
timed, and kept only if timing measures it better; a round that is not
is tried on the worse half of the failing paths):

- timing gives every reader of a net its own slack. A failing net is as
  late as its latest reader needs it, and its other readers load the
  driver all the same. The readers with slack to spare over the net's
  (more than one and a half times what a buffer takes into them) go
  behind a buffer beside the driver: of the buffers that drive them
  within the transition target, the one that reaches them soonest (as
  in "Repairing the loads"), or several buffers in their midst where
  one cannot drive them all. The driver is left with the readers that
  decide its timing, the buffers' inputs and less wire;
- where a weak driver's readers all wait for it and the library has no
  faster cell of its kind (IHP's `sg13g2_stdcell` has one size of
  `nand4`), all its readers go behind one buffer beside it, if the
  driver into the buffer and the buffer into the readers are together
  sooner than the driver alone, by the library's figures;
- a net is changed only if its driver gains more than a fiftieth of its
  delay. A net driven by an input port is changed only with
  `--driving-cell`: without one the port's edge is taken as given, and
  nothing loads it.

After the buffers the cells are sized once more, for the loads the
buffers left them.

```
🎯 Sized for timing: 53 cells on failing paths replaced by faster ones and 20 buffers put before readers the paths do not wait for, worst setup slack -0.520 ns, from -1.174 ns
```

All of that is decided on wires as placement estimates them. Once the
wires are routed (drawn, unless `--no-detailed-route`),
a path can fail by a little that met its timing before, or the other
way round. Where a setup check fails on the wires, after the loads, the
clock trees and the antennas are repaired on them, the cells on the
failing paths are sized once more, by the slack each net has on its
wires:

- the cells stay where they are (one that is wider now takes the nearest
  room in its row), the nets a round touched are routed again, the
  others keep their wires, and the design is timed on the wires;
- a round is kept only if that is better (worst setup slack, then total
  negative slack) and nothing is the worse for it: no more nets slower
  than the transition target, in the design or in its clock trees, no
  more nets without wires, and no more gates over an antenna limit. A round that is not kept is tried on the
  worse half of the failing paths, as before placement;
- routing is the dear part of a round, so a round is routed only if
  it has a chance: not where it changes the same cells as a round
  already tried, and not where the design with the wires as placement
  estimates them is already more than 5 ps worse for it (on the rounds
  measured, the estimate and the drawn wires agreed on what a round
  gains or loses within some 20 ps, and no round the estimate timed
  worse by more than 7 ps was better on its wires);
- at most twelve rounds are routed, kept or not.

```
   On their routed wires the paths failed a setup check (worst slack -0.020 ns): 1 cells on them replaced by faster ones, and the design routed again once (worst slack 0.050 ns)
```

The rounds that were routed and not kept are counted on the same line
(`; 3 more rounds were routed and not kept`), since their routing is
part of the build's time, and so are those that were not routed. Where
none was kept the line says that instead:

```
   On their routed wires the paths failed a setup check (worst slack -0.978 ns): faster cells on them were routed in 2 rounds and not kept, being no better there or worse for a rule; 2 rounds were not routed, being worse already on estimated wires or the same as one tried
   On their routed wires the paths failed a setup check (worst slack -0.320 ns): no faster cells on them were worth routing; 4 rounds were not routed, being worse already on estimated wires or the same as one tried
```

This is worth most where a path fails by tens of picoseconds: the
library's figures say which cell should be faster into a load, and on
drawn wires many a round they choose measures slower and is not kept. A
design that fails by a large part of its clock period gains little
here.

`--no-timing-driven` turns all of this off together with placement for timing.

**Placing for timing.** The first placement is for the least wire. When
a setup check still fails after sizing, the design is then placed again
for timing,
for up to eight rounds or until every setup check is met (a design that
meets its timing keeps the placement for the least wire: slack it does
not need is not worth longer wires):

- the placed netlist is timed, which gives every net its slack: how much
  later its driver could switch with every check beyond it still met;
- a net's weight grows by how close its slack is to the worst (a net on
  the longest path is multiplied by five, one with a whole path's delay
  to spare keeps its weight, and the fourth power of that scale between,
  so that the few nets that decide the timing are the ones pulled short).
  How close a net is to the worst is told apart in steps of a part in
  1024 of the longest path's delay: timing is worked out with
  exponentials and powers, which two machines' mathematics libraries
  give differently in the last digit, and placement makes another
  layout of weights that differ there. In steps, a build is the same
  on every machine.
  A net that stays critical gains weight round after round;
- the cells are placed again on the same floorplan with those weights
  (global placement, legalization and the local moves all count a net's
  wire by its weight), the loads are repaired, and the result is timed.

The placement written is the one of all rounds with the best timing it
measured (worst setup slack, then total negative slack), so it is never
worse than the placement for the least wire. A round that times better
is kept only if its wires still fit: its nets are routed over the
routing grid (see "Global routing"), and it may leave no more wires
beyond the tracks of their crossings than the placement the rounds
began from, or than a hundredth of the tracks its wires take. A
detailed router finds those few a way; a placement with far more does
not route (on a dense sky130 ALU a round with twice the wire of the
first placement, kept for 0.03 ns, left some 900 wires beyond their
tracks, and the wires were not drawn in a quarter of an hour). When a
round is refused for that the build says so:

```
   A placement that timed better was not kept: its wires did not fit the tracks
```

In rows too full to seat
the cells again (those sized for timing are wider) or to repair the
loads of a new placement, the rounds end there and the best placement
so far stands. Where the rows have no room for even one new placement,
the cells added for timing may be what fills them: placing again is
then tried from the design as it was before the last round of sizing
or buffers that was kept, then before the one before, until there is
room. What comes of it stands only if it times better than the design
with all those cells as it was placed, and the build says what was
taken back:

```
   0 cells sized and 35 buffers for timing were taken back: with them the rows had no room to place the design again
```
 The gain is paid for with
longer wires on the nets that had time to spare, and the build prints
both. The nets keep their weights for the rest of the build: the steps
after it (measured load repair, clock trees, hold repair) put new cells
into the placement and shorten its wires again by local moves, and those
moves count a net's wire by its weight too. Counted without, they moved
the cells of the critical paths back to where the least wire is (sky130
ALU behind a driving cell: 233 cells, by up to 80 um, and the worst
setup slack with ideal clocks went from 0.079 ns to -0.120 ns).

```
🎯 Placed for timing: worst setup slack 0.125 ns, from -0.288 ns placed for the least wire (1 rounds; wirelength 21022 um, from 19257 um)
```

`--no-timing-driven` keeps the placement for the least wire. The weights
and the number of rounds are the placer's own choices, not measurements;
what they gain is measured by the timing analysis above each round.

**Clock trees.** A clock port cannot drive every flip-flop of a design
itself, and an edge that reaches them at different moments takes time
from the paths between them. Once the placement is settled, each clock
net is replaced by a tree of buffers:

- the clock's pins are halved by position, across the longer side of the
  box around them, again and again until one buffer brings the clock
  to every pin of each group with its transition inside the limit: the
  buffer's edge on the pins and the wire of the group, from its own
  tables and followed through the wire to each pin as timing follows
  it at its latest (see "What a driver sees"). A level is built before
  the one above it, so the clock is first taken to come into its
  buffers with a usual transition (the middle one of the buffer's
  tables, and no slower than the limit); with the whole tree there,
  what each level brings to the next is worked out from the source
  down (a clock port's edge as timing takes it: a clean step, its
  stated transition, or its driving cell's), and the tree is built
  again on those until it is built on what it brings itself. Every
  group is halved
  the same number of times, so the groups of a level hold the same number
  of pins to within one;
- every group gets the same buffer cell, the smallest that does so for
  every group, placed at the middle of its pins; the buffers are the
  pins of the next level, which is built the same way, up to a single
  buffer at the clock's source. A clock port always drives exactly one
  buffer, since nothing is known about what drives the port;
- a buffer below the top level then leaves the middle of its pins for
  the side of them that faces the buffer above it, as far as it still
  drives its pins within the limit: the wire from the buffer above is
  shorter for it, and the clock earlier;
- the buffers are legalized into the rows with as little movement of the
  other cells as possible, and stay there: when the wires of the design
  are made shorter afterwards by moving cells, a tree's buffers are not
  moved. What a tree was built to bring to its flip-flops is then what
  timing finds on it as placed, to a few parts in a hundred (the length
  of a net is judged by the box around its pins, which says nothing of
  where in it the driver should be: the buffer a clock port drives
  would go to the port at the edge of the die);
- the design is timed with the trees as placed. A clock whose edge is
  slower at a flip-flop than the limit (a tree is built on estimates of
  its groups' wires) gets its tree built again from the same placement,
  to a limit tighter by as much as it was over than what it was built
  to bring, up to four times. If it is still over, the build says so;
- once the design is routed, the trees are measured on the wires as
  drawn. A tree is built on an estimate of its wires, and a net of it
  can be slower on the real ones than the limit, less the margin of
  `--slew-margin`. It is then mended with the tree's shape kept: every
  buffer of the net's level is changed for the same stronger cell, the
  smallest with which the whole level comes within the limit. Where
  the library has none strong enough, every buffer of the level gets a
  copy beside it that takes half of its pins, as if the tree had been
  halved once more there; the level above, which drives the copies too,
  is strengthened in the same way and in the same round where it would
  be too slow with them, and a clock's first buffer and its copy get
  one buffer over them, so that the port still drives one. No other
  cell moves, only the nets that changed are routed again, and the
  trees are measured again, up to four times. The hold checks on the
  routed wires come after this, with the clocks as they are then;
- within its limit a tree is as light as it can be, and a light tree
  brings the clock later and less evenly. That is worth more buffers
  only when a check fails with it: then the clocks of the failing checks
  are built again to half the transition they have, up to four times,
  and the trees kept are those of all rounds that fail the least. A
  tree built tighter that its source cannot drive is not among them,
  and ends the rounds: where no buffer drives more than two of the
  level below within the tighter limit, the tree is a buffer for every
  other flip-flop with levels of them above, and early data is delayed
  for far less by hold repair. A tighter tree is more buffers: where
  the rows have no room for them the rounds end as well, the trees
  there was room for stand, and the build says so (`The rows have no
  room for the buffers of tighter trees: these are the tightest that
  fit`). Only the first trees must fit. A design that meets its timing
  with the first trees keeps them.

Every flip-flop is then behind the same number of the same cells, and the
levels carry nearly equal loads, which is what keeps the edge's arrival
times close. Nothing is trimmed afterwards: the skew that remains is
measured and printed, not tuned away. A clock made by a divider register
is driven by that register: it gets buffers only when its pins load the
register beyond the limit.

```
🌳 Clock trees (transitions within 0.75 ns): 2 buffers added
   rd_clk: 37 pins behind 1 sky130_fd_sc_hd__clkbuf_1
   wr_clk: 148 pins behind 1 sky130_fd_sc_hd__clkbuf_16
⏱️  Timing after global routing (clocks through their trees):
   Clock wr_clk: reaches 148 flip-flops 0.365 to 0.454 ns after its source (skew 0.089 ns)
      its transition at the flip-flops: at most 0.539 ns
```

A tree mended on its routed wires is printed as it is then, with what
was done to it. A stronger buffer is a faster one: here the clock is at
the flip-flops 0.2 ns sooner than with the `clkbuf_2` the tree was built
with, which the paths from the input ports pay for and the hold checks
gain:

```
🌳 Clock trees (transitions within 0.75 ns): 1 buffers added
   clk: 34 pins behind 1 sky130_fd_sc_hd__clkbuf_4
   On their routed wires 1 nets of the trees were slower than 0.7425 ns: 1 buffers sized up, 0 copied, 0 added over copies, and the design routed again once
```

The timing analysis then follows each clock's edge from its source
through the wires and buffers of its tree to every clock pin, late and
early. Data leaves a flip-flop when its clock gets there, at the
transition the clock has there; a setup check reads with the earliest
arrival of the reading edge and a hold check with the latest. Ports stay
timed against the clock at its source, so an input gains the tree's delay
and an output loses it. The figures with ideal clocks from before the
trees are printed next to the new ones.

Where the library gives its pins a range of capacitance (IHP's does), a
clock's edge can be at a pin of its tree a little later with the most
than with the least. The edge that launches data and the edge that reads
it come the same way as far as the last buffer above both flip-flops, so
on that part they cannot differ: what the latest and the earliest are
apart at the last pin both pass is taken out of the check (what other
tools call clock reconvergence pessimism removal, done as OpenSTA does
it). The worst paths in `design_timing.rpt` say how much:

```
  arrival 0.522 ns, required 0.260 ns, slack 0.261 ns (0.014 ns of the clock's spread taken out: both edges come the same way that far)
```

A path from an input port or to an output port shares nothing with the
clock at its source, and with a library of one capacitance a pin
(sky130, gf180mcu) there is nothing to take out.

The buffers are in `design_gates.v` and `design_placed.def` (nets
`<clock>_tree<n>`), and `design.sdc` ends with
`set_propagated_clock [all_clocks]`, so that another timing tool follows
the clocks through the same trees. A flow that builds its own clock tree
should be given the output of `--no-clock-tree` instead. A library
without a transition limit gets no trees unless `--max-clock-slew` is
given.

**What drives the inputs.** Unless told otherwise, an input port is a
perfect source: its edge is a clean step at the port however long its
wire and however many pins read it. That flatters every path from a
port, and it hides overloaded input nets from the load repair. Two
things say otherwise:

- `input_transition: <time>` in the source, on a port or as the
  entity's default (language specification, section 17.2): the edge
  takes that long at the port, whatever the port drives;
- `--driving-cell <cell>`: every other input is the output of that
  library cell, placed outside the design and itself driven by a clean
  step. The port's edge is then what the cell's tables give with the
  port's net for its load, and it comes later than the port's input
  delay by what that load adds to the cell's delay (its delay with
  nothing to drive counts as part of the input delay). The load repair
  holds the port's net to what a cell of that kind may drive, and
  buffers it where it is more; without the option a port is taken to
  drive what the library's strongest buffer does.

Clock ports and `static` ports are not affected. The timing report
counts the inputs by what drives them, and `design.sdc` carries
`set_input_transition` and `set_driving_cell -lib_cell <cell> -pin
<output>` so that another timing tool takes the same view:

```
skalp build alu.sk -t gates --library sky130_fd_sc_hd__tt_025C_1v80.lib \
    --lef $PDK/libs.ref/sky130_fd_sc_hd/techlef/sky130_fd_sc_hd__nom.tlef \
    --lef $PDK/libs.ref/sky130_fd_sc_hd/lef/sky130_fd_sc_hd.lef \
    --driving-cell sky130_fd_sc_hd__buf_2
```

**Hold repair.** A flip-flop needs its input steady for a while after
the clock edge that reads it. Data the same edge launches at another
flip-flop must not be there sooner, and it is where the path between the
two is short and the clock reaches the reading flip-flop later than the
launching one: what the trees leave of skew, or a tree's whole delay on
the path from an input port. Such a path fails at any clock period, so
once the clocks are in their trees, delay is added to it:

- the timing analysis lists every end whose earliest data is short of
  its hold check (by `--hold-margin` more, if given), with the cell
  inputs that data passes on its way, what each has to spare against
  the setup checks beyond it, and how much delay there can gain before
  data through another input of a cell further on is the earliest;
- delay goes where it makes up all an end is short by. In front of a
  single input that is the one nearest the end with enough to spare:
  there it is in the way of every path into the end. Inputs of several
  short ends on one net (a register or a port that many of them read)
  can share one row of cells, put at their middle and driving them all.
  Of these places the one whose row costs the least area for each end
  it serves is taken, again and again, until every end is served. An
  end that no place can make up for gets what the input with the most
  to spare has, and no more;
- the delay is a row of one kind of cell: of the cells `--hold-buffer`
  names and the library's buffers, the kind whose row takes the least
  area for the delay wanted, each cell's delay read from its tables at
  the load it drives there. A row several inputs share ends in a cell
  chosen for the net it drives: one that hands those inputs an edge no
  slower than the one they had, so the delay comes from the row's cells
  and not from a small cell slowed by a long wire and many inputs;
- the new cells are legalized into the rows beside the cell they are in
  front of, and the design is timed again. What is still short gets
  more the same way, for up to twelve rounds.

A setup check is never failed to meet a hold check: a round after which
a setup check fails that did not before (the delays of a row are
estimates until its cells have places) is taken back and tried again
with half of what the inputs have to spare. Delay cells also take room:
a round adds no more than the rows have free, and one whose cells push
the others so far aside that the hold checks are no better for it is
taken back and tried with half the cells. With a margin, the checks
that fail outright are repaired first, and the rest to the margin only
once none fails. Ends that stay short are
counted and named, with how many of them have nothing on their path
that could wait; a lower `--utilization` is the remedy for want of room.

```
⏳ Hold repair (to a margin of 0.700 ns): 150 ends had their data too early (worst slack 0.466 ns), 171 delay cells added in 3 rounds: 83 sky130_fd_sc_hd__dlygate4sd2_1, 55 sky130_fd_sc_hd__dlygate4sd1_1, 29 sky130_fd_sc_hd__buf_1, 4 sky130_fd_sc_hd__dlygate4sd3_1
```

The cells are in `design_gates.v` and `design_placed.def` (nets
`<net>_hold<n>`). Like the steps before it, this repair is decided on the
wires as estimated before routing, and where the routed wires differ a
hold check can come out a few tens of picoseconds off. So the checks are
made again once the design is routed: an end whose data comes too early
on its wires (by `--hold-margin`, if given) gets delay the same way, the
design is routed again, and the round is kept when the checks are better
for it on the new wires, under the same rules as before routing. Only
the nets a round touched are routed anew; the others keep their routes
and their wires (see "Repairing the loads"). The cells stay too: once
a design has its wires, a repair moves no cell to make room, and a new
cell takes the nearest free sites to where it wants to be. A flip-flop
pushed one site aside would have its clock net routed again, and every
flip-flop on that net its clock a few picoseconds sooner or later, which
is as much as these rounds are about. Each round costs a routing
whether it is kept or not, so there are six at most:

```
   On their routed wires 2 ends had their data too early (worst slack 1.899 ns): 5 delay cells added (5 sky130_fd_sc_hd__buf_1), and the design routed again 4 times
```

The timing printed after routing is of the design as these rounds left
it. Clock nets get no delay cells, and a design that meets its hold
checks is not touched.

**The power grid.** A cell takes its supply from two rails it draws
along its top and bottom edge; in a row the cells' rails join, and
neighbouring rows share one. Rails alone are long and thin, so the
floorplan lays a grid over them:

- the rails are read from the cells in use: a power or ground pin that
  reaches from one side of its cell to the other. Its name is the net's
  (sky130: `VPWR`, `VGND`), and the cells' other power and ground pins
  (`VPB`, `VNB`) are put on the same nets;
- on the highest routing layer that crosses the rails, straps of each
  net evenly over the core, as many as keep those of a net within
  `--power-strap-pitch` of each other; on the layer
  above, if there is one, the same again along the rails, joining those
  straps (sky130: met4 and met5);
- where a strap crosses a rail or a strap of its own net, vias join them
  through every layer between: on each cut layer as many cuts as the
  crossing holds by the technology LEF's rules for that layer (`WIDTH`,
  `SPACING`, `ENCLOSURE`), with a pad on each layer between, grown to
  that layer's least area. A pad on a rail stays inside the rail;
- a strap is as wide as its layer's least width and as one cut of its
  vias needs with the metal around it (sky130: 1.18 um on met4 for the
  via up to met5, 1.6 um on met5), or `--power-strap-width` if that is
  more.

```
⚡ Power grid: VPWR, VGND
   met1: 49 rails 0.48 um wide, 6582 um in all
   met4: 10 straps 1.18 um wide, 1310 um in all
   met5: 10 straps 1.60 um wide, 1343 um in all
   785 vias, 2500 cuts
```

`design_placed.def` carries it: the vias (`VIAS`, each as its
rectangles), the two nets with the cells' pins on them and their wires
(`SPECIALNETS`, rails as `FOLLOWPIN`, straps as `STRIPE`), and a pin for
each net on its topmost strap. A DEF that has a power grid is read with
it (`place-def`, `check-placement`). The grid is metal that is there
before any net: global routing takes its straps and pads out of the
tracks, and wire estimates count it among a wire's neighbours.

A via at the end of a strap may reach beyond it with its pad. Where
that pad is narrower than the layer allows any metal to be (IHP's
TopMetal1: 1.26 um where 1.64 are wanted), the strap is drawn on to the
pad's end.

The straps are not sized by the current they carry: nothing estimates
the design's power yet, so the pitch and the width are yours to choose
where the defaults do not suit. There are no rings around the core, and
one supply only.

**Global routing.** Whether the placed nets can be wired is a question
of room: a layer has so many tracks, and where many nets cross the same
stretch there may be fewer tracks than wires. After the clock trees,
every net is given a way over a grid:

- the chip is divided into grid cells fifteen pitches of the lowest
  routing layer on a side. On a layer a net moves from one grid cell to
  the next along the layer's direction; between layers it moves through
  a via. The layers of the cells' own pins and below are not routed on;
- a crossing from one grid cell to the next holds as many nets as it has
  tracks free: those that the power rails, the power grid and the
  cells' own metal on that layer stay clear of by a wire's spacing;
- a net reaches a cell's pin by a via from the lowest routed layer, whose
  pad takes the track over the pin: that track is taken out of the
  crossing it lies on for all other nets, and the net itself runs on
  along it without being counted again, where the track is clear from
  the pad to the middle of the next grid cell. Where another net's pad
  or other metal is in its way there, it has to change tracks and takes
  one like any other net: so a crossing among many pins holds fewer
  wires on the lowest layer than it has tracks free, and the rest go
  over the layer above the next. A port's metal counts the same way. A
  via anywhere else leaves a pad somewhere in its grid cell on both its
  layers, and takes half a track of each crossing beside it that the
  net's own wire does not go over;
- pins of one net in the same grid cell are joined there, and what joins
  them is in the way of other nets: along the lowest routed layer a
  piece that runs on from one pin's pad, across its tracks a jog on that
  layer where the pins are at most two tracks apart and a piece on the
  layer above where they are farther. A wire over a crossing is taken to
  end anywhere before the middle of the next grid cell, and each such
  piece counts against the crossing with the chance that the wire comes
  as far as it lies;
- each net's pins are joined one after another by the cheapest way from
  what is joined already. A step costs its length and a via the wire its
  pads take up (a pitch of track on each of its two layers); a crossing that is full costs more, by how far over it would be
  and by how often it has been over. Nets through crossings that are
  over are taken up and routed again against those prices, for up to
  forty rounds, until nothing is over.

```
🛣️  Global routing (31 x 30 grid cells of 5.10 um):
   met1: 10940 um of wire, 22.2% of its tracks, fullest crossing 100%
   met2: 11725 um of wire, 40.1% of its tracks, fullest crossing 100%
   met3: 622 um of wire, 4.4% of its tracks, fullest crossing 100%
   met4: 627 um of wire, 4.2% of its tracks, fullest crossing 100%
   23914 um of wire and 5687 vias in all, after 3 rounds of routing again
   Every crossing has room for its nets
```

`design_route.rpt` holds the same per layer. `design.guide` holds every
net's way as the boxes its wire is to stay in, layer by layer, in the
format OpenROAD's detailed router reads:

```tcl
read_def build/gates/design_placed.def
read_guides build/gates/design.guide
detailed_route
```

**Timing from the routes.** A route says more of a wire than the
placement did: which layers it is on, which way it goes from its driver
to each pin, how many vias it passes, and which other wires run beside
it. So once the nets are routed the design is timed again with every
net's wire as its route lays it:

- a route gives the grid cells a wire passes, not where in them. The
  pins say where: a stretch along a row of grid cells runs at the height
  of the net's pins in those cells (the middle one), a stretch up a
  column at their x, and the wire turns or changes layer where stretches
  meet. A stretch that passes no pin lies as near as its grid cells let
  it to the stretches it joins. In its grid cell a pin joins the wire
  where it is nearest: on a stretch passing through, where stretches
  meet, or at a nearer pin of its net, on the lowest routed layers;
- each stretch has the resistance of its layer (sheet resistance over
  the wire's width) and each via that of its cut layer in the technology
  LEF (`RESISTANCE`, one cut), also the vias from a cell's pin up to the
  layer its route starts on;
- each stretch has the capacitance the extraction rules give a wire of
  its layer with what lies beside it, track by track. A piece that ends
  on pins lies on the track over them. A stretch from one grid cell to
  the next is free to lie on any track of its grid cells, and they are
  given their tracks as a router assigns them: the longest first, each
  on the track with the least metal in its way, the nearest to its pins
  among equals. What wire is then on the tracks next to a wire, a few
  tracks' width at a time along it, is its neighbours: the nets' wires
  and the power grid, not the cells' own metal, which the extractor the
  rules are written for never sees. Wires still left on one
  track are taken to lie side by side. A piece of the wire's own net
  beside it is no neighbour to charge, the two being at one voltage, but
  it is metal: that side weighs what the rules give a wire to everything
  but a neighbour that near, and the two pieces that face each other
  share that figure, half each. (Before routing a wire is weighed
  by how full its part of the chip is on average. A clock's trunk
  between flip-flops and a stub among a gate's pins are in the same part
  of the chip with quite different company, which only the tracks tell.)
  What covers it from the layers under and over it is taken as before:
  the wires that cross it there, a whole track each, and the power
  grid;
- once the wires are drawn, nothing of that is a chance any more.
  Every piece is weighed with the pieces of its layer that run its way
  where they are drawn: on each side the nearest one within ten
  pitches, for as long as it runs beside, at the distance between the
  two edges (a rail or strap at its own width and place). What is under
  and over a piece is taken stretch by stretch along it: the first
  layer down, and the first up, on which a rail or strap of the power
  grid or a piece crossing it holds the track there (the pads of the
  grid's vias hold none: the extractor does not see them). So a short
  piece between a gate's pins has no rail under it, and one that
  crosses a rail has it for the rail's width; on average both had a
  quarter of one. Two pieces that face each other weigh the same from
  each other, as the extractor has it, which goes through a layer
  pairing each piece with what is nearest on its upper side: what the
  rules give with what is under and over the lower of the two. Two
  pieces of one net share what one gap gives to everything else half
  each under or over other metal, and the lower one has it all where
  there is none. And where two pieces of a net meet, each drawn half a
  width beyond its end, a wire beside them is paired with one of them
  there (the one that begins first), and the other has nothing from
  that side for the overlap;
- a wire also has capacitance to the wires that run the same way on
  the layers under it, as a met4 wire has to the met2 wires below: the
  rules' tables of diagonal coupling (`DIAGUNDER`), read at the sideways
  distance between the two wires. As the extractor the rules are written
  for applies them, a lower wire is paired with one wire on each layer
  up to three above it, the first met going outward track by track up to
  three tracks to either side, where no metal crosses between the two.
  The upper wire weighs more for it; the lower one does not, since its
  own tables already count that field. A lower wire with nothing on its
  own layer within ten tracks of its lower side counts twice, which is
  the extractor's way of measuring it. A rail or strap of the power grid
  counts as a lower wire only where the next thing on its upper side,
  within the same ten tracks, is a net's wire, and for as long as that
  runs beside it; a cell's own metal never does. On the upper layers, where a
  wire has few neighbours beside it, this can be a third of what it
  weighs;
- the same holds for the steps a detailed router draws where a wire
  changes track. Such a piece runs across its own layer's tracks, and so
  the same way as the wires of the layer over it: a Metal2 step under a
  Metal3 wire on gf180mcu. It counts over its drawn length (half a width
  past each end), for the wire nearest over it, and twice where no other
  step of its layer is within ten pitches on its lower side. On
  gf180mcu's ALU that is about 100 fF of 7,900. Once the wires are
  drawn, this too goes piece by piece and not by how full the tracks
  are: every stretch of a piece (with a piece beside it on its upper
  side, with none there, and again with none on its lower side) is
  paired on each of the three layers above with the pieces that run
  its way there, first those on the track over its lower edge, then
  for what they leave those one track up, one down, and so on to three
  tracks either side, wherever no layer from the one above it up to
  that one has a wire crossing or the power grid over it. A pair has
  the table's figure at the sideways gap between the two, for the
  length they share. It weighs on the upper piece; from 0.1 fF on,
  between two nets, it is a capacitance between them and weighs on
  both. Every wire that is there counts. (OpenRCX itself walks each
  upper track with an index that only moves forward along a line of the
  lower layer, and misses wires behind where an earlier stretch ended;
  its figure for this term is 5 to 12% less than Skalp's on the
  designs compared, and which wires it misses depends on what else
  lies along the line. Skalp does not copy that.) What a step weighs
  itself goes by the pieces beside it that run its way, which are the
  steps of other wires: the wires along the tracks meet it end on and
  are no neighbours of it. Most steps have none and weigh as a wire
  alone;
- the delay to each pin is then worked out over that tree as before, the
  clocks through their trees included.

```
⏱️  Timing after global routing (clocks through their trees):
   Setup: worst slack 0.864 ns, 0 of 68 ends fail
   Hold: worst slack 1.615 ns, 0 of 68 ends fail
   With wires as estimated before routing: setup 0.836 ns, hold 1.620 ns
   With ideal clocks, before the trees: setup 0.327 ns, hold 2.143 ns
```

`design_timing.rpt` and `design_timing.csv` are then of the routed
wires, and `design_routed.spef` holds them (the points where a wire
turns, branches or changes layer are nodes named `net:1`, `net:2`, ...),
beside `design_placed.spef` with the estimate from before routing.
`design_routed_wires.csv` gives what each wire comes to, net by net
(pins, microns on each layer, vias and their resistance, the wire's
resistance and capacitance), to compare with a detailed route and its
extraction.
Placement, load repair, the clock trees and hold repair are still
decided on the estimate: a clock may come out slower at its flip-flops on the routed
wires than the limit its tree was built to, which the build warns of.
With `--no-global-route` the timing stays that of the placement.

Nets that are still over after the last round are counted and warned of:
the placement does not fit its wires there, and a lower `--utilization`
is the remedy today (placement does not yet move cells for room). The
timing from the routes alone (with `--no-detailed-route`) is of the ways
the nets were given, not of wires as drawn. The clock trees are not
balanced by wire length or by added delay.

**Timing at other corners.** A PDK gives its cells' timing for several
corners of process, voltage and temperature, one Liberty file each.
`--library` is the corner the design is built at (mapped, sized,
repaired, its clock trees built); `--corner <name>=<file.lib>` names
another, and may be given more than once:

```bash
skalp build design.sk -t gates -o build \
    --library $LIB/sky130_fd_sc_hd__tt_025C_1v80.lib \
    --corner slow=$LIB/sky130_fd_sc_hd__ss_100C_1v60.lib \
    --corner fast=$LIB/sky130_fd_sc_hd__ff_n40C_1v95.lib \
    --lef ... --library-frequency 100
```

```
⏱️  Timing after detailed routing (clocks through their trees):
   Setup: worst slack 1.098 ns, 0 of 68 ends fail
   Hold: worst slack 1.896 ns, 0 of 68 ends fail
⏱️  At corner slow (library sky130_fd_sc_hd__ss_100C_1v60), same cells and wires: setup -5.214 ns, 18 of 68 ends fail; hold 1.953 ns, 0 of 68 ends fail
⏱️  At corner fast (library sky130_fd_sc_hd__ff_n40C_1v95), same cells and wires: setup 3.566 ns, 0 of 68 ends fail; hold 1.932 ns, 0 of 68 ends fail
```

When the build is done, the finished design is timed once more with
each corner's library: the same cells, in the same places, on the same
wires, against the same constraints, with the clocks through their
trees as that corner's cells make them. Each corner gets a report of
its own, `design_timing_<name>.rpt` and `.csv`, in the form of
`design_timing.rpt` under a line that names its library. A slow corner
is where setup checks are hardest to meet, a fast one where hold
checks are.

A corner named only with `--corner` is measured: nothing is sized,
buffered or delayed for it.

**Building for corners.** `--setup-corner <name>` and `--hold-corner
<name>` each name one of the corners given; `--hold-corner` may be
given more than once. While the design is built,
every step that times it then takes its setup checks (and each net's
slack and transition times) from the setup corner's library and its
hold checks from the hold corner's: cells are sized, readers buffered
and the design placed again for the paths that are slow at the slow
corner, and hold repair adds delay where data is too early at the fast
one, as far as the slow corner's setup checks leave room. Each corner
is timed as a whole of its own, its data against its own clocks; the
two are never mixed in one check.

Hold is not always hardest at the fast corner. A slow corner makes a
clock tree slower too, and an input that arrives at its stated time
is then early against the clock that reads it (a gf180mcu FIFO built
for hold at the fast corner alone failed one such check at the slow
one by 0.08 ns). With `--hold-corner fast --hold-corner slow` every
hold check is taken where it has the least to spare, and the ends
short of it are repaired for the corner they are shortest at.

```bash
skalp build design.sk -t gates -o build \
    --library $LIB/sky130_fd_sc_hd__tt_025C_1v80.lib \
    --corner slow=$LIB/sky130_fd_sc_hd__ss_100C_1v60.lib \
    --corner fast=$LIB/sky130_fd_sc_hd__ff_n40C_1v95.lib \
    --setup-corner slow --hold-corner fast \
    --lef ... --library-frequency 150
```

```
⏱️  Timing after detailed routing (clocks through their trees):
   The design was built for setup checks at corner slow and hold checks at corner fast; the figures below are of those
   Setup: worst slack 0.383 ns, 0 of 178 ends fail
   Hold: worst slack 0.310 ns, 0 of 178 ends fail
⏱️  At corner slow (library sky130_fd_sc_hd__ss_100C_1v60), same cells and wires: setup 0.383 ns, 0 of 178 ends fail; hold 0.960 ns, 0 of 178 ends fail
⏱️  At corner fast (library sky130_fd_sc_hd__ff_n40C_1v95), same cells and wires: setup 3.695 ns, 0 of 178 ends fail; hold 0.310 ns, 0 of 178 ends fail
```

(Built without the two options, this FIFO at 150 MHz meets the typical
corner by 2.4 ns and fails the slow one by 0.94 ns at 138 of its 178
ends.) `design_timing.rpt` is then of the two corners the design was
built for and says so in its heading; every corner still has its own
whole report.

The logic is mapped onto cells, and their first sizes chosen, with the
library of `--library` for the frequency given, whatever corners are
named. A design with long paths is best built at the slow corner
itself, with the others as corners:

```bash
    --library $LIB/sky130_fd_sc_hd__ss_100C_1v60.lib \
    --corner typ=$LIB/sky130_fd_sc_hd__tt_025C_1v80.lib \
    --corner fast=$LIB/sky130_fd_sc_hd__ff_n40C_1v95.lib \
    --hold-corner fast
```

(the example ALU at 70 MHz fails the slow corner by 8.5 ns mapped at the
typical one, by 2.6 ns with `--setup-corner slow`, and meets all three
built this way).

Limits:

- A corner's library must hold the cells the design is built of, with
  the same pins; the same `--library-exclude` lists apply to it. A
  library of other cells is refused, before anything is placed.
- The wires are weighed as for the build itself (`--extraction-rules`):
  one set of rules, so no corner of the metal. A PDK's minimum and
  maximum wire corners are not read.
- The transition limit that loads are repaired to is that of
  `--library` (or `--max-slew`), measured on the setup corner's edges.
  A corner's own transition and capacitance limits are not checked.
- The estimates that choose a faster cell or a buffer before it is
  timed are of `--library`; what is kept is decided by the timing at
  the corners.
- Each step is timed once per library in use, and a design that is
  far from its slow corner goes through many more rounds of sizing:
  over 39 builds on the three PDKs, building for a slow and a fast
  corner took 2.5 to 3.5 times as long as building for one.
- A slow corner far out of reach is not brought nearer by naming it.
  Of 28 such builds that failed their slow corner built for the
  typical one, 21 came out better at it built for it, and 7 worse (by
  up to 1.7 ns, where sizing filled the rows): a design is first
  mapped for a frequency its cells can reach at that corner.

**The layout as GDS.** With `--cell-gds` and `--gds-layer-map` the
routed design is also written as `design_routed.gds`, the format a
layout is checked and manufactured from:

```bash
# sky130
    --cell-gds $PDK/libs.ref/sky130_fd_sc_hd/gds/sky130_fd_sc_hd.gds \
    --gds-layer-map $PDK/libs.tech/klayout/tech/sky130A.map
# gf180mcu
    --cell-gds $PDK/libs.ref/$LIB/gds/$LIB.gds \
    --gds-layer-map $PDK/libs.tech/klayout/tech/gf180mcu.map
# IHP SG13G2
    --cell-gds $PDK/libs.ref/sg13g2_stdcell/gds/sg13g2_stdcell.gds \
    --gds-layer-map $PDK/libs.tech/klayout/tech/sg13g2.map
```

- the cells are the PDK's own: the structure of every cell in use (fill
  cells and well taps too), and whatever it refers to, is copied out
  of the cell files as it stands there, and no other. A cell the files
  lack stops the build with its name;
- the top structure has the design's name: a reference for every
  component, turned as it is placed; every piece of wire, patch and via
  of the nets and of the power grid as a rectangle; the die's outline;
  and each pin of the design (the power grid's too) as its metal and
  its name as text at the metal's middle;
- which GDS layer each of those goes on is the layer map's to say, a
  line for each LEF layer and kind of shape
  (`met1 NET,SPNET,PIN,VIA 68 20`, `NAME met1/LABEL 68 5`,
  `DIEAREA ALL 235 4`). A layer that carries wires or vias and has no
  line stops the build: a layout with metal missing would not be the
  design's. Pins on a layer with no line for them or their names are
  left out, and the build says so;
- the file is in the cell files' unit (a nanometre in the three PDKs).
  That need not be the design's: gf180mcu's is half a nanometre, and
  the design is written when each of its points lies on a whole one
  (a point that does not stops the build). It carries no time of
  writing, so the same design gives the same file.

Laid flat, layer over layer, it is what KLayout's stream-out of
`design_routed.def` gives with the same map (the form differs: KLayout
keeps a structure for each kind of via and paths for the wires). Magic
adds slivers of implant between abutting cells on sky130, which
neither has.

**The netlist a layout is compared with.** Beside the routed DEF the
build writes `design_routed_powered.v`: the design as laid out, for a
layout-versus-schematic check (netgen, or a PDK's KLayout LVS deck).
`design_gates.v` has the cells that compute and the nets between them;
this file also has what only the layout has:

- an instance for every component of the layout: the well taps and
  the fill cells too, under the names the DEF gives them;
- on every instance the power, ground and well pins of its cell
  (`VPWR`, `VGND`, `VPB`, `VNB` on sky130), each on the net of the power
  grid it is on;
- the power grid's nets as ports of the module, before the design's
  own, so the layout's power pins find their names.

It is written whenever the design has a power grid (not with
`--no-power-grid`).

**A pad ring.** A design built as above is a block: its ports are pins
on the edge of the core, for a larger layout to join. A chip of its own
has a ring of pad cells round the core instead, each port on a pad, and
the chip's edge is the ring's. `--pad-ring <file>` builds the design
so. The file says what the ring is made of and which pad stands where:

```
# IHP SG13G2: the counter of examples/counter.sk
site          sg13g2_ioSite        # the pads' site in the LEF
corner_site   sg13g2_cornerSite
corner        sg13g2_Corner
fillers       sg13g2_Filler10000 sg13g2_Filler4000 sg13g2_Filler2000 sg13g2_Filler1000 sg13g2_Filler400 sg13g2_Filler200
edge_spacing  140                  # microns from the ring to the chip's edge
core_supply   vdd vss              # the pads' pins that carry the core's supply

south                              # from the left
  u_clk    sg13g2_IOPadIn      clk
  u_rst    sg13g2_IOPadIn      rst
  u_vdd    sg13g2_IOPadVdd
east                               # from the bottom
  u_c0     sg13g2_IOPadOut4mA  count[0]
  u_iovdd  sg13g2_IOPadIOVdd
north                              # from the left
  u_c1     sg13g2_IOPadOut4mA  count[1]
  u_vss    sg13g2_IOPadVss
west                               # from the bottom
  u_c2     sg13g2_IOPadOut4mA  count[2]
  u_iovss  sg13g2_IOPadIOVss
```

A line that starts at the margin is a setting or opens a side; an
indented line is a pad of the side last opened: its instance's name,
its cell, and the port of the design it carries (a bit of a bus by its
index). A pad with no port is a supply pad. `#` starts a comment. The
pad cells' LEF is given with `--lef` like the standard cells', and
their layouts with `--cell-gds`:

```bash
skalp build counter.sk -t gates ... \
    --lef $PDK/libs.ref/sg13g2_io/lef/sg13g2_io.lef \
    --cell-gds $PDK/libs.ref/sg13g2_io/gds/sg13g2_io.gds \
    --pad-ring counter.pads
```

- the ring: a row of pad sites on each side, `edge_spacing` from the
  chip's edge (IHP asks 140 um there for the seal ring), a corner cell
  where two rows meet, the pads of a side spread evenly over it (the
  free length cut into equal gaps of whole sites, what is over shared
  between the two ends), and every gap filled with the filler cells,
  the widest that fits first. The rows, the corners and the cells'
  orientations are OpenROAD's (`place_pad`, `place_corners`,
  `place_io_fill`), the spread is LibreLane's: pads face the core,
  south `N`, north `FS`, east `W`, west `FW`. The supply rails that
  run through the pads join by abutment, as the pad library means
  them to;
- the chip's size follows: each side is as long as the core with its
  margin or as that side's pads need, whichever is more, and the core
  stands in the middle, its rows on the same grid of sites and tracks
  as without a ring;
- which pin of a pad a port takes is read from the pad's LEF: an input
  port takes the pad's one signal output (`p2c` on IHP), an output
  port its one signal input (`c2p`), and the pad's pin of the other
  kind is the one that leaves the chip (`pad`). A pad with more pins
  that could be it (an in-out pad) needs the pin named as a fourth
  word: `u_d sg13g2_IOPadInOut4mA d p2c`. Every port needs a pad, and
  no port two;
- placement, timing and routing then run as for a block, with each
  port where its pad's pin is. A pad's LEF blocks whole layers, and
  the vias between them, over its own pins up to the pad's edge: the
  router lays a net's metal in the ring's cells nowhere but inside
  the pin its port sits on, sets no via there, and keeps vias the
  most the cut layer's rules ask from a pad's edge. A pin too thin
  for a track is drawn on along its own line past the pad's edge to a
  via there, and a pin that lies across its layer's tracks (on the
  left and right sides) is drawn on to the next track outside;
- the wires of two pads keep apart. The wires between ring and core
  are the longest of a chip, and they leave the ring side by side: on
  tracks next to each other for a millimetre or two, each bears more
  than twice what it would alone (on IHP's Metal2 and Metal3 0.08 fF
  a micron alone, up to 0.22 between two neighbours). To the router a
  piece of a pad's wire within two tracks of another pad's wire on
  the same layer therefore costs its length again, so the later of
  two wires steps aside where there is room, which the space between
  ring and core has, and runs beside the other only where it has no
  other way;
- the core's power grid takes its supply from the ring. The pads,
  fillers and corners carry the core's supply round the chip on rails
  of their own, the pins `core_supply` names (on IHP `vdd` and `vss`,
  on Metal3 to TopMetal1 along the pads' inner edge). From the grid's
  top layer a wire goes out to them wherever a strap points at the
  ring: the top layer's straps are drawn on at both ends, and over
  each end of the straps below a piece of the top layer is laid and
  joined to it (beyond the strap's end, the strap drawn on under
  it, where the ring leaves that room). A wire is wider than the
  straps where it can be, since its way to the pads is long and the
  straps over the core are short: up to half the distance to the next
  strap's line, less where the layer's spacing for wide metal asks
  it, and the strap's own width where that gets to no rail. A wire
  runs as far as the ring's cells leave the top
  layer free, to the highest rail of its net it gets over, and is
  joined to it there with as many cuts as fit (on IHP a TopMetal2
  wire over the pads' TopMetal1 rails; on a supply pad that has the
  net on the top layer itself the wire runs into that). The pads'
  blocked metal and their other pins are kept off by each layer's
  spacing; a wire that finds no rail it can be joined to is left out,
  and a build in which a net gets none stops and says so. Such a ring
  can still be built without `core_supply`, its grid not joined to
  the pads. The wires are in the DEF as `IOWIRE` shapes of the grid's
  nets, and the build's summary of the grid counts them;
- the outputs carry the ring. `design_routed.def` has the pads,
  corners and fillers as fixed components, each port's net on its
  pad's core pin, and for each port a chip pin `<port>_PAD`
  (`count_PAD[3]` for a bit of a bus) on the pad's bond side with a
  net of that name to the pad. The design's own port names stay the
  nets between pads and core, so the timing reports, the SPEF and the
  gate netlist read as for the block. `design_routed_powered.v` has
  the pad instances between the `_PAD` ports and the core, and the
  ring's supplies as ports; `design_routed.gds` has the ring's cells
  and the chip's pins on the pads' bond metal.

**Bond pads.** A pad cell ends in a strip of metal at the chip's edge;
the wire of the package is bonded to a pad of metal with an opening in
the passivation, a cell of its own that stands on that strip. One more
line in the pad ring's file sets one on every pad:

```
bond_pad      bondpad_70x70 5 -70  # the cell, and where it stands on a pad
```

The two numbers are the bond pad's lower left corner in microns from
the pad cell's own, in the pad as the LEF draws it (its bond side
down); the bond pad is turned with its pad, so `5 -70` puts a pad of
70 um below the middle of an 80 um pad on the south side and to the
left of one on the west side. Its LEF goes with `--lef`, its layout
with `--cell-gds`. The cell must have one pin, and that pin's metal
must lie on (or meet) one pin of the pad on a layer they share: the
bond pad is on that pin's net, a port's or, on a supply pad, the
supply's. A bond pad that would reach past the chip's edge stops the
build (`edge_spacing` must leave it room). Then:

- `design_routed.def` has a component `IO_BOND_<pad>` for every pad,
  fixed, in its pad's orientation, on the `_PAD` net or the supply's
  net, and the chip's pin `<port>_PAD` is the bond pad's metal, not
  the pad's strip;
- `design_routed_powered.v` has the bond pads as instances, and
  `design_routed.gds` their cell, placed once for each.

IHP ships no bond pad cell but a script that draws one, and no LEF for
it. Both are made once for a pad size:

```bash
klayout -n sg13g2 -zz -r $PDK/libs.tech/klayout/tech/scripts/bondpad.py \
    -rd diameter=70.0 -rd shape=square -rd output=bondpad_70x70.gds
```

with a LEF beside it of one `MACRO bondpad_70x70`, `CLASS COVER`,
70 x 70, and one pin `pad` on `TopMetal2` over the whole cell (the
layout the script draws has its origin at its centre: the LEF's
`ORIGIN` says so, or the layout is moved).

**Finishing the chip.** Two things a foundry asks of every chip are
not wires: a seal ring round it, and fill in the free area of every
layer (diffusion and poly as well as metal) until each is as dense as
its rules ask. Their shapes are the process's own, and an open PDK
ships the scripts that draw them. The build does not draw them a
second way. It runs the PDK's scripts on the layout it wrote, as
`--finish-step` gives them:

```bash
export PDK_ROOT=... PDK=ihp-sg13g2 KLAYOUT_PATH=$PDK_ROOT/$PDK/libs.tech/klayout
S=$PDK_ROOT/$PDK/libs.tech/klayout/tech/scripts
skalp build counter.sk -t gates ... --pad-ring counter.pads \
    --finish-step "klayout -zz -nc -n sg13g2 -r $S/sealring.py -rd width={height} -rd height={width} -rd input={in} -rd output={out}" \
    --finish-step "klayout -zz -n sg13g2 -r $S/filler.py -rd output_file={out} {in}"
```

- a step is a command line. Its words are split at spaces, and then
  `{in}` becomes the layout the step is to read, `{out}` the one it is
  to write, `{width}` and `{height}` the chip's size in microns (IHP's
  seal ring script calls the chip's height `width`, as above). No
  shell reads the line: quotes, `$VARIABLES` and `>` mean nothing in
  it, and what the script needs in its environment is set where the
  build is started;
- the steps run in the order given, last of all: after the timing
  reports, the SPEF and the netlists are written. The first reads
  `design_routed.gds`; each next one reads what the one
  before wrote (`design_chip_step1.gds`, ...); the last writes
  `design_chip.gds`, the layout to check and to send;
- a step must name both `{in}` and `{out}`. One that cannot be
  started, ends with an error, or ends well without writing its
  layout stops the build, with the command as it was run and the last
  lines it printed. Every other output of the build is written by
  then, as it would be without the steps;
- IHP's fill script is the slow and large part of such a build: on a
  2800 um chip it ran 220 s and took 12.6 GB of memory, where the
  build before it took 65 s and 2.2 GB;
- **the program must be there.** Skalp reads and writes its layouts
  itself and needs no other tool for them; these steps are the one
  place where the build starts a program it does not bring. For the
  PDKs' scripts that is KLayout, installed where the build runs, with
  the PDK's own technology files (and on IHP the PCell library the
  scripts load);
- what the steps add is in the layout only. The DEF, the netlist and
  the timing know nothing of the seal ring or the fill: fill is metal
  that hangs on no net, a little more capacitance on the wires beside
  it that no report of the build counts. Run the PDK's rule deck on
  `design_chip.gds`; the densities are its to judge.

Any program that reads a layout and writes one can be a step. Fill
only goes where the foundry lets it: IHP's script fills inside a seal
ring, so the seal ring is the step before.

**Timing through the pads.** A pad is a slow gate: IHP's input pad
takes a quarter of a nanosecond, its 4 mA output pad a nanosecond and a
half into one picofarad and six into twelve. Without more, timing
starts and ends at the pads' pins on the core's side. `--pad-library`
gives the pad cells' own Liberty library, and the paths then run from
bond pad to bond pad:

```bash
skalp build counter.sk -t gates ... --pad-ring counter.pads \
    --pad-library $PDK/libs.ref/sg13g2_io/lib/sg13g2_io_typ_1p2V_3p3V_25C.lib \
    --pad-load 5
```

- what a port declares (its delay against a clock, its edge) is then
  said of its bond pad, as a board's designer would say it;
- an input's pad comes before the port's net. The edge at the bond pad
  is the one the port declares (a clean step where it declares none),
  the pad drives the port's net as a gate does, and its delay into
  that net is the first of the path. A clock that comes in through a
  pad starts at its bond pad likewise: its tree's delay begins with
  the pad's;
- an output's pad comes after the port's net. Its pin is a load on
  that net like any gate's, and its delay from the port's edge into
  what the bond pad drives is the last of the path. `--pad-load` says
  what that is, in picofarads, the same for every output; the default
  is 0, and a pad library's tables begin well above that (IHP's at
  1 pF), so give the load the chip will see;
- `design_timing.rpt` says so at its head, and its paths begin with
  `<port>_PAD` on an input's pad and end with it on an output's, the
  pad's delay a step of its own. A pad with more to drive than its
  library allows (an input pad's net inside, an output's load outside)
  is named in the report and by the build, and so is a pad's pin
  whose edge is slower than the pads' library allows: the edge that
  reaches an output's pad from the core, and the edge at its bond pad
  (IHP's 4 mA pad drives 5 pF with an edge of 4.7 ns, where its
  library allows 3.5 ns);
- a pad library may measure an edge between other points of the swing
  than the cells' library does (IHP's pads from 10% to 90%, its cells
  from 20% to 80%). Each library's tables are read with edges in its
  own measure: an edge that passes from a cell to a pad or from a pad
  to a cell is restated, as OpenSTA does it. The limits above are in
  the pads' measure;
- the pads are timed at every corner the cells are: with
  `--pad-library`, each `--corner NAME=...` needs its
  `--pad-corner NAME=<file>`, the pads' library at that corner, and the
  build stops without it;
- a pad library marks its cells `dont_use`, since no logic is mapped
  onto a pad; that is why it is given apart from `--library`. Of its
  cells the pads with one way through them are timed: a pad pin and
  one pin on the core's side. A port on a pad the library does not
  time so (a two-way or tristate pad, an analog one) stops the build
  with the pad's name;
- what is built for timing works from the analysis, and so with the
  pads: a path that fails because of a pad's delay is among the
  failing paths the cells are sized for. With `--pad-library` the
  layout can therefore differ from the one without;
- load repair takes an input's pad as what drives the port's net: the
  pad's own transition tables and its `max_capacitance` say how much
  that net may weigh (IHP's input pad: 0.24 pF). The wire from the
  pad to the core is on the pad whatever is done among the net's
  readers, so a net that is too heavy gets one buffer where that wire
  enters the core, and everything else goes behind it: the buffer
  that reaches the readers soonest of those whose pin leaves the pad
  within its limit, or of them all where the wire leaves room for
  none. The buffer's own net is then repaired like
  any other. Where the wire to the core
  alone is more than the pad may drive, no buffer in the core's rows
  helps and none is set: the pad is named as above;
- a pad's wire is weighed again once it is routed, and a long way
  across the ring can then weigh other than the wire as placed was
  taken to. The repairs on the placed design and on the routed
  wires therefore take a pad's net by what the timing analysis
  measured: a pad over its limit there gets its buffer then, and
  where a buffer stands at the core's edge already and its pin is
  what puts the pad over, a buffer of the same kind with a lighter
  pin takes its place. The build says how many pads were found so
  ("... and 3 input pads drove more than their library allows");
- the clock tree's builder does not know the pads yet: it takes a
  clock's port as the source the design declares, not as its pad. The
  finished tree is measured with the pad all the same.

What a pad ring does not do yet, each a step of its own on the way to
a chip that can be made:

- the wires that take the supply to the core are as many as the
  straps that point at the ring, and as wide as the room between
  them gives. Nothing sizes them, the straps over the core or the
  number of supply pads by the current the core draws;
- without `--pad-library` the pads are not timed: timing starts and
  ends at the pads' core pins. With it, see "Timing through the pads"
  above. Either way `design.sdc`, the SPEF files and the gate netlist
  describe the core as the block it is inside the ring: they name the
  design's ports, not the pads' pins or the `_PAD` pins, and no set of
  files for another timing tool describes the chip with its pads;
- the wires from the pads to the core are long. An output's last
  gate may be too weak for its wire (the build says which nets are
  slower than the transition limit), and gates on long input wires
  may break the antenna rules: `--diode-cell` mends those;
- **no pad that both drives and reads** is wired as such: a port takes
  one pin of its pad, and an enable pin is left open;
- only IHP's pad library has the sites a ring is built on. sky130's
  and gf180mcu's pad LEFs name sites no LEF of theirs defines;
- a chip DEF is written, not read back: `--floorplan` takes no DEF
  with a ring.

**Detailed routing.** After global routing the wires themselves are
drawn, and `design_routed.def` holds the placed design with them
(`+ ROUTED` on every net: pieces of wire on the layers' tracks, the
LEF's vias between them):

- a layer's wires run along its tracks, and end or change layers where
  a track of the layer above or below crosses. A net goes from pin to
  pin over those crossings, by the cheapest way (length, and a fixed
  length for each via) inside the grid cells its global route passes
  and those beside them, and in each grid cell no higher than its
  global route is there (the second routing layer at least). A net
  that finds no way there is routed where there is room, and so is
  one that other nets have taken up eight times: where more nets need
  a way than fit inside their plans, each would go on finding one by
  taking up another. A net taken up by one it took up itself is
  routed where there is room at once: the two do not both fit where
  they meet (two pins whose pads lie on neighbouring tracks), and
  would take turns there. `design_wiring.rpt` lists the nets whose wires
  left their plan under `Outside their global route`;
- a net's wire is the tree its global route is, from the pin that
  drives it: the pins are joined going outward from the driver, each
  through the grid cells its global route leads through from the
  driver to it, to what is drawn of the net there. Joined to whatever
  of the net lies nearest, a pin could hang at the far end of a branch
  that only passes close to it, behind all of that branch's wire.
  The way begins on that branch and meets no other: it may not run
  through a place where another branch of the net is drawn, nor under
  two vias on each other that the net has, it began on or it ends
  through (see below), or the net's wire would close a ring there. No rule forbids a ring, but a net with one is no
  tree to time or to extract (OpenRCX left the pins behind one without
  wire resistance);
- a pin below the routing layers is reached through a via whose lower
  metal lies inside the pin: on a track of the lowest routing layer
  that passes over it, or, where none does, through a second via
  stacked on it up to a track of the next layer. Where the LEF has
  several vias between the two layers (gf180mcu: `Via1_HV`, `Via1_VV`
  and two more, their pads long one way or the other), a rectangle of
  the pin takes the first whose pad can stand in it on a track, or
  else the first that fits in it at all. A pin drawn as a polygon
  comes as strips, none of which may take a pad: the pad may then
  stand in the largest rectangles that lie inside the strips together;
- a pin too small for the pad of any via (IHP's sg13g2 draws pins
  0.16 um wide, narrower than a cut of 0.19 um, and others of 0.275 by
  0.26 um under a pad of 0.29 by 0.21) is met by a via whose cut
  stands inside the pin and whose pad reaches beyond it. What reaches
  beyond is metal of the net on the cells' layer: it keeps the
  layer's spacing from the cells' other pins and metal and from other
  such pads, and a way for which it has no room is not taken. A net
  that finds no way onto a pin where a pad does fit somewhere is tried
  once more with such pads on all its pins;
- two vias on each other leave nothing on the layer between them but
  their two pads. Where those are less than the layer's least area
  (gf180mcu's Metal2: 0.106 um2 of the 0.1444 wanted), the way carries
  the metal that makes them enough, along the layer's direction to
  either side, to both, or shared between the two sides in any way
  the manufacturing grid allows, and is priced with it: a way with no
  room for that metal is not taken;
- a way that ends through two vias on each other cannot follow one
  that came through a via whose cut lies beside theirs. The search
  keeps the cheapest way to each place; where that left a pin with no
  way at all, it is made again with no via beside the cuts of the ways
  onto that pin. Nor can it follow a way that came up from right under
  it, through the spot on the layer between where its two pads lie: it
  would be joined to the net there a second time and close a ring.
  Where that is the cheapest way to the place of every way onto a pin
  (a pin that only two vias on each other reach, with free track
  under them), the search is made again with no wire through those
  spots, and comes to the pin from the side or from above;
- every piece of wire and every via pad is measured, before it is
  laid, against the metal already on its layer (other nets, the cells'
  own metal, the power grid) with the technology LEF's spacing rule
  for the layer (`SPACING`, `SPACINGTABLE PARALLELRUNLENGTH`), and
  cuts against cuts. Metal that never moves blocks a wire. Another
  net's wire costs a price instead, and the net that comes too near
  takes the other up to be routed again; the price rises each time,
  and in the end other nets block too. A net left with no way is
  reported as not routed. A net's pins are joined one after the other,
  each to what is drawn of the net already, so a net is a tree of
  parts, one for each pin. Of a net taken up, the part in the way goes
  with the parts that hang on it; the others stay, and only the pins
  of the parts that went are joined again. That holds for wires kept
  from before a repair as well;
- a net's own metal is one shape where its pieces touch. Where two of
  its pieces would lie nearer than the spacing rule without touching
  (two via pads on neighbouring tracks, a pad beside a pad), the gap
  between them is closed with metal, written as a `RECT` on the net.
  Two pieces that touch over less than the layer's least width
  (a lengthened pad that overlaps another pad of its net at a corner)
  would leave the metal too narrow between them, and are joined by a
  bar in the same way.
  One piece lies across each such gap: where other pieces of the net
  cover it only together, a checker that measures piece by piece
  (OpenROAD's `drt::check_drc`) would report the two edges. The
  search refuses a place where a piece would need more than eight
  such pieces; a piece that is being laid is joined with as many as
  it takes, since pieces of the same way laid just before it can ask
  more than the search saw. A piece that closes the gap to several
  shapes lying on each other is laid once, and one that lies wholly
  inside another of them is not laid;
- where a pin can be reached through one via only, the room of that
  via is kept for it from the start;
- for every other pin one way up is held until its net is routed:
  wires laid earlier over all the ways onto a pin would have to go
  again. Another net may still cross a held way, at the price of
  crowding that net, and then another is held for the pin while one
  is free;
- metal that stands alone and is smaller than the layer's least area
  (the pads of stacked vias) is lengthened along the layer's
  direction. Where other metal on its track leaves room for part of
  that length only (pads of neighbouring nets a pitch apart, each
  lengthened already), it takes the length there is and makes up the
  rest across the track, as little as will do;
- a space that a net's metal encloses on all sides and that is smaller
  than the layer's `MINENCLOSEDAREA` is filled with metal, and the
  gaps that metal leaves to the net's own beside it are closed too;
- a gate bears no more of a layer's metal than the antenna rules of
  the LEF files allow (see "Antenna rules" below).

The finished wires are measured once more as a whole, and
`design_wiring.rpt` lists what was found: nets not routed, shapes of
two nets touching or too near, gaps in one net's metal narrower than
the rule, two pieces of a net joined over less than the layer's least
width, shapes below the least area, enclosed spaces below the
least, nets in more than one piece. The rules known are width, spacing
by width and by length side by side, cut spacing, least area and least
enclosed area. End-of-line
spacing and minimum step are not, so a
sign-off check of the PDK's own may still find what this one does not.
Across its layer's direction a wire only steps from a track of the
lowest routing layer to the one beside it.

**Antenna rules.** While a chip is made, each layer of metal is etched
with the layers above it not yet there. Metal that is joined to a
transistor's gate at that moment, and to no diffusion (a cell's output,
a diode) through which the charge of the etching could leave, can
damage the gate when there is too much of it. The LEF files say how
much is too much: per layer a ratio of the metal's area or of the area
of its sides (the length around it times the layer's `THICKNESS`) to
the area of the gates on it (`ANTENNAAREARATIO`,
`ANTENNASIDEAREARATIO`), and what is allowed once a diffusion is on the
same metal (`ANTENNADIFFAREARATIO`, `ANTENNADIFFSIDEAREARATIO`, as a
number or a table by the diffusion's area, with `ANTENNAGATEPLUSDIFF`,
`ANTENNAAREAMINUSDIFF`, `ANTENNAAREADIFFREDUCEPWL` and the factors);
each pin of a cell gives its `ANTENNAGATEAREA` and `ANTENNADIFFAREA`.
Where a layer states a cumulative ratio (`ANTENNACUMAREARATIO`,
`ANTENNACUMSIDEAREARATIO`, `ANTENNACUMDIFFAREARATIO`,
`ANTENNACUMDIFFSIDEAREARATIO`; IHP's sg13g2 does, sky130 and gf180mcu
do not), what a gate bears is added up: the ratio on each routing
layer is added to those of the layers below it and the sum is held
against the cumulative limit, and the cuts' layers add up among
themselves likewise.

The drawn wires are measured as OpenROAD's `check_antennas` measures
them: layer by layer from the lowest, the metal of a net on that layer
is taken in the pieces it is in while only that layer and those below
exist, and each piece is held against the gates and diffusions joined
to it so far. On sky130 the ratio is of the sides, 400 with no
diffusion and several times that with a cell's output on the metal,
so the nets at risk are those of the input ports: nothing but gates
is on them. The metal of a net's own pins is the cell's and is left
out, also where a wire's shape lies on it: a via's pad inside the pin
it comes down on adds nothing, one that reaches beyond the pin adds
what reaches beyond.

Where a gate bears too much of a layer, its net is routed again with a
band of that layer kept free of it, from the far end of the net's wires
on the layer and as wide as holds what is too much (the aim is nine
tenths of the limit). What ran there has to cross the band on another
layer, whose metal is measured by itself. The gates are then measured
again, up to six times. A net that finds no way with the band has its
wires without it, and a round that would leave any net without a way
is undone as a whole; such gates stay in the report. A gate that is
over a cumulative limit is not helped this way: moving a stretch to
another layer leaves the sum as it is.

With `--diode-cell`, the gates that are still over a limit after that
get an antenna diode: a cell with one pin on a diffusion and no
output, through which the charge leaves as it would through a
driver's output, and the rules allow the gate many times more (IHP's
`sg13g2_antennanp`: 200 times the limit without). One diode goes on
the net of each such gate, or one for the gates that are on the same
piece of metal, in the gate's row on the side its pin is nearer, on
the nearest free sites; no cell is moved for it. It only helps from
the layer on that joins it to the gate (a diode that hangs on its net
by a wire of the third layer leaves the gate alone with its metal
while the first two are made), so the router joins a diode right
after its gate and to the gate's own wire, where that still runs on
the lowest routing layer and by a way on that layer alone; where
there is no such way, with the second layer as well, and failing that
as any pin is joined. Its pin is met by any via whose cut stands on
it, also one whose pad reaches beyond the pin. The nets with a new
diode are routed again and the gates measured again, up to eight
times, and once more after the hold repair has drawn its wires; a
gate still over then gets another. The diodes
are cells of the netlist (`design_gates.v`) and loads on their nets
in the timing. The build prints `N gates bore more metal than the
antenna rules allow on the wires as first drawn: M diodes put beside
them in R rounds`, and the gates left over as before.

With the PDKs' own limits no example design has a gate over, and the
option changes nothing. With the limits lowered to try it, gates over
on the wires as first drawn, diodes, and gates left:

| Build | Gates over | Diodes | Rounds | Left |
|---|---|---|---|---|
| IHP FIFO, limits / 4 | 2 | 2 | 1 | 0 |
| IHP hierarchical ALU, / 4 | 3 | 3 | 1 | 0 |
| IHP ALU, / 4 | 11 | 8 | 1 | 0 |
| IHP FIFO, / 16 | 160 | 137 | 6 | 0 |
| IHP hierarchical ALU, / 16 | 99 | 88 | 3 | 0 |
| IHP ALU, / 16 | 264 | 167 | 6 | 0 |
| gf180mcu ALU, / 8 | 1 | 1 | 1 | 0 |
| sky130 ALU behind a driving cell, / 8 | 110 | 117 | 7 | 0 |

OpenROAD's `check_antennas` on these layouts lists the same gates at
the same ratios as this flow's check, before and after the diodes,
and lists the relieved gates again when the diodes' diffusion is
taken out of the LEF.

`design_antenna.rpt` lists the gates that bear more than allowed (net,
cell and pin, layer, ratio and limit, and whether the ratio is the
layer's own or added up), the furthest over first, and
the build prints their number, or `No gate of N bears more metal than
the antenna rules allow`, with how often a net was routed again for
it. With LEF files that state no antenna rule nothing is measured and
no report is written.

Where a repair on the wires had them drawn again, every pass is printed
(`pass 1`, `pass 2`, ...: its time, the nets that kept their wires, and
how often a net was taken up), and `design_wiring.rpt` starts with the
same list. The first pass draws every net; each later one draws what a
repair touched and what that pushed aside. The time and the take-ups
in the `Detailed routing` line are those of all passes together.

Each layer's line says how the drawn wires fill the grid of the global
routes: the share of all tracks over all crossings between grid cells
that carry a wire, and the fullest crossing. Wires are counted as the
global routes count nets: the track over a pin belongs to the pin's
landing and is not among a crossing's tracks, so the wire that runs on
from a net's own landing is not among its wires. A crossing carries
more wires than tracks where nets changed tracks or left their plans
and use room that was counted for others; how many crossings do is
printed, and `design_wiring.rpt` has the figures per layer.

With the wires drawn, the design is timed with them
(`Timing after detailed routing`), and `design_timing.rpt`,
`design_timing.csv`, `design_routed.spef` and `design_routed_wires.csv`
are of the drawn wires: every piece on its own track with what lies on
the tracks beside it, and every via with its cut's resistance. A piece
is weighed as it is drawn, half its width beyond each end, and so is
every part of it between two places where a via stands on it or
another piece of its net ends: where two pieces meet, their ends lie
over each other and are both weighed, and both are in the way from one
point of the net to the next, with their resistance. That is how the extractor the
rules are written for takes a net apart, and its tables are fitted to
it. The vias' pads and the patches, which reach a little further than
the wires' ends, have no weight, as they have none there. (On
gf180mcu, whose router draws a short step onto most pins, the ends are
a tenth of the Metal2 that is weighed.) The worst slacks with
the global routes' wires are printed beside (`With wires as their
global routes laid them`). A net that could not be drawn keeps the wire
of its global route.

**Another PDK: gf180mcu.** The same flow runs on GlobalFoundries'
180 nm open PDK (gf180mcuC, the seven-track 5 V cells):

```bash
PDK=~/.ciel/ciel/gf180mcu/versions/<version>/gf180mcuC
LIB=gf180mcu_fd_sc_mcu7t5v0
skalp build design.sk -t gates -o build/gates --library-frequency 50 \
    --library $PDK/libs.ref/$LIB/lib/${LIB}__tt_025C_5v00.lib \
    --library-exclude $PDK/libs.tech/openlane/$LIB/no_synth.cells \
    --library-exclude $PDK/libs.tech/openlane/$LIB/drc_exclude.cells \
    --lef $PDK/libs.ref/$LIB/techlef/${LIB}__nom.tlef \
    --lef $PDK/libs.ref/$LIB/lef/$LIB.lef \
    --tracks $PDK/libs.tech/openlane/$LIB/tracks.info \
    --tap-cell ${LIB}__filltie --tap-distance 20 \
    --max-slew 3 \
    --clock-buffer "${LIB}__clkbuf_*" \
    --extraction-rules $PDK/libs.tech/openlane/rules.openrcx.gf180mcuC.nom
```

What it needs that sky130 does not:

- `--tracks`: the technology LEF gives its routing layers no `OFFSET`
  that fits the cells (the pins are drawn for tracks 0.28 um in), and
  OpenLane's `tracks.info` says where they are. Without it most pins
  have no track over them;
- `--max-slew`: the library has no `default_max_transition` (its pins
  allow up to 4 ns or more); 3 ns is what OpenLane takes for it;
- its cells' pins are on Metal1, which is not a routing layer here
  (wires run from Metal2 up), and many are polygons: see the ways onto
  a pin under "Detailed routing" above;
- its technology LEF writes `CLASS core` in lower case, which the
  reader takes as `CORE`;
- its library states a transition time as twice what it measures
  between 30% and 70% of the swing (`slew_derate_from_library : 0.5`),
  which timing follows wherever a wire shapes an edge.

At 50 MHz the five example designs (counter, clock domain crossing,
asynchronous FIFO, and the ALU flat and hierarchical) are routed with
every net drawn and nothing for this flow's own checker to report, and
meet setup and hold on their drawn wires. At 100 MHz the two ALUs miss
setup by 4.4 to 5.2 ns: these cells are slower than sky130's.

**A third PDK: IHP SG13G2.** The same flow runs on IHP's 130 nm open
PDK (`ihp-sg13g2`, the `sg13g2_stdcell` cells at 1.2 V):

```bash
PDK=<IHP-Open-PDK>/ihp-sg13g2
LIB=sg13g2_stdcell
skalp build design.sk -t gates -o build/gates --library-frequency 100 \
    --library $PDK/libs.ref/$LIB/lib/${LIB}_typ_1p20V_25C.lib \
    --library-exclude $PDK/libs.tech/librelane/$LIB/synth_exclude.cells \
    --library-exclude $PDK/libs.tech/librelane/$LIB/pnr_exclude.cells \
    --lef $PDK/libs.ref/$LIB/lef/sg13g2_tech.lef \
    --lef $PDK/libs.ref/$LIB/lef/$LIB.lef \
    --tracks $PDK/libs.tech/librelane/$LIB/tracks.info \
    --clock-buffer "sg13g2_buf_*" --max-clock-slew 0.15 \
    --fill-cell "sg13g2_fill_*" --diode-cell sg13g2_antennanp \
    --extraction-rules $PDK/libs.tech/librelane/openrcx/IHP_rcx_patterns.rules
```

It has no tap cells, so no `--tap-cell`; 0.15 ns is the clock
transition LibreLane builds this PDK's trees to. It has no cells of its
own for clock trees either: its buffers are named for them, and since
no exclusion list names them they buffer heavy nets too (see "Repairing
the loads"). What it needs that the other two do not:

- its only flip-flops have a reset (`sg13g2_dfrbpq_1`, reset when
  `RESET_B` is low): a register without one is that cell with the pin
  held high by a `sg13g2_tiehi` of its own (see "Mapping onto an Open
  PDK's Cells"). `sg13g2_dfrbp_1`, with two outputs, is left out;
- its cell LEF marks no pin `USE CLOCK`: the nets of a clock are found
  from the library's clock pins as well;
- its technology LEF writes keywords in mixed case (`ViaRULE`, `Via`)
  and gives the cut layers no `WIDTH`: keywords are read in any case,
  and a cut layer's width is that of the smallest cut of the vias on
  it;
- many pins are too small for a via's pad: see the ways onto a pin
  under "Detailed routing" above;
- its antenna rules are cumulative: see "Antenna rules" above, also
  for the diode;
- its library gives every pin a range of capacitance, which timing
  follows (see "Loads and wires" above): with the one figure between,
  setup slack on the ALU was 0.45 ns better than OpenSTA's on the same
  wires;
- its n-well may not be left open for one site between two cells:
  `--fill-cell` fills the rows;
- TopMetal1 is wide (1.64 um at least): see the straps' ends under
  "The power grid".

At 100 MHz the five example designs are routed with every net drawn
and nothing for this flow's own checker to report, no gate over an
antenna limit, every clock within 0.12 ns at its flip-flops, and meet
setup and hold on their drawn wires (the ALU with 0.7 ns of setup
slack).

What a block built this way does not pass are the PDK's density rules
(35 to 60% of each of Metal1 to Metal5, 25 to 70% of the TopMetals,
35 to 55% of the diffusion), and no fill of metal or diffusion is
added for them. They are rules of the whole chip: the PDK holds them
over the chip's area and over any 800 um square of it, its own filler
(`filler.py`, run on the GDS with KLayout) fills only inside a chip's
seal ring, and LibreLane runs filler and density check in its chip
flow, not on a block. A block of 60 to 150 um is one part of such an
area. What to expect when the chip is filled later, measured by
running the PDK's filler on the five routed blocks (a ring around
each for the purpose): the other rule decks stay clean; the fill
comes to 0.42 um of the wires and floats; by Magic's extraction the
wire capacitance grows by 4 to 18% (most on the smallest block; the
Metal4 fill over Metal3 wires is the largest part), which takes an
estimated 5 to 85 ps of setup slack (the ALU 0.69 to 0.61 ns), leaves
hold no worse, and moves the slowest transition from 1.19 to 1.21 ns.
OpenRCX does not see fill in a DEF, so these are estimates from a
ratio, not sign-off figures; a block with little slack should keep
about 0.1 ns for it. On the routed blocks the filler alone does not
reach every minimum either (Metal2 21 to 29%, Metal3 17 to 29%): the
free area between wires is in pieces too small for its squares, so a
chip of such blocks needs its fill tuned per layer.

Two commands work on DEF files directly, with the same `--lef` options:

```bash
# Is a placement legal, and how long are its wires? (Any tool's DEF.)
skalp check-placement build/gates/design_placed.def --lef tech.tlef --lef cells.lef

# ... and what will each net's wire weigh once routed?
skalp check-placement build/gates/design_placed.def --lef tech.tlef --lef cells.lef \
    --extraction-rules rules.openrcx --wire-report nets.csv

# Place the cells of another tool's floorplan (its die, rows, taps and pins)
skalp place-def floorplan.def --lef tech.tlef --lef cells.lef -o placed.def
```

`place-def` keeps the pins where the floorplan has them unless
`--move-pins` is given.

### Compiler Phases

When you run `skalp build`, you'll see:

```
Phase 1: HIR to MIR transformation
Phase 2: Clock Domain Crossing (CDC) analysis
Phase 3: Applying optimizations (level: None)
✅ Build complete!
📄 Output: "build/design.sv"
```

**Phase 1:** Parse and type-check
**Phase 2:** Analyze clock domain crossings
**Phase 3:** Optimize (currently disabled)

### Common Build Errors

**Error: File not found**
```
Error: Could not read source file 'src/main.sk'
```
→ Check file path with `-s` option

**Error: Syntax error**
```
Error: Unexpected token 'module' at line 5
```
→ Check SKALP syntax (not SystemVerilog!)

**Error: Type mismatch**
```
Error: Type mismatch: expected bit[8], found bit[16]
```
→ Check signal widths

---

## `skalp sim` - Simulate Design

Simulate a design from source, cycle by cycle (behavioural or gate level),
or a place-and-route build directory in time, with its routed delays. All
three simulators take the same stimulus options, so one command line runs on
each and their reports can be compared.

### Usage
```bash
skalp sim [OPTIONS] <DESIGN>
```

### Arguments
- `<DESIGN>` - A `.sk` source file, or the output directory of a place and
  route run (`skalp synth -f`), which is simulated in time like `skalp timed-sim`

### Options
- `-d, --duration <DURATION>` - How long to simulate: a bare number is cycles
  of the clock, otherwise a time such as `2us` (in timed simulation, which
  may have no clock or several, a bare number is in ns)
- `-o, --output <OUTPUT>` - Output waveform file (`.skw.gz`); defaults to `<name>.skw.gz` next to the source
- `--gate-level` - Gate-level simulation (HIR→MIR→LIR→SIR) instead of behavioral
- `--gpu` - Use GPU acceleration (Metal on macOS)
- `--ncl` - Simulate as NCL (Null Convention Logic) async circuit
- `--clock <NET=PERIOD>` - A clock to drive, such as `clk=10ns` (a bare number
  is in ns). Without one, the cycle simulators drive the input named like a
  clock every 10 ns, and timed simulation runs each clock at the frequency
  place and route timed it for
- `--set <NET=VALUE>` - Hold an input at a value (decimal or `0x` hex, a whole
  bus at once); other inputs are held low
- `--watch <NET>` - Report a signal's changes (a bus as one value); a name
  ending in `*` watches every signal it starts
- `--watch-from <TIME>` - Report changes only from this time on
- `--until <NET=VALUE>` - Stop once a signal has a value
- `--uart <NET[=BAUD]>` - Decode a UART transmit line (8N1, 1 Mbaud unless
  given) and print the text it sends, each line with the time it began, as
  `skalp uart --text` prints what a board sends
- `--uart-lines <N>` - Stop once the `--uart` line has sent this many lines
- `--corner`, `--power-up`, `--metastability` - Timed simulation only (see
  `skalp timed-sim --help`). `--corner calibrated` scales the build's
  delays to what a chip of the family measured, by routing switch class
  and cell type, from the device database's
  `<family>/timing/silicon_delays.json` (place and route keeps a copy in
  the build as `design_calibration.json`); `--corner calibrated:FILE`
  takes the calibration from a file instead. `examples/delay_calibration`
  measures a chip and fits such a file
- `--derate <F>` - Timed simulation only: multiply every delay by `F`,
  as when a large design slows the whole die while it runs (supply droop):
  `1.02` is 2% slower
- `--violations <N>` - Timed simulation only: how many timing violations to
  list (20 unless given), first the earliest, then grouped by cell (setup
  first, then the most often violated) with the net each reads, and as
  many latch races. A latch race is two inputs of a latch built in one
  cell (its output wired back to its own inputs, such as an arbiter's
  mutex) changing what it holds less than one trip round its loop apart.
  It is not a violation (deciding races is what a mutex is for, and an
  arbiter waits for it to settle); the latch settles to the first input's
  side with `--metastability x`, and to either at random with `resolve`
- `--energy` - Timed simulation only: estimate switching energy and average
  power from each net's toggles and its routed load (place and route writes
  each net's routing in `design_loads.json`). A toggle costs `C V^2 / 2`
  for the net's routing wires, the pins it reaches and the driving cell's
  insides; clock nets are reported apart, and the energy is broken down by
  block. The capacitances are round figures, not a vendor's: use it to
  compare designs on the same family, not to sign off power
- `--energy-from <TIME>` - Count toggles for `--energy` from this time on,
  to leave out power-up
- `--energy-nets <FILE>` - Also write each toggled net's energy to a CSV
  file (`net,driver,toggles,routing_fj,pins_fj,cells_fj,clock_fj`), to
  group it in other ways than by block, such as by clock domain
- `-h, --help` - Print help

### Examples

**Simulate for 100 cycles:**
```bash
skalp sim design.sk -d 100
```

**Simulate and write a waveform file:**
```bash
skalp sim design.sk -d 1000 -o waves.skw.gz
```

**Gate-level simulation:**
```bash
skalp sim design.sk --gate-level -d 100
```

**The same stimulus on the source and on a routed build:**
```bash
skalp sim counter.sk --set rst=0 --set en=1 --watch count --until count=5
skalp synth counter.sk -d ice40-hx8k -f -o out
skalp sim out --clock clk=20ns --set rst=0 --set en=1 --watch count --until count=5 -d 2us
```

**Read the same report from a simulation and from the board:**
```bash
skalp sim out --clock clk=8ns --uart uart_tx --uart-lines 2 -d 5ms
skalp uart --board certuspro-versa --seconds 10 --text
```

### Output

Simulation produces:
- Console output with design statistics and signal values
- A compressed waveform file (`.skw.gz`)

### GPU Acceleration

GPU acceleration (Metal on macOS) is opt-in with the `--gpu` flag:

```bash
skalp sim design.sk -d 1000 --gpu
```

---

## `skalp synth` - Synthesize for FPGA

Synthesize design for FPGA targets (using open-source tools).

### Usage
```bash
skalp synth [OPTIONS] --device <DEVICE> <SOURCE>
```

### Options
- `-d, --device <DEVICE>` - Target FPGA device (required)
- `-f, --full-flow` - Full flow (place, route, bitstream)
- `-o, --output <OUTPUT>` - Output directory (default: `build`)
- `--optimize <PRESET>` - Synthesis optimization preset
- `--pnr-preset <PRESET>` - P&R quality preset (`fast`, `default`, `balanced`, `high_quality`; `balanced` is `high_quality` with a shorter end to annealing: faster on large designs that route with room to spare, at a slightly higher placement cost)
- `--settle-wait <TIME>` - For measuring a device family's settle time on a
  board only: size every arbiter and step-decision wait of self-timed blocks
  to this length instead of from the family's figure (see
  `examples/settle_time/README.md`). Such a build is not safe to use
- `-h, --help` - Print help

Self-timed blocks and arbiters wait for their latches to settle, using the
family's measured settle time from its device database
(`<family>/timing/metastability.json`). A family without one gets a slow
assumed figure and a warning that its async timing is not signed off.

Nexus place and route copies high-fanout drivers once cells are placed: a
flip-flop, LUT or gate with 32 or more loads whose paths miss (or come within
0.3 ns of) their clock by the placement's timing estimate gets copies, each
driving a group of its loads split by where they sit and placed where its
group's paths gain most. Loads that share a slice's clock enable or set/reset
stay on one copy. A driver is split no more than it takes, and only when its
worst path improves. Copies are named `<original>__repN` and carry a
`REPLICA_OF` parameter; the log line `replicated the driver of` lists each
one with its estimated slack before and after. Replication happens after
synthesis, so equivalent-register merging never folds the copies back.

### Supported Devices

| Device | Family | Tools Used |
|--------|--------|------------|
| `ice40-hx1k` | Lattice iCE40 | Yosys + nextpnr |
| `ice40-hx8k` | Lattice iCE40 | Yosys + nextpnr |
| `ice40-up5k` | Lattice iCE40 | Yosys + nextpnr |
| `ecp5-25k` | Lattice ECP5 | Yosys + nextpnr |
| `ecp5-45k` | Lattice ECP5 | Yosys + nextpnr |

### Examples

**Synthesize for iCE40:**
```bash
skalp synth src/main.sk --device ice40-hx8k
```

**Full flow (place, route, bitstream) to a custom directory:**
```bash
skalp synth src/main.sk --device ice40-hx8k --full-flow -o out/
```

### Requirements

For synthesis, you need:
- **Yosys** - Logic synthesis
- **nextpnr** - Place and route
- **icepack** / **ecppack** - Bitstream generation

**Install on macOS:**
```bash
brew install yosys nextpnr-ice40 icestorm
```

**Install on Linux:**
```bash
apt-get install yosys nextpnr-ice40 fpga-icestorm
```

---

## `skalp program` - Program FPGA

Program FPGA device with bitstream.

### Usage
```bash
skalp program [OPTIONS] [BITSTREAM]
```

### Arguments
- `[BITSTREAM]` - Bitstream file to program (`.bin`)

### Options
- `-b, --board <BOARD>` - Target board (`icebreaker`, `icebreaker-bitsy`, `hx8k-breakout`, `upduino3`, `auto`; default `auto`)
- `--reset-only` - Reset the FPGA without programming
- `--list` - List detected boards and exit

### Examples

**Program iCE40:**
```bash
skalp program bitstream.bin
```

**Full workflow:**
```bash
# Synthesize
skalp synth src/main.sk --device ice40-hx8k -o counter.bin

# Program
skalp program counter.bin
```

### Requirements

- **iceprog** - For iCE40 devices
- **openocd** - For ECP5 devices
- FPGA board connected via USB

---

## `skalp lint` - Check Designs

Report likely mistakes in SKALP designs. Each file is checked with what it
imports, and only its own declarations are reported.

### Usage
```bash
skalp lint [OPTIONS] <FILES>...
```

### Options
- `-W, --warn <LINT>` - Report a lint as a warning (repeatable)
- `-D, --deny <LINT>` - Report a lint as an error (repeatable; `all` for every lint)
- `-A, --allow <LINT>` - Don't report a lint (repeatable)
- `--list` - List the lints and their default levels

Levels apply deny first, then warn, then allow, so `-D all -A unused_input`
makes every lint an error except unused inputs. The command exits with
status 1 when any finding is an error.

### Lints

| Lint | Default | Reports |
|------|---------|---------|
| `multiple_drivers` | deny | a signal or output driven from two places (two continuous assignments, or a continuous assignment and a clocked block) |
| `undriven_signal` | warn | a signal that is read but never written and has no initial value |
| `unused_signal` | warn | a signal that is never read |
| `unused_variable` | warn | a `let` that is never read |
| `unused_input` | warn | an input port the implementation never reads |
| `unused_function` | warn | a function nothing calls (not reported in a file with no implementation, which is a library) |
| `unused_parameter` | warn | a function parameter the body never reads |
| `implicit_truncation` | warn | an assignment that silently drops the high bits of a wider value |
| `deep_combinational` | warn | an output or register input reached through more than 32 levels of logic |

Names starting with `_` are exempt from the `unused_*` lints. Clock-domain
crossings are checked by every build.

### Example

```
$ skalp lint src/top.sk
error: `y` in `Top` is driven from 2 places: 2 continuous assignments
  --> src/top.sk:1:1
  help: drive it from one place: merge the assignments into one expression (a `match` or `if` expression), or split it into separate signals
  lint: multiple_drivers

1 error(s), 0 warning(s)
```

---

## `skalp fmt` - Format Source Files

Automatically format SKALP source files.

### Usage
```bash
skalp fmt [OPTIONS] [FILES]...
```

### Arguments
- `[FILES]...` - Files to format (default: all `.sk` files in `src/`)

### Options
- `--check` - Check formatting without modifying files
- `-h, --help` - Print help
- `-V, --version` - Print version

### Examples

**Format all files in project:**
```bash
skalp fmt
```

**Format specific files:**
```bash
skalp fmt src/main.sk examples/fifo.sk
```

**Check formatting (CI mode):**
```bash
skalp fmt --check
```

**Format with wildcard:**
```bash
skalp fmt src/*.sk
```

### Formatting Rules

SKALP formatter applies:
- Consistent indentation (4 spaces)
- Trailing whitespace removal
- Newline at end of file
- Consistent spacing around operators
- Aligned signal declarations

**Before:**
```skalp
entity Counter{in clk:clock in rst:reset out count:bit[8]}
impl Counter{signal c:bit[8]=0
on(clk.rise){if(rst){c=0}else{c=c+1}}count=c}
```

**After:**
```skalp
entity Counter {
    in clk: clock
    in rst: reset
    out count: bit[8]
}

impl Counter {
    signal c: bit[8] = 0

    on(clk.rise) {
        if (rst) {
            c = 0
        } else {
            c = c + 1
        }
    }

    count = c
}
```

---

## `skalp test` - Run Tests

Run project tests.

### Usage
```bash
skalp test [FILTER]
```

### Arguments
- `[FILTER]` - Optional test name filter

### Examples

**Run all tests:**
```bash
skalp test
```

**Run tests matching a filter:**
```bash
skalp test counter
```

---

## Common Workflows

### Development Workflow
```bash
# 1. Create project
skalp new my_design
cd my_design

# 2. Edit src/main.sk
vim src/main.sk

# 3. Build and check
skalp build

# 4. Format code
skalp fmt

# 5. Simulate
skalp sim src/main.sk -d 100
```

### FPGA Workflow
```bash
# 1. Build to SystemVerilog
skalp build

# 2. Synthesize
skalp synth src/main.sk --device ice40-hx8k -o bitstream.bin

# 3. Program device
skalp program bitstream.bin
```

### Multi-Target Build
```bash
# SystemVerilog for Vivado/Quartus
skalp build design.sk -t sv -o build/sv/

# VHDL for legacy tools
skalp build design.sk -t vhdl -o build/vhdl/

# Gate-level netlist
skalp build design.sk -t gates -o build/gates/
```

---

## Environment Variables

SKALP respects these environment variables:

| Variable | Purpose | Default |
|----------|---------|---------|
| `SKALP_STDLIB_PATH` | Location of the SKALP standard library | (bundled) |
| `RUST_LOG` | Logging level | (none) |

**Example:**
```bash
export SKALP_STDLIB_PATH=/path/to/skalp/crates/skalp-stdlib
export RUST_LOG=debug
skalp build design.sk
```

---

## Troubleshooting

### Command not found
```
bash: skalp: command not found
```
→ Add to PATH: `export PATH=$PATH:/path/to/skalp/target/release`

### Build fails with "file not found"
```
Error: Could not read source file
```
→ Check path: `skalp build -s src/main.sk`

### Simulation fails
```
Error: Invalid design file
```
→ `skalp sim` takes a `.sk` source file: `skalp sim design.sk -d 100`

### Permission denied (macOS)
```
Error: Permission denied
```
→ Allow in System Preferences → Security & Privacy

---

## See Also

- [Quick Start Guide](../quick-start.md) - Getting started tutorial
- [Syntax Reference](syntax.md) - Language syntax
- [Examples](../../../examples/) - Complete working examples

---

**Quick Reference Card:**

```bash
# Create, build, simulate
skalp new project && cd project
skalp build
skalp sim src/main.sk -d 100

# Format and check
skalp fmt
skalp fmt --check

# Synthesize and program
skalp synth src/main.sk --device ice40-hx8k
skalp program bitstream.bin

# Get help
skalp --help
skalp <command> --help
```
