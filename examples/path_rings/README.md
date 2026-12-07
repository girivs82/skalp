# Measuring a design's own paths on a chip

A bundled-data async block steps when its matched delay says its data has
settled. SKALP sizes that delay from the timing model at the device database's
calibrated corner (see `../delay_calibration`), with a margin. How far the
model is off for one block's paths, on one chip, is what this measures: each
async block's slowest data paths are closed into ring oscillators that keep the
path's cells on their sites and its nets on their wires, and each ring's period
on the chip is compared with the timed simulation of the same build.

The rings are a separate build. The design's own build is not changed.

## Steps

1. **Paths.** List each async block's slowest routed paths in the design's
   build:

   ```
   skalp async-paths DESIGN_BUILD --corner calibrated --per-check 2 --json paths.json
   ```

   The rings are taken in the file's order, and a path that shares a cell with
   one already taken is left out. Put the paths you want most first (for
   example the slowest path of each block and check, then the rest).

2. **Controller.** Generate and synthesize the controller for as many rings as
   you want (at most the paths you have):

   ```
   python3 gen_controller.py --rings N --clk-pin <pin> --clk-mhz <MHz> --uart-pin <pin> --out ctl_src
   (cd ctl_src && skalp synth path_ring_ctl.sk -d <device> -o ../ctl)
   ```

   Use only pins the board leaves free for the FPGA to drive: the controller
   drives the UART pin and reads the clock.

3. **Ring netlist.**

   ```
   skalp path-rings --netlist DESIGN_SYNTH/design_gates.json --paths paths.json \
       --controller ctl/design_gates.json -o ring/design_gates.json --manifest ring/rings.json
   ```

   It prints each ring and each path it left out, with the reason. A path
   through a cell input that cannot reach the path's output for any value of
   the cell's other inputs (a multiplier's timing arc from a high operand bit to
   a low product bit) is left out: that arc is not a real path.

4. **Place and route** on the design's placement and routes:

   ```
   skalp pnr ring/design_gates.json -d <device> -o RING_BUILD \
       --from-placement DESIGN_BUILD/placement.json --route-hints DESIGN_BUILD/design_routes.json
   python3 check_routes.py --design DESIGN_BUILD --rings RING_BUILD \
       --manifest ring/rings.json --paths paths.json
   ```

   The check lists any path cell that moved and any net between two path cells
   that left the design's switches.

5. **Measure.** Load the ring build to SRAM, capture a minute or more of its
   UART output (`skalp uart > capture1.txt`), load it again and capture again.

6. **Compare.**

   ```
   python3 fit_rings.py --skalp skalp --build RING_BUILD --manifest ring/rings.json \
       --clk-mhz <MHz> --dwell 14 capture1.txt capture2.txt --out fit.json
   ```

   For each ring: its period in the timed simulation and on the chip, and
   their ratio. A ratio below 1 means the path is faster on this chip than the
   model says.

## How a ring is made

- A look-up table on the path gets a truth table that copies the path input.
  Its delay from that input does not depend on the table. Its other inputs are
  tied low.
- Any other cell (a carry cell, a multiplier) keeps its function. Its other
  inputs are tied to constants that make the output follow the path input,
  found by search. A carry cell's carry in comes from the cell below it on its
  chain's own wire. When the path does not enter by it, the cell below is
  added to the build, holding a constant carry out, or the constants must work
  for either value.
- A ring is closed by one new look-up table from the last cell back to the
  path's start net, with the ring's enable. It is a NAND when the path keeps
  the sense, so the ring inverts once, and an AND when the path inverts. A
  disabled ring stands still.
- The start nets, each gated by its enable, are ORed into the controller's
  counting input. The controller runs one ring at a time, divides it by 16
  where it runs, and counts the result on the board clock.

The closing gate and the branches to it and to the OR tree are new, so a ring
is not exactly the design's path. The timed simulation of the ring build has
them too, so the comparison is like for like.

## The controller's report

Every 2^22 board clocks it sends one line of sixteen 8-digit hex words:

| word | |
|------|-|
| w0 | `4d0000PP`, PP the page |
| w1 | line number |
| w2 | rounds done (every ring has had a turn) |
| w3 | board clocks counted per turn |
| w4..w15 | the totals of rings 12×PP to 12×PP+11 |

A ring's period is rounds × w3 × (board clock period) / (16 × total).

## Choosing taps at power-up

A design built with matched-delay taps (`skalp pnr --delay-taps N`) runs
safely on any part with every tap clear: its delays are sized for the slowest
paths against the fastest delays. A faster part can set taps and run its
async blocks sooner. Rather than a separate ring build per board, the design
can measure itself each time it powers up: *replica* rings, copies of each
block's slowest path and of a few delay chains placed next to the originals,
and a small selector that times them, sets the taps and only then lets the
design start.

The selector's logic is the same for every design of a given ring count. The
numbers that depend on the design's timing (what each ring should count at
the model, which taps are safe at which measured ratio) are look-up tables
that `path-rings` adds beside it. A second build with the real numbers changes
only those tables' truth tables, so it keeps every cell and route of the
first, and the rings it measures are the ones the numbers came from.

1. **Rings and tap groups**, from the tapped build (`DESIGN_BUILD`):

   ```
   skalp async-paths DESIGN_BUILD --corner calibrated --per-check 2 --json paths.json
   python3 tap_rom.py select --paths paths.json --netlist DESIGN_BUILD/design_routed.json \
       --out sel [--avoid <multiplier cell type>] [--chains 4] [--in-place] [--dwell 13]
   ```

   It keeps each block's slowest path it can copy (look-up tables, buffers and
   carry cells), adds samples of the longest delay chains (at most 16 rings
   in all), and makes one tap group per block and tap number, setting that
   tap of every delay of the block.

2. **First build**, whose tables expect nothing and set no tap:

   ```
   python3 gen_tap_selector.py --config sel/selector.json --out sel_src
   (cd sel_src && skalp synth tap_selector.sk -d <device> -o ../sel_ctl)
   python3 tap_rom.py tables --sel sel --out tables1.json
   skalp path-rings --netlist DESIGN_BUILD/design_routed.json --paths sel/paths.json \
       --controller sel_ctl/design_gates.json --replicas --clock-net <clock net> \
       --tables tables1.json --hold-net <net> -o pass1_net/design_gates.json \
       --manifest pass1_net/rings.json
   skalp pnr pass1_net/design_gates.json -d <device> -o PASS1 --delay-taps N --tap-shortest S \
       --bundle-timing calibrated \
       --from-placement DESIGN_BUILD/placement.json --route-hints DESIGN_BUILD/design_routes.json
   ```

   `--bundle-timing calibrated` adds the checks at the device's
   silicon-calibrated corner to the timing report: the corner the model
   periods are simulated at, and the one the tap tables are worked out at.

   `--hold-net` names a net that starts the design (an initialisation done
   flag): its loads see it ANDed with the selector's `done`. If that net is
   already on one of the design's slowest paths, `--hold-registered` puts
   the AND before a register on the selector's clock, so the loads see it a
   clock later and the hold adds no logic level. The copies carry
   `PLACE_NEAR`, so the placer puts each next to the cell it copies.

   With `select --in-place`, the chain rings are not copies: each is the
   whole `go` delay of a self-timed block, rung where it is. `path-rings`
   gives every stage of the delay a ring input (`<delay>_ring`;
   `(source | ring) & previous`, the first stage `source | (ring & !last)`)
   and makes the ring net `ring_en[k] & ring_on & !ncl_ack`. The ring's
   enable also stops the block: the block's own cells read its run request
   (`ncl_req`) ANDed with the enable's inverse, so a step that has begun
   runs to its end and the block then waits. The selector raises `ring_on`
   64 clocks into the ring's turn, once the step decision the falling request
   may have caught has settled, and only then, with the acknowledge low,
   does the delay ring. Its source, the step request, is low all that time,
   so the delay's AND holds `go` low: no step runs and no state changes.
   When the enable falls the ring stops, and the block's step guard holds
   its next step until every stage has cleared. Only a delay whose stages
   feed nothing but the chain, its AND and the step guard may ring (anything
   else is refused), and later place-and-route rounds keep the ring input on
   every stage, new ones too. The ring costs no cells beyond one look-up
   table for the ring net and one for the block's request.

3. **Model periods**, from the first build's timed simulation, and the real
   tables:

   ```
   python3 tap_rom.py periods --skalp skalp --build PASS1 --manifest pass1_net/rings.json \
       --clock <clock net> --clk-ns <period> --duration <time> --out periods.json
   python3 tap_rom.py tables --sel sel --manifest pass1_net/rings.json --periods periods.json \
       --timing PASS1/timing_report.json --clk-ns <period> [--margin 0.15] --out tables2.json
   ```

   The selector counts each ring divided by 2^prescale (`select --prescale`,
   4 by default) on the clock, so a divided ring must be slower than half the
   clock: `tables` stops on a ring shorter than 2.5 clocks over that divider
   (a short path placed tightly can ring at 1-2 ns). Select again with a
   larger `--prescale`, and `--dwell` one more for each step to keep the counts.

4. **Second build**: the first build's netlist with the new truth tables,
   placed and routed as the first:

   ```
   python3 tap_rom.py patch --netlist PASS1/design_routed.json --tables tables2.json \
       --out pass2_net/design_gates.json
   skalp pnr pass2_net/design_gates.json -d <device> -o PASS2 --delay-taps N --tap-shortest S \
       --bundle-timing calibrated --from-placement PASS1/placement.json --route-hints PASS1/design_routes.json
   ```

At power-up the selector waits 2^por clocks (4096 by default), runs each ring for 2^dwell clocks
in turn and computes its period against the model. R is the largest path
ratio over the smallest chain ratio: how much slower than the model the paths
are, relative to the delays. The selector's output `level` counts the
boundaries 0.8 × 1.03^k (k = 0 .. 14, by default) below R, and each tap
group's table sets its taps at the levels whose upper boundary is at most the
group's threshold, where every check of every delay of the group still holds
with the margin:

    T = min over checks of (control - save_k) / (data × (1 + margin))

A ring that does not run, or an R outside 1/4 .. 4, gives level 15, at which
every tap stays clear. Then `done` rises and the design starts.
