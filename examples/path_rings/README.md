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
