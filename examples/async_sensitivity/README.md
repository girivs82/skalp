# Measuring how sensitive an async design is

A bundled-data async block is correct only while each matched delay stays
longer than the paths it covers. Process, supply, temperature and routing
move the two apart. SKALP sizes matched delays across the corners, but that
says nothing about how much further they could drift before the design
fails, or which structures fail first. Two options of the timed simulation
answer that on a placed and routed build:

- `--skew F` slows every delay by `F` except the delays of the matched
  delays and step control, which it speeds up by `F`. Data gets `F` times
  slower and the async timing `F` times faster, so the ratio between them
  changes by `F^2`. The largest `F` at which a design still runs is its
  margin against a uniform drift between logic and its matched delays.
- `--jitter SPREAD[:SEED]` scales each cell, and the wires into it, by a
  factor of its own between `1-SPREAD` and `1+SPREAD`. Clock network wires
  keep their delays, since a clock network is built balanced. Each seed is
  one die. This stresses local variation, which is what exposes a control
  signal that is only glitch-free when its inputs arrive in a certain order.

Both apply after `--corner` and `--derate`.

## A pass needs a functional check

Use a design that checks its own results, such as an error counter. A
value that arrives completely late does not show up as a setup violation:
the register takes the old value cleanly and the new one looks like the
next step's data. Only the wrong result shows it.

## The fixture and the sweep

`mac_chain.sk` is a self-timed source, a 16x16 multiply-accumulate block,
and a checker that recomputes the sum and counts the wrong values.

```sh
skalp synth mac_chain.sk -d nexus-lfcpnx100 -f -o mac
./sweep.py mac --until steps=500 --clean errs \
    --corner calibrated --clock clk=8ns --set run=1 -d 100us
```

`sweep.py` bisects `--skew` between 1 and `--max` (3 by default). A run
passes when it reaches `--until`, reports no timing violation and none of
the `--clean` signals ever changes. Anything else on the command line goes
to `skalp sim`. For jitter, run the same simulation over many seeds at a
spread and count the failing seeds.

On an LFCPNX-100 this fixture passed up to a skew of 1.90 from the fast
corner, 1.70 from the slow corner and 1.72 from the calibrated one, and
all 20 seeds at each jitter spread up to 0.7. Margins this wide are expected for a
simple design. The point of the tools is to compare designs, and styles of
async control, against each other.
