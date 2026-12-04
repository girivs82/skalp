#!/usr/bin/env python3
"""Compare a path-ring build's rings on a chip with its timed simulation.

  python3 fit_rings.py --skalp skalp --build BUILD --manifest rings.json \\
      --clk-mhz 125 --dwell 14 [--corner calibrated] capture.txt [capture2.txt ...] [--out fit.json]

BUILD is the ring build's place-and-route directory, rings.json what `skalp path-rings
--manifest` wrote, and each capture the controller's UART output (`skalp uart > capture.txt`)
from one load. --clk-mhz and --dwell must be what gen_controller.py was given.

For each ring it prints the period on the chip (from the counts), in the simulation (one run
through every ring's turn, timing the ring's tap net), and their ratio: the factor by which the
timing model's delays of that path are off on this chip. Several captures are averaged and
their spread shown. --out writes the table as JSON, with each path's name (block, check, delay).
"""
import argparse
import json
import re
import subprocess
import sys
import tempfile
from pathlib import Path

LINE = re.compile(r"((?:[0-9a-f]{8} ){15}[0-9a-f]{8})")
SETTLE = 256  # as gen_controller.py
PRESCALE = 16
POR = 4096


def chip_periods(path, n, clk_ns):
    """Each ring's period (ns) in one capture: from the first and last line of each page."""
    pages = {}
    for text in Path(path).read_text(errors="replace").splitlines():
        m = LINE.search(text)
        if not m:
            continue
        w = [int(x, 16) for x in m.group(1).split()]
        if w[0] >> 8 != 0x4D0000:
            continue
        pages.setdefault(w[0] & 0xFF, []).append(w)
    out = {}
    for page, lines in pages.items():
        if len(lines) < 2:
            continue
        a, b = lines[0], lines[-1]
        rounds = (b[2] - a[2]) % (1 << 24)
        window = b[3]
        for i in range(12):
            k = 12 * page + i
            if k >= n:
                break
            counts = (b[4 + i] - a[4 + i]) % (1 << 32)
            if rounds <= 0 or counts == 0:
                out[k] = None
                continue
            # each turn counts window * clk_ns / (PRESCALE * period) edges
            out[k] = rounds * window * clk_ns / (PRESCALE * counts)
    return out


def sim_periods(skalp, build, rings, n, clk_ns, dwell, corner, extra, clock):
    turn = 1 << dwell
    start = POR * clk_ns
    end = (POR + n * turn + 64) * clk_ns
    cmd = [skalp, "sim", str(build), "--corner", corner, "--clock", f"{clock}={clk_ns}",
           "-d", f"{end:.0f}ns", "--watch-from", f"{start:.0f}ns", *extra]
    for r in rings:
        cmd += ["--watch", r["tap_net"]]
    with tempfile.TemporaryDirectory() as tmp:
        csv_path = Path(tmp) / "changes.csv"
        cmd += ["--watch-file", str(csv_path)]
        res = subprocess.run(cmd, capture_output=True, text=True)
        if res.returncode != 0:
            sys.exit(f"{' '.join(cmd)}\n{res.stdout[-3000:]}{res.stderr[-3000:]}")
        changes = {}
        for line in csv_path.read_text().splitlines()[1:]:
            net, t, _ = line.rsplit(",", 2)
            changes.setdefault(net, []).append(float(t))
    out = {}
    for r in rings:
        # the ring's own turn, past the settling clocks
        k = r["index"]
        t0 = (POR + k * turn + SETTLE) * clk_ns
        t1 = (POR + (k + 1) * turn) * clk_ns
        times = [t for t in changes.get(r["tap_net"], []) if t0 <= t <= t1]
        out[k] = (times[-1] - times[0]) / ((len(times) - 1) / 2) if len(times) >= 5 else None
    return out, res.stdout


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--skalp", default="skalp", help="skalp binary built with the device's backend")
    ap.add_argument("--build", required=True, help="the ring build's place-and-route directory")
    ap.add_argument("--manifest", required=True, help="rings.json from skalp path-rings")
    ap.add_argument("--clk-mhz", type=float, required=True, help="board clock (as gen_controller.py)")
    ap.add_argument("--dwell", type=int, default=14, help="log2 clocks per turn (as gen_controller.py)")
    ap.add_argument("--corner", default="calibrated", help="corner to simulate (default calibrated)")
    ap.add_argument("--clock", default="ring_ctl.top.clk",
                    help="the board clock input in the ring build (default ring_ctl.top.clk)")
    ap.add_argument("--sim-arg", action="append", default=[], help="extra argument for skalp sim")
    ap.add_argument("--sim-only", action="store_true", help="only simulate (no captures yet)")
    ap.add_argument("--out", help="write the table as JSON")
    ap.add_argument("captures", nargs="*", help="UART captures, one per load")
    a = ap.parse_args()
    manifest = json.loads(Path(a.manifest).read_text())
    rings = manifest["rings"]
    n = max(r["index"] for r in rings) + 1
    clk_ns = 1e3 / a.clk_mhz
    if not a.captures and not a.sim_only:
        ap.error("give captures, or --sim-only")

    sim, _ = sim_periods(a.skalp, a.build, rings, n, clk_ns, a.dwell, a.corner, a.sim_arg, a.clock)
    chips = [chip_periods(c, n, clk_ns) for c in a.captures]
    rows = []
    print(f"{'ring':>4} {'cells':>5} {'sim ns':>9} {'chip ns':>9} {'spread':>7} {'chip/sim':>8}  path")
    for r in rings:
        k = r["index"]
        loads = [c.get(k) for c in chips]
        loads = [p for p in loads if p]
        chip = sum(loads) / len(loads) if loads else None
        spread = (max(loads) - min(loads)) / chip if len(loads) > 1 else 0.0
        ratio = chip / sim[k] if chip and sim.get(k) else None
        rows.append({"index": k, "name": r["name"], "cells": r["hops"], "sim_ns": sim.get(k),
                     "chip_ns": chip, "loads_ns": loads, "ratio": ratio})
        fmt = lambda v, f: format(v, f) if v is not None else "-"
        print(f"{k:4d} {r['hops']:5d} {fmt(sim.get(k), '9.3f')} {fmt(chip, '9.3f')} "
              f"{100 * spread:6.2f}% {fmt(ratio, '8.4f')}  {r['name']}")
    if a.out:
        Path(a.out).write_text(json.dumps({"corner": a.corner, "clock_mhz": a.clk_mhz,
                                           "captures": a.captures, "rings": rows}, indent=2) + "\n")
        print(f"wrote {a.out}")


if __name__ == "__main__":
    main()
