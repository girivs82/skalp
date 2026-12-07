#!/usr/bin/env python3
"""Make the inputs of a power-up tap selector (gen_tap_selector.py) for a design built with
matched-delay taps (`skalp pnr --delay-taps N`), around two builds. See README.md ("Choosing
taps at power-up").

  python3 tap_rom.py select --paths paths.json --netlist BUILD/design_routed.json --out sel \
      [--avoid MULT18X18] [--chains 4] [--chain-stages 24] [--in-place] [--dwell 13] [--prescale 4] [--low 0.8] [--step 1.03] [--report CLOCKS]

picks the rings: each async block's slowest path from `skalp async-paths --json paths.json`
(leaving out paths through cells of the --avoid types, which replica rings cannot copy), and
--chains samples of matched-delay chains (their first --chain-stages stages, from the longest
delays in different blocks), or with --in-place the whole `go` delays of --chains self-timed
blocks, rung where they are (`path-rings` stops the block while its delay rings, so no copy is
needed and the ring is the delay itself). Writes sel/paths.json (for `skalp path-rings --paths`),
sel/selector.json (gen_tap_selector.py's config) and sel/groups.json: one tap group per block
and tap number, setting that tap of every delay of the block.

  python3 tap_rom.py tables --sel sel --out tables.json [--manifest rings.json \\
      --periods periods.json --timing PASS1/timing_report.json --clk-ns 13.333 \\
      [--margin 0.15] [--corner calibrated]]

writes the look-up tables for `skalp path-rings --tables`: `ex[0..15]` from `sel[0..3]`, each
ring's expected count, and for each tap group a table from its block's ring's level
(`levels[4k..4k+3]`, or the die's `level[0..3]` for a block without a path ring) that sets the group's
taps at the levels where they are safe. Without --periods (the first build) every expected count
is 0 and no tap is ever set. With them, a ring's expected count is what it counts in a turn at
its model period, and a group's tap is set at level q when the level's upper boundary is at most
the group's threshold: the largest ratio R (paths' slowness over the chains' slowness, against
the model at --corner) at which every check of every delay of the group still holds with
--margin,

  T = min over checks of (control - save_k) / (data * (1 + margin))

with control, data and save_k (how much earlier the control arrives with tap k set) from the
timing report's checks at that corner (`bundles_by_corner`).

  python3 tap_rom.py periods --skalp skalp --build PASS1 --manifest rings.json \
      --clock NET --clk-ns 13.333 --duration 400us [--corner calibrated] --out periods.json

runs the first build's timed simulation and times each ring's tap net while the selector has it
enabled: the ring's period in the model.

  python3 tap_rom.py patch --netlist PASS1/design_routed.json --tables tables.json \
      --out pass2/design_gates.json

gives the first build's netlist the tables' new truth tables, for a second place and route that
keeps every cell and route (`--from-placement PASS1/placement.json --route-hints
PASS1/design_routes.json`).
"""
import argparse
import json
import re
import subprocess
import sys
import tempfile
from collections import defaultdict
from pathlib import Path

SETTLE = 256  # as gen_tap_selector.py
# A ring's divided output is sampled on the clock: its period must be this
# many clock periods at least (more than 2, with room for the ring running
# faster than the model)
MIN_DIVIDED_CLOCKS = 2.5
TAP = re.compile(r"^(.*)_tap(\d+)$")


def load_netlist(path):
    d = json.loads(Path(path).read_text())
    cells = {c["path"]: c for c in d["cells"]}
    return d, cells


def chain_of(d, cells, delay):
    """The stages of a matched delay ending in cell `delay`, first first: (start net, [cells]).

    From the delay's last cell back through each stage's chain input (pin 1) while the driver is
    another stage of the same delay (same source op, two or more inputs); the first stage's own
    driver (one input) drives the start net."""
    nets = d["nets"]
    by_id = d["cells"]
    last = cells.get(delay)
    if last is None:
        return None
    op = last.get("source_op")
    stages = []
    cell = last
    while True:
        if len(cell["inputs"]) < 2:
            return None
        drv = nets[cell["inputs"][1]]["driver"]
        if drv is None:
            return None
        prev = by_id[drv]
        if prev.get("source_op") != op:
            return None
        if len(prev["inputs"]) < 2:
            start = nets[cell["inputs"][1]]["name"]
            stages.reverse()
            return start, [cell] + stages
        stages.append(cell)
        cell = prev


def select(a):
    paths = json.loads(Path(a.paths).read_text())
    d, cells = load_netlist(a.netlist)
    avoid = set(a.avoid)
    out = Path(a.out)
    out.mkdir(parents=True, exist_ok=True)

    # each block's slowest path it can copy
    best = {}
    for p in paths:
        if len(p["hops"]) < a.min_cells or any(h[1] in avoid for h in p["hops"]):
            continue
        b = p["block"]
        if b not in best or p["arrival_ps"] > best[b]["arrival_ps"]:
            best[b] = p
    chosen = [best[b] for b in sorted(best)]

    # the delays, by block, from their tap nets
    taps = defaultdict(lambda: defaultdict(list))  # block -> k -> [tap net]
    delays = defaultdict(set)
    for n in d["nets"]:
        m = TAP.match(n["name"])
        if not m:
            continue
        cell = m.group(1) + "_and"
        if cell not in cells:
            continue
        block = cell.split(".ncl_bundle")[0] if ".ncl_bundle" in cell else cell.rsplit(".", 2)[0]
        taps[block][int(m.group(2))].append(n["name"])
        delays[block].add(cell)

    # chain samples: the longest delays, in different blocks
    lengths = []
    for block, ds in delays.items():
        for delay in ds:
            c = chain_of(d, cells, delay)
            if c and (a.in_place or len(c[1]) > a.chain_stages):
                lengths.append((len(c[1]), block, delay, c))
    lengths.sort(reverse=True)
    net_names = {n["name"] for n in d["nets"]} if a.in_place else set()
    used = set()
    for n, block, delay, (start, stages) in lengths:
        if len(used) >= a.chains:
            break
        if block in used:
            continue
        if a.in_place:
            # the block's own `go` delay, rung where it is: only a self-timed block's
            if ".ncl_bundle.go." not in delay or f"{block}.__ncl_step_req" not in net_names:
                continue
            used.add(block)
            chosen.append({"block": block, "delay": delay, "times": "chain_in_place",
                           "arrival_ps": 0, "start_net": "", "hops": [], "end_cell": delay,
                           "end_input": 1})
            continue
        used.add(block)
        hops = []
        prev = start
        for s in stages[: a.chain_stages]:
            pin = [d["nets"][i]["name"] for i in s["inputs"]].index(prev)
            hops.append([s["path"], s["cell_type"], pin, 0])
            prev = d["nets"][s["outputs"][0]]["name"]
        chosen.append({"block": block, "delay": delay, "times": "chain", "arrival_ps": 0,
                       "start_net": start, "hops": hops, "end_cell": stages[a.chain_stages]["path"],
                       "end_input": 1})

    groups = []
    for block in sorted(taps):
        for k in sorted(taps[block]):
            groups.append({"block": block, "tap": k, "nets": sorted(taps[block][k]),
                           "delays": sorted(TAP.match(t).group(1) + "_and" for t in taps[block][k])})
    if len(chosen) > 16:
        sys.exit(f"{len(chosen)} rings: the selector takes at most 16")
    (out / "paths.json").write_text(json.dumps(chosen, indent=1))
    (out / "groups.json").write_text(json.dumps(groups, indent=1))
    (out / "selector.json").write_text(json.dumps({
        "dwell": a.dwell, "prescale": a.prescale, "low": a.low, "step": a.step, "report": a.report,
        "rings": ["chain" if p["times"].startswith("chain") else "path" for p in chosen]}, indent=1))
    print(f"{len(chosen) - len(used)} path rings ({', '.join(sorted(best))}), "
          f"{len(used)} chain samples ({', '.join(sorted(used))}); "
          f"{len(groups)} tap groups over {sum(len(g['nets']) for g in groups)} tap nets")
    left = sorted({p['block'] for p in paths} - set(best))
    if left:
        print(f"no path ring for {', '.join(left)}")


def periods(a):
    man = json.loads(Path(a.manifest).read_text())
    rings = man["rings"]
    cmd = [a.skalp, "sim", str(a.build), "--corner", a.corner, "--clock", f"{a.clock}={a.clk_ns}",
           "-d", a.duration, *a.extra]
    for r in rings:
        cmd += ["--watch", r["tap_net"]]
    with tempfile.TemporaryDirectory() as tmp:
        csv_path = Path(tmp) / "changes.csv"
        cmd += ["--watch-file", str(csv_path)]
        res = subprocess.run(cmd, capture_output=True, text=True)
        if res.returncode != 0:
            sys.exit(f"{' '.join(cmd)}\n{res.stdout[-3000:]}{res.stderr[-3000:]}")
        changes = defaultdict(list)
        for line in csv_path.read_text().splitlines()[1:]:
            net, t, _ = line.rsplit(",", 2)
            changes[net].append(float(t))
    out = {}
    for r in rings:
        # the ring runs only in its turn: time it past the turn's first settle clocks
        t = changes.get(r["tap_net"], [])
        if len(t) < 20:
            out[r["index"]] = None
            print(f"ring {r['index']:2}: {len(t)} changes: did not run  {r['name']}")
            continue
        t0 = t[0] + SETTLE * a.clk_ns
        t = [x for x in t if x >= t0]
        p = (t[-1] - t[0]) / ((len(t) - 1) / 2)
        out[r["index"]] = p
        print(f"ring {r['index']:2}: {p:8.3f} ns  {r['name']}")
    Path(a.out).write_text(json.dumps({"corner": a.corner, "periods_ns": out}, indent=1))


def tables(a):
    sel = Path(a.sel)
    cfg = json.loads((sel / "selector.json").read_text())
    groups = json.loads((sel / "groups.json").read_text())
    if a.periods and not a.manifest:
        sys.exit("tables --periods needs the build's --manifest")
    man = json.loads(Path(a.manifest).read_text()) if a.manifest else {"rings": []}
    rings = sorted(man["rings"], key=lambda r: r["index"])
    kinds = ["chain" if "[chain" in r["name"] else "path" for r in rings]
    if a.manifest and kinds != cfg["rings"]:
        sys.exit(f"the build's rings ({kinds}) are not the selector's ({cfg['rings']}): "
                 "path-rings left a path out; select again without it")
    bounds = [cfg["low"] * cfg["step"] ** k for k in range(15)]
    # Each block's path ring (sel/paths.json is in ring order)
    ring_of = {}
    for i, (p, kind) in enumerate(zip(json.loads((sel / "paths.json").read_text()), cfg["rings"])):
        if kind == "path":
            ring_of.setdefault(p["block"], i)
    window = (1 << cfg["dwell"]) - SETTLE
    prescale = 1 << cfg.get("prescale", 4)
    expected = [0] * 16
    th = [None] * len(groups)
    if a.periods:
        per = {int(k): v for k, v in json.loads(Path(a.periods).read_text())["periods_ns"].items()}
        for r in rings:
            p = per.get(r["index"])
            if p and prescale * p < MIN_DIVIDED_CLOCKS * a.clk_ns:
                sys.exit(f"ring {r['index']} ({r['name']}) runs at {p:.2f} ns: divided by {prescale} "
                         f"it is too fast to count on a {a.clk_ns} ns clock; select with a larger "
                         f"--prescale (and --dwell one more per step, to keep the counts)")
            e = 0 if not p else round(window * a.clk_ns / (prescale * p))
            if e >= 1 << 16:
                sys.exit(f"ring {r['index']} would count {e}: lower the dwell")
            if e and e < 200:
                print(f"warning: ring {r['index']} counts only {e} in a turn ({r['name']})")
            expected[r["index"]] = e
            print(f"ring {r['index']:2}: expect {e:5}  {r['name']}")
        rep = json.loads(Path(a.timing).read_text())
        corners = dict(rep.get("bundles_by_corner", []))
        if a.corner not in corners:
            sys.exit(f"the timing report has no checks at corner {a.corner!r} "
                     f"(has {', '.join(corners) or 'none'}): place and route with "
                     f"`--bundle-timing calibrated` for the calibrated corner, or with a newer skalp")
        checks = defaultdict(list)
        for c in corners[a.corner]:
            checks[c["delay"]].append(c)
        for gi, g in enumerate(groups):
            worst = None
            for delay in g["delays"]:
                for c in checks.get(delay, []):
                    save = dict((k, v) for k, v in c.get("tap_saves_ns", [])).get(g["tap"])
                    if save is None:
                        sys.exit(f"{delay} has no tap {g['tap']} in the timing report")
                    # Checks a delay's length does not move (SKALP's report-only
                    # ones: in-block holds, latch races, pulse returns) bound no tap
                    if c["data_ns"] <= 0 or c["times"] in REPORT_ONLY:
                        continue
                    r = (c["control_ns"] - save) / (c["data_ns"] * (1 + a.margin))
                    worst = r if worst is None else min(worst, r)
            if worst is None:
                sys.exit(f"no checks for {g['block']} tap {g['tap']}")
            th[gi] = worst
    out = []
    for b in range(16):
        init = sum(((expected[s] >> b) & 1) << s for s in range(16))
        out.append({"name": f"ex{b}", "inputs": [f"sel[{i}]" for i in range(4)], "init": init,
                    "drives": {"controller": f"ex[{b}]"}})
    for gi, g in enumerate(groups):
        t = th[gi]
        init = 0 if t is None else sum(1 << q for q in range(15) if bounds[q] <= t)
        name = g["block"].split(".")[-1] + f"_tap{g['tap']}"
        # The block's own level where it has a path ring (the selector's
        # `levels`), else the die's
        ring = ring_of.get(g["block"])
        inputs = ([f"levels[{4 * ring + i}]" for i in range(4)] if ring is not None
                  else [f"level[{i}]" for i in range(4)])
        out.append({"name": name, "inputs": inputs, "init": init,
                    "drives": {"product": g["nets"]}})
        if t is not None:
            first = next((q for q in range(15) if bounds[q] <= t), None)
            print(f"{g['block']:24} tap {g['tap']}: safe while R <= {t:.3f}"
                  + (f", set at level <= {max(q for q in range(15) if bounds[q] <= t)}"
                     if first is not None else ", never set"))
    Path(a.out).write_text(json.dumps(out, indent=1))


# The checks SKALP reports but no matched delay's length changes
# (`ncl_bundle::is_report_only`): an in-block register hold, a latch race and a
# pulse's return. Counted, a register hold (data 2.6 ns against 2.9 ns) kept
# every tap of a block clear at any measured ratio.
REPORT_ONLY = {"register hold", "latch race", "pulse return"}


def patch(a):
    tables = {f"ring_ctl.table.{t['name']}": t for t in json.loads(Path(a.tables).read_text())}
    d = json.loads(Path(a.netlist).read_text())
    done = 0
    for c in d["cells"]:
        t = tables.get(c["path"])
        if t is None:
            continue
        n = len(t["inputs"])
        c["lut_init"] = sum(((t["init"] >> (i % (1 << n))) & 1) << i for i in range(16))
        done += 1
    if done != len(tables):
        sys.exit(f"found {done} of the {len(tables)} tables in {a.netlist}")
    Path(a.out).parent.mkdir(parents=True, exist_ok=True)
    Path(a.out).write_text(json.dumps(d))
    print(f"wrote {a.out}: {done} tables")


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)
    s = sub.add_parser("select")
    s.add_argument("--paths", required=True)
    s.add_argument("--netlist", required=True)
    s.add_argument("--out", required=True)
    s.add_argument("--avoid", nargs="*", default=[])
    s.add_argument("--min-cells", type=int, default=1)
    s.add_argument("--chains", type=int, default=4)
    s.add_argument("--in-place", action="store_true",
                   help="ring --chains blocks' own go delays in place (self-timed blocks) instead of "
                        "copying chain samples")
    s.add_argument("--chain-stages", type=int, default=24)
    s.add_argument("--dwell", type=int, default=13)
    s.add_argument("--prescale", type=int, default=4,
                   help="log2 of the divider before each ring is counted (a ring divided by it must "
                        "stay slower than half the clock)")
    s.add_argument("--low", type=float, default=0.8)
    s.add_argument("--step", type=float, default=1.03)
    s.add_argument("--report", type=int, default=0, metavar="CLOCKS",
                   help="the selector sends a report line, CLOCKS a bit (gen_tap_selector.py)")
    s = sub.add_parser("periods")
    s.add_argument("--skalp", default="skalp")
    s.add_argument("--build", required=True)
    s.add_argument("--manifest", required=True)
    s.add_argument("--clock", required=True)
    s.add_argument("--clk-ns", type=float, required=True)
    s.add_argument("--duration", required=True)
    s.add_argument("--corner", default="calibrated")
    s.add_argument("--extra", nargs=argparse.REMAINDER, default=[])
    s.add_argument("--out", required=True)
    s = sub.add_parser("tables")
    s.add_argument("--sel", required=True)
    s.add_argument("--manifest")
    s.add_argument("--periods")
    s.add_argument("--timing")
    s.add_argument("--clk-ns", type=float)
    s.add_argument("--margin", type=float, default=0.15)
    s.add_argument("--corner", default="calibrated")
    s.add_argument("--out", required=True)
    s = sub.add_parser("patch")
    s.add_argument("--netlist", required=True)
    s.add_argument("--tables", required=True)
    s.add_argument("--out", required=True)
    a = ap.parse_args()
    if a.cmd == "tables" and a.periods and not (a.timing and a.clk_ns):
        ap.error("tables --periods needs --timing and --clk-ns")
    {"select": select, "periods": periods, "tables": tables, "patch": patch}[a.cmd](a)


if __name__ == "__main__":
    main()
