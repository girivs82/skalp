#!/usr/bin/env python3
"""Generate the power-up tap selector of a design with replica rings.

  python3 gen_tap_selector.py --config selector.json --out DIR

writes `tap_selector.sk`. Synthesize it (`skalp synth tap_selector.sk -d <device> -o sel`), then
give its `design_gates.json` to `skalp path-rings --replicas --controller`, which joins its ports
to the design: `clk` to the design's clock net, `ring_osc` / `ring_en` to the replica rings and
`done` to the net held until the taps are set. See README.md ("Choosing taps at power-up").

selector.json:

  {"dwell": 13,                                  log2 clocks per ring turn
   "prescale": 4,                                optional: log2 of the ring's divider
   "rings": ["path" | "chain", ...],             each ring's kind, in ring (enable bit) order
   "low": 0.8, "step": 1.03,                     the ratio levels (below)
   "report": 75,                                 optional: clocks a bit of a report line
   "por": 12}                                    optional: log2 clocks waited at power-up

Nothing in the selector depends on the design's timing: the numbers that do are look-up tables
that `path-rings --tables` adds beside it, so a second build changes only their truth tables
and keeps every cell and route of the first (`tap_rom.py`). The tables:

- `ex[0..15]`, from `sel[0..3]`: the count ring `sel` gives in a turn if the part runs exactly at
  the model (0: leave the ring out of the decision);
- each tap net (or group of them), from `level[0..3]`: set at the levels where the tap is safe.

The selector, after 2^por clocks at power-up, runs each ring for 2^dwell clocks (one at a time),
counts its oscillation divided by 2^prescale from 256 clocks into its turn, and computes the ring's
period on this part against the model, as ex / count (16.16). It runs the chain rings first and
keeps the smallest of their ratios (how much faster the matched delays' own stages are, at best).
It then runs the path rings; each path ring's ratio over that smallest chain ratio gives the
ring's own level on `levels` (4 bits a ring), and the largest path ratio (how much slower than
the model the design's paths are, at worst) over the same chain ratio is the die's ratio R. A
level is the number of the boundaries low * step^k (k = 0 .. 14) below its ratio; the die's is
`level`, which a chain ring's (and a ring left out's, or one whose own ratio is implausible)
entry of `levels` also gives. Then `done` rises. The rings are worked through one at a time, so
only the levels are kept, not every ring's ratio. A tap group's table reads its block's ring's
level where it has one: a block whose ring alone reads slow on a part (a short ring, where the
ring's own closing gate and wiring dominate) then keeps its own taps clear without holding back
the others. A ring that does not run, or an R outside 1/4 .. 4, gives level 15 everywhere, at
which every table leaves its tap clear (the safe length); `level` is 15 until the selector is done.

With "report", the selector first sends one line on `report_tx` (8N1, idle high, that many clocks
a bit) before `done` rises: `TS LV=l R=rrrrrrrr SP=pppppppp SC=cccccccc L=ll.. C=c0 c1 ...` (hex: the
level, R and the two ratios in 16.16, `L=` each ring's level from the last ring down to ring 0,
then each ring's count), so a board shows what the selector
measured. `path-rings --gate-net report_tx=<serial line>` ANDs it into an idle-high line of the
design's own; "por" can make the wait at power-up outlast a line the design sends then.
"""
import argparse
import json
from pathlib import Path

SETTLE = 256
# clocks into a ring's turn before `ring_on` rises: the block of a delay rung in place has stopped
# (its enable dropped the block's run request) and the step decision that may have caught settled
RING_ON = 64
LEVELS = 15


def boundaries(low, step):
    """The 15 level boundaries, 16.16"""
    return [round(low * step ** k * 65536) for k in range(LEVELS)]


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--config", required=True)
    ap.add_argument("--out", default=".")
    a = ap.parse_args()
    cfg = json.loads(Path(a.config).read_text())
    rings = [r if isinstance(r, str) else r["kind"] for r in cfg["rings"]]
    d = int(cfg.get("dwell", 13))
    # The divided ring is sampled on the clock, so it must stay slower than
    # half the clock (tap_rom.py tables checks each ring's period)
    ps = int(cfg.get("prescale", 4))
    if not 1 <= ps <= 8:
        raise SystemExit("prescale: 1 to 8 (log2 of the ring's divider)")
    report = int(cfg.get("report", 0))
    pb = int(cfg.get("por", 12))
    if not 4 <= pb <= 24:
        raise SystemExit("por: 4 to 24 (log2 clocks)")
    bounds = boundaries(float(cfg.get("low", 0.8)), float(cfg.get("step", 1.03)))
    n = len(rings)
    if not 1 <= n <= 16:
        raise SystemExit("need 1 to 16 rings (the expected counts are a table of sel[0..3])")
    if any(k not in ("path", "chain") for k in rings):
        raise SystemExit("a ring's kind is path or chain")
    if not all(0 < b < 1 << 32 for b in bounds) or bounds != sorted(bounds):
        raise SystemExit("the levels must rise and fit 16.16")

    L = []
    w = L.append
    w("// GENERATED by gen_tap_selector.py: do not edit (see README.md).")
    w("entity TapSelector {")
    w("    in clk: clock")
    w("    in ring_osc: bit")
    w("    // the expected count of ring sel, from a table of sel")
    w("    in ex: bit[16]")
    w("    out sel: bit[4]")
    w(f"    out ring_en: bit[{n}]")
    w("    // a while after a ring's enable rises, until it falls: rings a delay rung in place, whose")
    w("    // enable first stops its block")
    w("    out ring_on: bit")
    w("    out level: bit[4]")
    w("    // each ring's level, from its own ratio against the fastest chain's (4 bits a ring;")
    w("    // a chain ring, or a ring left out, has the die's level)")
    w(f"    out levels: bit[{4 * n}]")
    w("    out done: bit")
    if report:
        w("    out report_tx: bit")
    w("}\n")
    if report:
        w("fn hexc(n: bit[4]) -> bit[8] {")
        w("    return if n < 10 { {4'h3, n} } else { 8'h37 + {4'h0, n} }")
        w("}\n")
    w("impl TapSelector {")
    w("    // 0 power-up wait, 1 a ring's turn, 2 its ratio, 3 and 4 a ratio against the fastest chain")
    w("    // (a path ring's, then the die's), 5 its level, 6 kept, 7 next ring, 8 the levels settled,")
    w("    // 9 the report, 10 done")
    w("    signal st: bit[4] = 0")
    w(f"    signal por: bit[{pb}] = 0")
    w("    signal sl: bit[4] = 0")
    w("    // the sweep: 0 the chain rings (the fastest chain first), 1 the path rings")
    w("    signal ph: bit = 0")
    w(f"    signal dw: bit[{d}] = 0")
    w("    signal cnt: bit[16] = 0")
    w(f"    signal en: bit[{n}] = 0")
    w("    signal bad: bit = 0")
    w("    // largest path ratio, smallest chain ratio (16.16), the ratio being levelled")
    w("    signal sp: bit[32] = 0\n    signal sc: bit[32] = 32'hFFFFFFFF\n    signal rr: bit[32] = 0")
    w("    // this path ring's ratio; gl: levelling the die's ratio (sp) rather than q")
    w("    signal q: bit[32] = 0\n    signal gl: bit = 0")
    w("    signal ix: bit[4] = 0\n    signal lvt: bit[4] = 0\n    signal rbad: bit = 0")
    for k, kind in enumerate(rings):
        if kind == "path":
            w(f"    signal l{k}: bit[4] = 4'hF\n    signal rb{k}: bit = 0")
    w("    signal num: bit[32]")
    w("    num = if gl == 1 { sp } else { q }")
    w("    signal lv: bit[4] = 4'hF")
    w("    signal dn: bit = 0")
    w("    // the expected count, a clock after the table: the table sits by the design, away from here,")
    w("    // and sel holds for a whole turn")
    w("    signal exr: bit[16] = 0\n    signal exz: bit = 1")
    w(f"    // the enabled ring, divided by {1 << ps} where it runs")
    w(f"    signal pre: bit[{ps}] = 0")
    w(f"    on(ring_osc.rise) {{\n        pre = pre + {ps}'h1\n    }}")
    w("    #[cdc]\n    signal os1: bit = 0\n    signal os2: bit = 0\n    signal os3: bit = 0")
    w("    // the divider: 48-bit dividend, 32-bit divisor, one quotient bit a clock")
    w("    signal dvn: bit[48] = 0\n    signal dvr: bit[33] = 0\n    signal dvq: bit[48] = 0")
    w("    signal dvd: bit[32] = 0\n    signal dvi: bit[6] = 0")
    w("    signal dvt: bit[33]\n    dvt = {dvr[31:0], dvn[47]}")
    w("    signal dvge: bit\n    dvge = dvt >= {1'b0, dvd}")
    w("    // this ring's kind (1: a chain), and whether this sweep measures it")
    w("    signal chain: bit")
    w("    chain = match sl {")
    for k, kind in enumerate(rings):
        if kind == "chain":
            w(f"        {k} => 1,")
    w("        _ => 0\n    }")
    w("    signal mine: bit\n    mine = chain != ph")
    w("    // the level boundaries")
    w("    signal bnd: bit[32]")
    w("    bnd = match ix {")
    for k, b in enumerate(bounds):
        w(f"        {k} => 32'h{b:08x},")
    w("        _ => 32'hFFFFFFFF\n    }")
    w("    ring_en = en\n    sel = sl\n    level = lv\n    done = dn")
    # ring_on from a register: an in-place ring keeps every pulse it is
    # given, so a glitch of a compare here (dw counting past a power of two)
    # would set a second pulse running round the delay for the rest of the turn
    w("    signal ron: bit = 0")
    w("    ring_on = ron")
    w("    levels = {" + ", ".join(f"l{k}" if rings[k] == "path" else "lv" for k in range(n - 1, -1, -1)) + "}")
    msg = []
    if report:
        for k in range(n):
            w(f"    signal c{k}: bit[16] = 0")

        def text(t):
            msg.extend(("lit", ord(ch)) for ch in t)

        def hexf(sig, nibbles):
            msg.extend(("hex", f"{sig}[{4 * i + 3}:{4 * i}]") for i in range(nibbles - 1, -1, -1))
        text("TS LV=")
        hexf("lv", 1)
        text(" R=")
        hexf("rr", 8)
        text(" SP=")
        hexf("sp", 8)
        text(" SC=")
        hexf("sc", 8)
        text(" L=")
        for k in range(n - 1, -1, -1):
            hexf(f"l{k}" if rings[k] == "path" else "lv", 1)
        text(" C=")
        for k in range(n):
            hexf(f"c{k}", 4)
            if k < n - 1:
                text(" ")
        text("\r\n")
        if len(msg) > 255:
            raise SystemExit("the report line is too long")
        w("    // the report line: the character, two register stages from its index")
        w("    signal rci: bit[8] = 0\n    signal rbaud: bit[8] = 0\n    signal rbit: bit[4] = 0")
        w("    signal rsh: bit[10] = 1023\n    signal rtx: bit = 1\n    signal rch: bit[8] = 32")
        # The index picks a nibble or a literal; one hexc after a register
        # (a hexc in each arm was a compare and an add per character, and a
        # path too long for the clock)
        w("    signal rnib: bit[4] = 0\n    signal rlit: bit[8] = 32\n    signal risl: bit = 1")
        w("    report_tx = rtx")
        w("    on(clk.rise) {")
        w("        rnib = match rci {")
        for i, (kind, v) in enumerate(msg):
            if kind == "hex":
                w(f"            {i} => {v},")
        w("            _ => 4'h0\n        }")
        w("        rlit = match rci {")
        for i, (kind, v) in enumerate(msg):
            if kind == "lit":
                w(f"            {i} => 8'h{v:02X},")
        w("            _ => 8'h20\n        }")
        w("        risl = match rci {")
        for i, (kind, v) in enumerate(msg):
            if kind == "lit":
                w(f"            {i} => 1,")
        w("            _ => 0\n        }")
        w("        rch = if risl == 1 { rlit } else { hexc(rnib) }")
        w("    }")
    w("    on(clk.rise) {")
    w(f"        ron = st == 1 && en != 0 && dw >= {d}'h{RING_ON:x}")
    w(f"        os1 = pre[{ps - 1}]\n        os2 = os1\n        os3 = os2")
    w("        exr = ex\n        exz = ex == 0")
    w("        if dvi != 0 {")
    w("            if dvge == 1 {\n                dvr = dvt - {1'b0, dvd}\n                dvq = {dvq[46:0], 1'b1}")
    w("            } else {\n                dvr = dvt\n                dvq = {dvq[46:0], 1'b0}\n            }")
    w("            dvn = {dvn[46:0], 1'b0}\n            dvi = dvi - 6'h1")
    w("        }")
    w("        if st == 0 {")
    w(f"            por = por + {pb}'h1")
    w(f"            if por == {pb}'h{(1 << pb) - 1:x} {{\n                st = 1\n            }}")
    w("        }")
    w("        // a ring's turn, when this sweep measures its kind")
    w("        if st == 1 {")
    w("            if mine == 0 {")
    w("                st = 7")
    w("            } else {")
    w(f"                dw = dw + {d}'h1")
    w("                en = {" + ", ".join(f"sl == {k}" for k in range(n - 1, -1, -1)) + "}")
    w(f"                if dw >= {d}'h{SETTLE:x} && os2 == 1 && os3 == 0 {{\n                    cnt = cnt + 16'h1\n                }}")
    w(f"                if dw == {d}'h{(1 << d) - 1:x} {{")
    w(f"                    en = {n}'h0")
    w("                    if exz == 1 {")
    w("                        st = 2")
    w("                    } else {")
    w("                        if cnt == 0 {\n                            bad = 1\n                        }")
    w("                        dvn = {16'h0000, exr, 16'h0000}\n                        dvd = {16'h0000, cnt}")
    w("                        dvr = 0\n                        dvq = 0\n                        dvi = 6'h30\n                        st = 2")
    w("                    }")
    w("                }")
    w("            }")
    w("        }")
    w("        // its ratio: a chain's goes into sc, a path's into sp and then gets its own level")
    w("        if st == 2 && dvi == 0 {")
    if report:
        for k in range(n):
            w(f"            if sl == {k} {{\n                c{k} = cnt\n            }}")
    w("            q = 0")
    w("            if exz == 0 && cnt != 0 {")
    w("                if chain == 1 {\n                    if dvq[31:0] < sc {\n                        sc = dvq[31:0]\n                    }")
    w("                } else {\n                    q = dvq[31:0]\n                    if dvq[31:0] > sp {\n                        sp = dvq[31:0]\n                    }\n                }")
    w("            }")
    w("            cnt = 0")
    w("            dw = 0")
    w("            st = if chain == 1 { 4'h7 } else { 4'h3 }")
    w("        }")
    w("        // the ratio against the fastest chain: this path ring's, or the die's (sp)")
    w("        if st == 3 {")
    w("            dvn = {num, 16'h0000}\n            dvd = sc\n            dvr = 0\n            dvq = 0")
    w("            dvi = 6'h30\n            st = 4")
    w("        }")
    w("        if st == 4 && dvi == 0 {")
    w("            rr = dvq[31:0]")
    w("            // implausible: no ring of a kind (or this ring left out), or a ratio outside 1/4 .. 4")
    w("            rbad = 0")
    w("            if num == 0 || sc == 32'hFFFFFFFF || dvq[47:32] != 0 || dvq[31:0] < 32'h00004000 || dvq[31:0] > 32'h00040000 {")
    w("                rbad = 1")
    w("                if gl == 1 {\n                    bad = 1\n                }")
    w("            }")
    w("            ix = 0\n            lvt = 0\n            st = 5")
    w("        }")
    w("        // the level: how many boundaries lie below the ratio, one boundary a clock")
    w("        if st == 5 {")
    w(f"            if ix == {LEVELS} {{")
    w("                st = 6")
    w("            } else {")
    w("                if rr > bnd {\n                    lvt = ix + 4'h1\n                }")
    w("                ix = ix + 4'h1")
    w("            }")
    w("        }")
    w("        // keep it: the die's level, or this path ring's (whether its own ratio was plausible)")
    w("        if st == 6 {")
    w("            if gl == 1 {")
    w("                lv = if bad == 1 { 4'hF } else { lvt }")
    w("                st = 8")
    w("            } else {")
    for k, kind in enumerate(rings):
        if kind == "path":
            w(f"                if sl == {k} {{\n                    l{k} = lvt\n                    rb{k} = rbad\n                }}")
    w("                st = 7")
    w("            }")
    w("        }")
    w("        // the next ring; after the last, the next sweep, or the die's ratio")
    w("        if st == 7 {")
    w(f"            if sl == {n - 1} {{")
    w("                sl = 0")
    w("                if ph == 0 {\n                    ph = 1\n                    st = 1\n                } else {\n                    gl = 1\n                    st = 3\n                }")
    w("            } else {\n                sl = sl + 4'h1\n                st = 1\n            }")
    w("        }")
    w("        // a ring whose own ratio was implausible takes the die's level; a bad ring, every level 15")
    w("        if st == 8 {")
    for k, kind in enumerate(rings):
        if kind == "path":
            w(f"            if bad == 1 {{\n                l{k} = 4'hF\n            }} else {{\n                if rb{k} == 1 {{\n                    l{k} = lv\n                }}\n            }}")
    w("            st = 9")
    w("        }")
    if report:
        if report > 256:
            raise SystemExit("report: at most 256 clocks a bit")
        w("        // the report line, then done")
        w("        if st == 9 {")
        w("            if rbaud == 0 {")
        w("                if rbit == 0 {")
        w("                    rsh = {1'b1, rch, 1'b0}\n                    rtx = 0\n                    rbit = 1")
        w("                } else {")
        w("                    if rbit == 10 {")
        w("                        rbit = 0\n                        rtx = 1")
        w(f"                        if rci == {len(msg) - 1} {{\n                            st = 10\n                        }}")
        w("                        rci = rci + 8'h1")
        w("                    } else {")
        w("                        rtx = rsh[rbit]\n                        rbit = rbit + 4'h1")
        w("                    }")
        w("                }")
        w("            }")
        w(f"            rbaud = if rbaud == {report - 1} {{ 8'h0 }} else {{ rbaud + 8'h1 }}")
        w("        }")
        w("        if st == 10 {\n            dn = 1\n        }")
    else:
        w("        if st == 9 {\n            dn = 1\n        }")
    w("    }")
    w("}")
    out = Path(a.out)
    out.mkdir(parents=True, exist_ok=True)
    (out / "tap_selector.sk").write_text("\n".join(L) + "\n")
    print(f"wrote {out / 'tap_selector.sk'}: {n} rings, "
          f"{((1 << pb) + n * ((1 << d) + 54) + (rings.count('path') + 1) * (LEVELS + 55) + len(msg) * 10 * report)} clocks to done")


if __name__ == "__main__":
    main()
