#!/usr/bin/env python3
"""Find the largest skew a placed and routed async design still runs at.

`skalp sim DIR --skew F` slows every delay by F except those of the
bundled-data blocks' matched delays and step control, which it speeds up by
F. This script bisects F between 1 and --max: a run passes when it reaches
the --until condition, the timed simulation reports no setup or hold
violation, and none of the --clean signals ever changes from its power-up
value (an error counter, say).

  sweep.py BUILD_DIR --until chk_steps=200 --clean errs \
      --corner fast --clock clk=8ns --set run=1 -d 200us

Arguments the script does not know are passed on to `skalp sim`.
"""

import argparse
import re
import subprocess
import sys


def run(args, rest, factor):
    cmd = [args.skalp, "sim", args.dir, "--skew", f"{factor:.4f}", "--until", args.until]
    for name in args.clean:
        cmd += ["--watch", name]
    cmd += rest
    out = subprocess.run(cmd, capture_output=True, text=True)
    text = out.stdout + out.stderr
    if out.returncode != 0:
        sys.exit(f"skalp sim failed at skew {factor}:\n{text}")
    reached = re.search(r"^Stopped: ", text, re.M) is not None
    clean_timing = "no setup or hold violations" in text
    violations = re.search(r"Timing: \S+ (\d+) violations", text)
    changed = []
    for name in args.clean:
        m = re.search(r"^" + re.escape(name) + r" \((\d+) changes\)", text, re.M)
        if m is None or int(m.group(1)) != 0:
            changed.append(name)
    ok = reached and clean_timing and not changed
    why = []
    if not reached:
        why.append("did not reach " + args.until)
    if violations:
        why.append(violations.group(1) + " violations")
    if changed:
        why.append("changed: " + ", ".join(changed))
    return ok, "; ".join(why), text


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("dir", help="place-and-route build directory")
    p.add_argument("--until", required=True, help="NET=VALUE a passing run reaches")
    p.add_argument("--clean", action="append", default=[], help="a signal that must never change")
    p.add_argument("--max", type=float, default=3.0, help="largest skew tried (default 3)")
    p.add_argument("--step", type=float, default=0.01, help="resolution of the answer (default 0.01)")
    p.add_argument("--skalp", default="skalp", help="the skalp binary")
    p.add_argument("--log", help="write the output of the first failing run here")
    args, rest = p.parse_known_args()

    ok, why, _ = run(args, rest, 1.0)
    if not ok:
        sys.exit(f"the design fails with no skew ({why}): fix that first")
    print("skew 1.0000: pass", flush=True)
    good, bad = 1.0, None
    ok, why, text = run(args, rest, args.max)
    print(f"skew {args.max:.4f}: {'pass' if ok else 'fail (' + why + ')'}", flush=True)
    if ok:
        print(f"Passes at the largest skew tried, {args.max}")
        return
    bad, bad_text = args.max, text
    while bad - good > args.step:
        mid = (good + bad) / 2
        ok, why, text = run(args, rest, mid)
        print(f"skew {mid:.4f}: {'pass' if ok else 'fail (' + why + ')'}", flush=True)
        if ok:
            good = mid
        else:
            bad, bad_text = mid, text
    print(f"Largest passing skew: {good:.3f} (fails at {bad:.3f})")
    if args.log:
        with open(args.log, "w") as f:
            f.write(bad_text)


if __name__ == "__main__":
    main()
