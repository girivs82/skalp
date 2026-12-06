#!/usr/bin/env python3
"""Check that a path-ring build kept the design's routes and sites.

  python3 check_routes.py --design DESIGN_BUILD --rings RING_BUILD --manifest rings.json \\
      --paths paths.json

DESIGN_BUILD and RING_BUILD are place-and-route directories (each with placement.json and
design_routes.json), rings.json what `skalp path-rings --manifest` wrote and paths.json the
paths it was given. For each ring it reports how many of its cells kept their site and how many of
the nets between them were routed on the design's own switches (every switch of the ring's net is
one of the design's net), and lists the rest.
"""
import argparse
import json
from pathlib import Path


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--design", required=True)
    ap.add_argument("--rings", required=True)
    ap.add_argument("--manifest", required=True)
    ap.add_argument("--paths", required=True)
    a = ap.parse_args()

    def load(build):
        b = Path(build)
        placement = dict((p, (l["tile_x"], l["tile_y"], l["bel_index"]))
                         for p, l in json.loads((b / "placement.json").read_text()))
        routes = {n["net"]: {(s["from"], s["to"]) for s in n["switches"]}
                  for n in json.loads((b / "design_routes.json").read_text())["nets"]}
        return placement, routes

    dp, dr = load(a.design)
    rp, rr = load(a.rings)
    gates = json.loads((Path(a.rings) / "design_routed.json").read_text())
    out_net = {c["path"]: [gates["nets"][o]["name"] for o in c["outputs"]] for c in gates["cells"]}
    paths = {}
    for p in json.loads(Path(a.paths).read_text()):
        paths.setdefault((f"{p['block']} [{p['times']}] {p['delay']}", p["start_net"]), []).append(p)
    total_cells = kept_cells = total_nets = kept_nets = 0
    for ring in json.loads(Path(a.manifest).read_text())["rings"]:
        # the path of that name whose cells the ring build has
        path = next(p for p in paths[(ring["name"], ring["tap_net"])]
                    if len(p["hops"]) == ring["hops"] and all(h[0] in out_net for h in p["hops"]))
        cells = [h[0] for h in path["hops"]]
        moved = [c for c in cells if rp.get(c) != dp.get(c)]
        # the nets from one hop to the next (the first is driven by the closing gate, the last
        # also feeds it: both have a new branch)
        nets = [out_net[h[0]][h[3]] for h in path["hops"][:-1]]
        # a net on a dedicated wire (a carry) has no switches in either build
        off = [n for n in nets if not rr.get(n, set()) <= dr.get(n, set())
               or (n in dr and n not in rr)]
        total_cells += len(cells)
        kept_cells += len(cells) - len(moved)
        total_nets += len(nets)
        kept_nets += len(nets) - len(off)
        print(f"ring {ring['index']:2d}: {len(cells) - len(moved)}/{len(cells)} cells on their sites, "
              f"{len(nets) - len(off)}/{len(nets)} nets on the design's switches  {ring['name']}")
        for c in moved:
            print(f"    moved: {c} {dp.get(c)} -> {rp.get(c)}")
        for n in off:
            extra = len(rr.get(n, set()) - dr.get(n, set()))
            print(f"    rerouted: {n} ({extra} of {len(rr.get(n, set()))} switches not the design's)")
    print(f"all: {kept_cells}/{total_cells} cells, {kept_nets}/{total_nets} nets kept")


if __name__ == "__main__":
    main()
