#!/usr/bin/env python3
"""Collect the netIDs actually born in the native corpora of the spawner leaves (read-only).

Writes .lake/registry/spawn-sets.json: {leaf: {"netIDs": [...], "corpus": path, "corpusSha256": ...}}.
build_registry.py uses these sets for the M1 flag (m1.json npcs.fromLeafSpawnTables). The corpus path is
the one the leaf's RELEASE.json binds (positive.corpus), so the set is the released evidence, nothing else.
"""
import hashlib, json, re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LAKE = ROOT / ".lake"


def births(o, out):
    if isinstance(o, dict):
        for k, v in o.items():
            if k == "births" and isinstance(v, list):
                for b in v:
                    if isinstance(b, dict) and "netID" in b:
                        out.add(int(b["netID"]))
            else:
                births(v, out)
    elif isinstance(o, list):
        for x in o:
            births(x, out)


def main():
    res = {}
    for slug in ("underground-spawn", "surface-night-spawn"):
        rel = json.loads((LAKE / f"original-{slug}" / "RELEASE.json").read_text())
        cp = ROOT / rel["positive"]["corpus"]
        data = cp.read_bytes()
        sha = hashlib.sha256(data).hexdigest()
        ids = set()
        births(json.loads(data), ids)
        res[slug] = {"netIDs": sorted(ids), "corpus": str(cp.relative_to(ROOT)), "corpusSha256": sha,
                     "bindsRelease": sha == rel["positive"].get("corpusSha256")}
    nb = LAKE / "original-forest-night-spawn" / "newborns.json"
    if nb.exists():
        res["forest-night-spawn"] = {"netIDs": sorted(int(k) for k in json.loads(nb.read_text())),
                                     "corpus": str(nb.relative_to(ROOT)),
                                     "corpusSha256": hashlib.sha256(nb.read_bytes()).hexdigest(), "bindsRelease": None}
    out = LAKE / "registry" / "spawn-sets.json"
    out.write_text(json.dumps(res, indent=1) + "\n")
    for k, v in res.items():
        print(k, len(v["netIDs"]), "bindsRelease", v["bindsRelease"])


if __name__ == "__main__":
    main()
