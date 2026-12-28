#!/usr/bin/env python3
"""Export vanilla 1.4.5.8 ID tables / method inventories into .lake/registry/captures via leafkit.

The probe source lives in scripts/registry/exporter/ (Probe.cs + leaf.json). This script stages it into
.lake/registry/, runs `leafkit capture` on arm64 and x86_64 (private APFS clone of the read-only Steam
install, sandboxed Mono, en-US), checks that both corpora are byte-identical and pins the result in
.lake/registry/export.json. build_registry.py reads the pinned corpus.

Usage: scripts/registry/export_tables.py [--arch arm64|x86_64|both]
"""
import argparse, hashlib, json, shutil, subprocess, sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REG = ROOT / ".lake" / "registry"
SRC = Path(__file__).resolve().parent / "exporter"
LK = ROOT / ".lake" / "leafkit" / "leafkit"


def sha(p):
    return hashlib.sha256(Path(p).read_bytes()).hexdigest()


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--arch", default="both", choices=["arm64", "x86_64", "both"])
    a = ap.parse_args()
    REG.mkdir(parents=True, exist_ok=True)
    for f in ("Probe.cs", "leaf.json"):
        shutil.copyfile(SRC / f, REG / f)
    before = set(p.name for p in (REG / "captures").glob("tables-*")) if (REG / "captures").exists() else set()
    r = subprocess.run([str(LK), "capture", str(REG), "tables", "--arch", a.arch], cwd=ROOT)
    if r.returncode:
        sys.exit(f"leafkit capture failed ({r.returncode})")
    new = sorted(p for p in (REG / "captures").glob("tables-*") if p.name not in before)
    if not new:
        sys.exit("no new capture directory")
    corp = {p.name.split("-")[1]: p / "corpus.ndjson" for p in new}
    shas = {k: sha(v) for k, v in corp.items()}
    if len(set(shas.values())) != 1:
        sys.exit(f"corpora differ between architectures: {shas}")
    pin = {
        "corpus": str(next(iter(corp.values())).relative_to(ROOT)),
        "corpusSha256": next(iter(shas.values())),
        "captures": {k: str(v.parent.relative_to(ROOT)) for k, v in corp.items()},
        "archIdentical": len(corp) > 1,
        "probeSha256": sha(SRC / "Probe.cs"),
    }
    (REG / "export.json").write_text(json.dumps(pin, indent=1) + "\n")
    print(json.dumps(pin, indent=1))


if __name__ == "__main__":
    main()
