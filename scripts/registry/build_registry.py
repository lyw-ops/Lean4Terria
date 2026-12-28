#!/usr/bin/env python3
"""Build the whole-game registry for Lean4Terria and the one-page .lake/root-brain/STATUS.md.

Inputs (all read-only):
  .lake/registry/export.json -> pinned vanilla export corpus (scripts/registry/export_tables.py)
  .lake/original-world-gen-plan/PASSES.md                     world-gen pass list
  .lake/original-*/{RELEASE.json,root-review/REVIEW.md,...}   leaf evidence
  .lake/registry/leaf-coverage.auto.json + scripts/registry/leaf-coverage.json (manual, wins)
  scripts/registry/m1.json, scripts/registry/accepted.json
  .lake/root-brain/ASSIGNMENTS.md                             active modules
  Main.lean / Lean4Terria.lean + import closure               wired check (text scan only, no Lake)

Outputs:
  .lake/registry/registry.json   entries + families + leaves + meta
  .lake/registry/entries.tsv     one row per entry
  .lake/registry/families.tsv    one row per family
  .lake/root-brain/STATUS.md     one-page summary

Status ladder: none < data < transcribed < verified < wired < accepted; "unknown" when evidence exists but
cannot be classified. Nothing is guessed: an entry only rises above `data` when a leaf's coverage lists it.
"""
import argparse, json, re, sys
from collections import Counter, defaultdict
from datetime import datetime
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LAKE = ROOT / ".lake"
REG = LAKE / "registry"
CFG = Path(__file__).resolve().parent
LEVELS = ["none", "data", "transcribed", "verified", "wired", "accepted"]
LV = {k: i for i, k in enumerate(LEVELS)}
SHARED_ROOTS = ["Main.lean", "Lean4Terria.lean"]
NOTES_DEFAULT = ""  # Historical side-session notes are optional. Supply --notes to include them.


def rel(p):
    try:
        return str(Path(p).resolve().relative_to(ROOT))
    except ValueError:
        return str(p)


def norm(s):
    return re.sub(r"[^a-z0-9]", "", s.lower())


def read(p, limit=None):
    try:
        t = Path(p).read_text(errors="replace")
        return t if limit is None else t[:limit]
    except OSError:
        return ""


# ------------------------------------------------------------------ export
def load_export():
    pin = json.loads((REG / "export.json").read_text())
    recs = [json.loads(l) for l in open(ROOT / pin["corpus"])]
    ex = {"pin": pin, "npc": {}, "proj": {}, "item": {}, "methods": {}, "calls": {}, "dispatch": {}, "genpass": {}, "counts": {}}
    for r in recs:
        k, o = r["in"]["kind"], r.get("out")
        if r.get("throws") and k in ("item", "proj"):
            ex.setdefault("throws", {})[(k, r["in"]["id"])] = r["throws"]
        if o is None or "throws" in o:
            continue
        if k == "counts":
            ex["counts"] = o
        elif k == "npc":
            if o.get("netID") == r["in"]["id"]:      # negative ids that do not round-trip are not real netIDs
                ex["npc"][r["in"]["id"]] = o
        elif k in ("proj", "item"):
            ex[k][r["in"]["id"]] = o
        elif k == "methods" and not o.get("missing"):
            ex["methods"][r["in"]["type"]] = o["methods"]
        elif k == "subclasses":
            ex["genpass"] = o
            for t, ms in o.items():
                ex["methods"].setdefault(t, ms)
        elif k == "calls" and not o.get("missing"):
            ex["calls"][(r["in"]["type"], r["in"]["method"])] = o["overloads"]
        elif k == "aidispatch":
            ex["dispatch"][r["in"]["type"]] = o
    return ex


def short_type(t):
    return t.replace("Terraria.", "")


def method_index(ex):
    """name -> stats (first/largest overload) per (shortType, name)."""
    idx = {}
    for t, ms in ex["methods"].items():
        st = short_type(t)
        for m in ms:
            key = (st, m["name"])
            cur = idx.get(key)
            if cur is None or m.get("ilBytes", 0) > cur.get("ilBytes", 0):
                idx[key] = dict(m, overloads=(cur or {}).get("overloads", 0) + 1, type=st)
            else:
                cur["overloads"] = cur.get("overloads", 1) + 1
    return idx


# ------------------------------------------------------------------ passes
def load_passes():
    rows = []
    for line in read(LAKE / "original-world-gen-plan" / "PASSES.md").splitlines():
        m = re.match(r"\|\s*(\d+)\s*\|\s*(\w+)\s*\|\s*([^|]+?)\s*\|\s*([\d.e+-]+)\s*\|\s*`([^`]+)`\s*\((\d+)\)\s*\|\s*(\d+)\s*\|\s*(.*?)\s*\|\s*$", line)
        if m:
            rows.append({"index": int(m[1]), "passType": m[2], "name": m[3], "weight": m[4], "method": m[5],
                         "token": int(m[6]), "ilLines": int(m[7]),
                         "callees": [c.strip() for c in m[8].replace("…", "").split(",") if c.strip()]})
    return rows


# ------------------------------------------------------------------ Lean wiring scan
def lean_path(mod):
    return ROOT / (mod.replace(".", "/") + ".lean")


def imports_of(path):
    out = []
    for line in read(path).splitlines():
        m = re.match(r"\s*import\s+(\S+)", line)
        if m:
            out.append(m[1])
    return out


def shared_closure():
    seen, stack = {}, []
    for r in SHARED_ROOTS:
        stack.append((r[:-5], ROOT / r))
    while stack:
        mod, p = stack.pop()
        if mod in seen or not p.exists():
            continue
        seen[mod] = p
        for i in imports_of(p):
            if i.startswith("Lean4Terria."):
                stack.append((i, lean_path(i)))
    return seen


def wired_status(module, closure, texts):
    """True: in the shared import closure AND another closure file (not the module or its submodules)
    imports it and names it outside import lines. 'unknown': in closure but no such call site. False otherwise."""
    full = "Lean4Terria." + module
    if full not in closure:
        return False, "not in Main/Lean4Terria import closure"
    shortn = module.split(".")[-1]
    sites = []
    for mod, p in closure.items():
        if mod == full or mod.startswith(full + "."):
            continue
        imps = texts[mod]["imports"]
        if not any(i == full or i.startswith(full + ".") for i in imps):
            continue
        body = texts[mod]["body"]
        if re.search(r"\b" + re.escape(shortn) + r"\b", body):
            sites.append(rel(p))
    if sites:
        return True, "called from " + ", ".join(sorted(sites)[:3]) + (" …" if len(sites) > 3 else "")
    return "unknown", "in import closure, no direct call site found"


# ------------------------------------------------------------------ leaves
VERDICT = re.compile(r"\b(ACCEPT-WITH-NOTES|ACCEPT|REJECT|INCOMPLETE)\b")


def leaf_modules(d):
    names = set()
    rj = d / "RELEASE.json"
    blob = ""
    if rj.exists():
        try:
            j = json.loads(read(rj))
            for k in ("module", "modules", "formal", "formalSource", "formalSources", "formalFiles", "source", "sources", "leaf"):
                if k in j:
                    blob += json.dumps(j[k])
        except json.JSONDecodeError:
            pass
    lj = d / "leaf.json"
    if lj.exists():
        try:
            blob += json.dumps(json.loads(read(lj)).get("formal", []))
        except json.JSONDecodeError:
            pass
    for m in re.findall(r"Original[A-Z][A-Za-z0-9]*(?:[./][A-Z][A-Za-z0-9]*)*", blob):
        m = m.replace("/", ".")
        if lean_path("Lean4Terria." + m).exists():
            names.add(m)
    if not names:     # naming convention fallback: original-foo-bar -> OriginalFooBar (checked against real files)
        want = norm(d.name)
        for p in (ROOT / "Lean4Terria").glob("Original*.lean"):
            if norm(p.stem) == want:
                names.add(p.stem)
    return sorted(names)


def scan_leaves(closure, texts, accepted):
    leaves = {}
    for d in sorted(LAKE.glob("original-*")):
        if not d.is_dir():
            continue
        slug = d.name[len("original-"):]
        L = {"slug": slug, "dir": rel(d), "release": (d / "RELEASE.json").exists()}
        rv = d / "root-review" / "REVIEW.md"
        L["review"] = None
        if rv.exists():
            for line in read(rv, 4000).splitlines()[:12]:
                m = VERDICT.search(line)
                if m:
                    L["review"] = m[1]
                    break
            if L["review"] is None:
                L["review"] = "unknown"
        mods = leaf_modules(d)
        L["modules"] = mods
        wired = []
        for m in mods:
            w, why = wired_status(m, closure, texts)
            wired.append({"module": m, "wired": w, "why": why})
        L["wiring"] = wired
        flags = []
        if mods:
            lvl = "transcribed"
            if L["release"] and L["review"] in ("ACCEPT", "ACCEPT-WITH-NOTES"):
                lvl = "verified"
            wv = [w["wired"] for w in wired]
            if True in wv:
                if lvl == "verified":
                    lvl = "wired"
                else:
                    flags.append("wired-unverified")
            elif "unknown" in wv and lvl == "verified":
                flags.append("wiring-unknown")
            if slug in accepted and lvl == "wired":
                lvl = "accepted"
        elif L["release"]:
            lvl = "unknown"
            flags.append("release-without-module")
        else:
            lvl = "unknown"
            flags.append("no-module-no-release")
        if L["release"] and L["review"] is None:
            flags.append("released-not-root-reviewed")
        if L["review"] == "REJECT":
            flags.append("review-REJECT")
        L["level"], L["flags"] = lvl, flags
        leaves[slug] = L
    return leaves


# ------------------------------------------------------------------ assignments (active modules)
ACTIVE_WORDS = ("已派", "进行中", "新派", "排队", "补", "在跑", "待复核", "待 Root", "暂缓", "WIP", "PAUSED")


def parse_assignments(leaves):
    text = read(LAKE / "root-brain" / "ASSIGNMENTS.md")
    keys = {norm(s): s for s in leaves}
    for s, L in leaves.items():
        for m in L["modules"]:
            keys.setdefault(norm(m.replace("Original", "", 1)), s)
    # single-word names (e.g. "Gnome") only count when the table's module column uses them
    table_names = set()
    for line in text.splitlines():
        cells = [c.strip() for c in line.split("|")]
        if len(cells) > 3 and cells[2]:
            for tok in re.findall(r"[A-Z][A-Za-z0-9]+", cells[2]):
                table_names.add(norm(tok[len("Original"):] if tok.startswith("Original") and len(tok) > 8 else tok))
    last = {}
    for no, line in enumerate(text.splitlines(), 1):
        for tok in re.findall(r"[A-Z][A-Za-z0-9]+", line):
            if tok.startswith("Original") and len(tok) > 8:
                tok = tok[len("Original"):]
            n = norm(tok)
            if n not in keys:
                continue
            if len(re.findall(r"[A-Z]", tok)) < 2 and n not in table_names:
                continue
            last[keys[n]] = (no, line.strip())
    out = {}
    for s, (no, line) in last.items():
        if "REJECT" in line:
            st = "rejected"
        elif "ACCEPT" in line and not any(w in line.replace("已补", "") for w in ("待复核", "补")):
            st = "reviewed"
        elif any(w in line.replace("已补", "") for w in ACTIVE_WORDS) or "RELEASED" in line:
            st = "active"
        else:
            st = "unknown"
        out[s] = {"state": st, "line": no, "text": line[:160]}
    return out


def notes_active(notes_dir, leaves):
    out = {}
    if not notes_dir or not Path(notes_dir).is_dir():
        return out
    keys = {norm(s): s for s in leaves}
    for p in Path(notes_dir).glob("*.md"):
        m = re.match(r"(.+?)-(WIP|PAUSED|stage\d+|handover|status|checkpoint)\b", p.stem)
        if m and norm(m[1]) in keys:
            done = (Path(notes_dir) / f"{m[1]}-RELEASED.md").exists()
            out.setdefault(keys[norm(m[1])], []).append({"note": p.name, "superseded": done})
    return out


# ------------------------------------------------------------------ coverage
def load_coverage():
    cov = {}
    for p in (REG / "leaf-coverage.auto.json", CFG / "leaf-coverage.json"):
        if p.exists():
            j = json.loads(p.read_text())
            for slug, c in j.items():
                if slug.startswith("_"):
                    continue
                cur = cov.setdefault(slug, {})
                for k, v in c.items():
                    cur[k] = v    # manual file wins field-by-field
                cur.setdefault("_from", []).append(rel(p))
    return cov


def parse_method_ref(s):
    s = s.strip().replace("Terraria.", "")
    s = re.sub(r"\s*\(.*\)\s*$", "", s).strip()
    if "::" in s:
        t, m = s.rsplit("::", 1)
    elif "." in s:
        t, m = s.rsplit(".", 1)
    else:
        return None
    return t.split(".")[-1].split("+")[-1], m


# ------------------------------------------------------------------ item family
def item_family(o):
    g = lambda k, d=0: (o.get(k) if o.get(k) is not None else d)
    if g("pick") > 0 or g("axe") > 0 or g("hammer") > 0:
        return "item:tool"
    if g("fishingPole") > 0:
        return "item:fishing"
    if g("ammo") > 0 and g("damage") > 0:
        return "item:ammo"
    if g("damage") > 0 and g("useStyle") > 0:
        return "item:weapon"
    if o.get("accessory"):
        return "item:accessory"
    if (g("headSlot", -1) >= 0 or g("bodySlot", -1) >= 0 or g("legSlot", -1) >= 0):
        return "item:vanity" if o.get("vanity") else "item:armor"
    if g("createTile", -1) >= 0:
        return "item:placeable-tile"
    if g("createWall", -1) > 0:
        return "item:placeable-wall"
    if (g("healLife") > 0 or g("healMana") > 0 or g("buffType") > 0) and o.get("consumable"):
        return "item:potion"
    if g("makeNPC") > 0:
        return "item:critter"
    if g("useStyle") > 0:
        return "item:usable-other"
    if o.get("material"):
        return "item:material"
    return "item:misc"


# ------------------------------------------------------------------ build
SYSTEM_GROUPS = [
    ("system:player-update", [("Player", "Update")], "Player"),
    ("system:player-itemcheck", [("Player", "ItemCheck")], "Player"),
    ("system:main-time", [("Main", "UpdateTime"), ("Main", "UpdateWeather")], "Main"),
    ("system:main-update", [("Main", "DoUpdate"), ("Main", "DoUpdateInWorld")], "Main"),
    ("system:npc-update", [("NPC", "UpdateNPC"), ("NPC", "SpawnNPC")], "NPC"),
    ("system:proj-update", [("Projectile", "Update")], "Projectile"),
    ("system:worldgen-runtime", [("WorldGen", "GenerateWorld"), ("WorldGen", "UpdateWorld"), ("WorldGen", "playWorldCallBack")], "WorldGen"),
    ("system:draw", [("Main", "DoDraw")], "Main"),
    ("system:ui", [("Main", "DrawInterface")], "Main"),
]
SKIP_METHOD = re.compile(r"^(<|get_|set_|op_|add_|remove_|\.c?ctor)")


def build(args):
    ex = load_export()
    midx = method_index(ex)
    m1cfg = json.loads((CFG / "m1.json").read_text())
    accepted = json.loads((CFG / "accepted.json").read_text()) if (CFG / "accepted.json").exists() else {}
    accepted = {k: v for k, v in accepted.items() if not k.startswith("_")}

    closure = shared_closure()
    texts = {}
    for mod, p in closure.items():
        t = read(p)
        texts[mod] = {"imports": imports_of(p), "body": "\n".join(l for l in t.splitlines() if not l.lstrip().startswith("import "))}
    leaves = scan_leaves(closure, texts, accepted)
    assign = parse_assignments(leaves)
    notes = notes_active(args.notes, leaves)
    cov = load_coverage()

    E, F = {}, {}

    def fam(fid, kind, title, **kw):
        f = F.setdefault(fid, {"id": fid, "kind": kind, "title": title, "members": [], "heads": []})
        f.update(kw)
        return f

    def entry(eid, kind, family, name, **kw):
        e = {"id": eid, "kind": kind, "family": family, "name": name, "status": "data", "leaves": [], "m1": "unknown"}
        e.update(kw)
        E[eid] = e
        fam(family, family.split(":")[0], family)["members"].append(eid)
        return e

    # --- AI dispatch
    disp_npc = ex["dispatch"].get("Terraria.NPC", {}).get("AI", {}).get("styles", {})
    disp_proj = ex["dispatch"].get("Terraria.Projectile", {}).get("AI", {}).get("styles", {})

    def ai_heads(owner, style, disp):
        d = disp.get(str(style))
        heads = []
        if d:
            heads = [f"{owner}::{c}" for c in d["callees"] if re.match(r"AI_\d{3}", c)]
        if not heads:
            pref = f"AI_{style:03d}" if style >= 0 else None
            for (t, n), m in midx.items():
                if t == owner and pref and n.startswith(pref):
                    heads.append(f"{owner}::{n}")
        return heads, d

    # --- NPCs
    for nid, o in sorted(ex["npc"].items()):
        if nid == 0:
            continue
        st = o.get("aiStyle")
        nm = o.get("name") or o.get("internalName")
        if nm and nm.startswith("NPCName."):        # negative netIDs have no own text key: base type name + variant
            base = ex["npc"].get(o.get("type"), {}).get("name", "?")
            nm = f"{base} [{o.get('internalName')}]"
        entry(f"npc:{nid}", "npc", f"npc-ai:{st}", nm,
              internalName=o.get("internalName"), type=o.get("type"), aiStyle=st, boss=o.get("boss"),
              townNPC=o.get("townNPC"), lifeMax=o.get("lifeMax"), damage=o.get("damage"), defense=o.get("defense"))
    for pid, o in sorted(ex["proj"].items()):
        if pid == 0:
            continue
        entry(f"proj:{pid}", "proj", f"proj-ai:{o.get('aiStyle')}", o.get("name") or o.get("internalName"),
              internalName=o.get("internalName"), aiStyle=o.get("aiStyle"), friendly=o.get("friendly"), hostile=o.get("hostile"))
    for iid, o in sorted(ex["item"].items()):
        if iid == 0:
            continue
        entry(f"item:{iid}", "item", item_family(o), o.get("name") or o.get("internalName"),
              internalName=o.get("internalName"), rare=o.get("rare"), shoot=o.get("shoot"), createTile=o.get("createTile"))

    for (k, i), why in sorted(ex.get("throws", {}).items()):   # e.g. Familiar Wig 269-271 read Main.player skin
        entry(f"{k}:{i}", k, f"{k}:export-error", f"(SetDefaults throws in the headless host: {why})", exportError=why)

    # AI head method entries + family metrics
    for owner, disp, prefix in (("NPC", disp_npc, "npc-ai"), ("Projectile", disp_proj, "proj-ai")):
        styles = sorted({E[e]["aiStyle"] for e in E if E[e]["kind"] == ("npc" if owner == "NPC" else "proj")})
        for st in styles:
            fid = f"{prefix}:{st}"
            heads, d = ai_heads(owner, st, disp)
            f = fam(fid, prefix, f"{owner} aiStyle {st}")
            f["heads"] = heads
            inline = d["instructions"] if d else None
            instr = sum(midx.get(tuple(h.split("::")), {}).get("instructions", 0) for h in heads) + (inline if inline and not heads else 0)
            flo = sum(midx.get(tuple(h.split("::")), {}).get("floatOps", 0) for h in heads) + ((d or {}).get("floatOps", 0) if not heads else 0)
            f["metrics"] = {"instructions": instr, "floatOps": flo, "inlineInAI": bool(d and not heads),
                            "inlineInstructions": inline, "dispatchFound": bool(d),
                            "helpers": [c for c in (d or {}).get("callees", []) if not re.match(r"AI_\d{3}", c)]}
            for h in heads:
                t, n = h.split("::")
                entry(f"method:{h}", "method", fid, h, ilBytes=midx.get((t, n), {}).get("ilBytes"))
            if not heads and d:
                entry(f"method:{owner}::AI@aiStyle={st}", "method", fid, f"{owner}::AI (inline branch aiStyle=={st})",
                      ilBytes=None, inlineInstructions=inline)

    # --- world-gen passes
    for p in load_passes():
        fid = "worldgen-pass"
        tok = p["token"]
        stats = next((m for m in midx.values() if m.get("token") == tok), {})
        e = entry(f"pass:{p['index']:03d}", "pass", fid, p["name"], method=p["method"], token=tok, ilLines=p["ilLines"],
                  callees=p["callees"], instructions=stats.get("instructions"), floatOps=stats.get("floatOps"))
    F["worldgen-pass"]["title"] = "World generation passes (ordinary Classic world, PASSES.md order)"

    # --- system methods
    seen = set(e for e in E if e.startswith("method:"))
    for fid, roots, owner in SYSTEM_GROUPS:
        f = fam(fid, "system", fid)
        f["heads"] = [f"{t}::{m}" for t, m in roots]
        names = []
        for t, m in roots:
            names.append((t, m))
            for ov in ex["calls"].get((f"Terraria.{t}", m), []):
                for c in ov["callees"]:
                    ct, cn = c.split("::")
                    if ct == owner and not SKIP_METHOD.match(cn):
                        names.append((ct, cn))
        for t, n in names:
            eid = f"method:{t}::{n}"
            if eid in seen:
                continue
            seen.add(eid)
            st = midx.get((t, n), {})
            entry(eid, "method", fid, f"{t}::{n}", ilBytes=st.get("ilBytes"), instructions=st.get("instructions"),
                  floatOps=st.get("floatOps"))
    f = fam("system:save", "system", "system:save")
    for (t, n), st in sorted(midx.items()):
        if t in ("IO.WorldFile", "IO.PlayerFileData", "Player") and re.match(r"(Save|Load)", n) and not SKIP_METHOD.match(n):
            eid = f"method:{t}::{n}"
            if eid not in seen:
                seen.add(eid)
                entry(eid, "method", "system:save", f"{t}::{n}", ilBytes=st.get("ilBytes"), instructions=st.get("instructions"),
                      floatOps=st.get("floatOps"))

    # --- remaining methods of the exported core types (catalogue; resolves helper references like NPC::NewNPC)
    for (t, n), st in sorted(midx.items()):
        if SKIP_METHOD.match(n) or "<" in t:
            continue
        eid = f"method:{t}::{n}"
        if eid in seen:
            continue
        seen.add(eid)
        if t.split(".")[-1] in ("GenPass", "PassLegacy", "TerrainPass", "JunglePass", "DitherSnakePass", "Passes+Clear"):
            continue
        entry(eid, "method", f"methods:{t}", f"{t}::{n}", ilBytes=st.get("ilBytes"), instructions=st.get("instructions"),
              floatOps=st.get("floatOps"))

    # --- M1 flags
    m1n = m1cfg["npcs"]
    spawn_m1 = {}
    sets = json.loads((REG / "spawn-sets.json").read_text()) if (REG / "spawn-sets.json").exists() else {}
    for slug, v in sets.items():      # births in the leaf's own released corpus (extract_spawn_sets.py)
        for i in v["netIDs"]:
            spawn_m1.setdefault(int(i), f"{slug} corpus births")
    for slug in m1n["fromLeafSpawnTables"]["leaves"]:
        c = cov.get(slug, {})
        for k in ("npcsSpawnOnly", "npcs"):
            for i in c.get(k, []) or []:
                spawn_m1.setdefault(int(i), slug)
    for e in E.values():
        if e["kind"] != "npc":
            continue
        nid = int(e["id"].split(":")[1])
        if str(nid) in m1n["false"]:
            e["m1"], e["m1Why"] = False, m1n["false"][str(nid)]
        elif str(nid) in m1n["true"]:
            e["m1"], e["m1Why"] = True, m1n["true"][str(nid)]
        elif nid in spawn_m1:
            e["m1"], e["m1Why"] = True, f"spawned by {spawn_m1[nid]}"
    inames = set(m1cfg["items"]["trueInternalNames"])
    m1_items = set()
    for e in E.values():
        if e["kind"] == "item" and e.get("internalName") in inames:
            e["m1"], e["m1Why"] = True, "m1.json items.trueInternalNames"
            m1_items.add(e["id"])
    for iid in list(m1_items):
        s = E[iid].get("shoot") or 0
        if s > 0 and f"proj:{s}" in E:
            p = E[f"proj:{s}"]
            p["m1"], p["m1Why"] = True, f"shot by M1 item {E[iid]['name']}"
    for fid, (val, why) in m1cfg["families"].items():
        for eid in F.get(fid, {}).get("members", []):
            if E[eid]["kind"] in ("method", "pass"):
                E[eid]["m1"], E[eid]["m1Why"] = val, why
    # AI head methods follow their family's members
    for fid, f in F.items():
        if f["kind"] in ("npc-ai", "proj-ai"):
            mem = [E[m] for m in f["members"] if E[m]["kind"] != "method"]
            anym1 = any(m["m1"] is True for m in mem)
            for m in f["members"]:
                if E[m]["kind"] == "method":
                    E[m]["m1"] = True if anym1 else "unknown"
                    if anym1:
                        E[m]["m1Why"] = "family has an M1 member"

    # --- coverage -> status
    by_npc = {int(e.split(":")[1]): e for e in E if e.startswith("npc:")}
    by_method = {}
    for eid in E:
        if eid.startswith("method:"):
            t, n = eid[len("method:"):].split("::", 1)
            by_method.setdefault((t.split(".")[-1], n), []).append(eid)
    by_pass = {norm(E[e]["name"]): e for e in E if e.startswith("pass:")}
    unresolved = defaultdict(list)
    for slug, c in cov.items():
        L = leaves.get(slug)
        if L is None:
            unresolved[slug].append("no such leaf dir")
            continue
        hits = []
        for i in c.get("npcs", []) or []:
            if int(i) in by_npc:
                hits.append(by_npc[int(i)])
            else:
                unresolved[slug].append(f"npc {i}")
        for i in c.get("projectiles", []) or []:
            if f"proj:{i}" in E:
                hits.append(f"proj:{i}")
        for i in c.get("items", []) or []:
            if f"item:{i}" in E:
                if c.get("itemsAspect"):      # e.g. stats only: recorded as an aspect, does not raise status
                    E[f"item:{i}"].setdefault("aspects", []).append(f"{c['itemsAspect']}:{slug}")
                else:
                    hits.append(f"item:{i}")
        for ref in c.get("methods", []) or []:
            pr = parse_method_ref(ref)
            if pr and pr in by_method:
                hits.extend(by_method[pr])
            elif pr:
                unresolved[slug].append(f"method {ref} (not a registry entry)")
        for kind, prefix in (("npc", "npc-ai"), ("proj", "proj-ai")):
            for st in (c.get("aiStyles") or {}).get(kind, []) or []:
                for m in F.get(f"{prefix}:{st}", {}).get("members", []):
                    if E[m]["kind"] == "method":
                        hits.append(m)
        for pn in c.get("passes", []) or []:
            if norm(pn) in by_pass:
                hits.append(by_pass[norm(pn)])
            else:
                unresolved[slug].append(f"pass {pn}")
        L["covers"] = sorted(set(hits))
        L["partial"] = bool(c.get("partial"))
        for h in set(hits):
            E[h]["leaves"].append(slug)

    # leaves without a coverage record: method names in their top-level docs -> entries become "unknown"
    pat = re.compile(r"\b(NPC|Player|Main|WorldGen|Projectile|Item|Collision|Lighting|Liquid|Wiring|Chest|Recipe|Dust|Gore)(?:\.|::)([A-Za-z_][A-Za-z0-9_]+)")
    for slug, L in leaves.items():
        if slug in cov:
            continue
        d = ROOT / L["dir"]
        blob = "".join(read(p, 400000) for p in sorted(d.glob("*.md")) + sorted(d.glob("*.json"))
                       + sorted(d.glob("1.4.5.8/*.md")) if p.is_file() and p.stat().st_size < 2_000_000)
        found = set()
        for t, n in pat.findall(blob):
            for eid in by_method.get((t, n), []):
                found.add(eid)
        L["mentions"] = sorted(found)
        for eid in found:
            E[eid].setdefault("mentionedBy", []).append(slug)

    for e in E.values():
        best, flags = "data", []
        if e.get("mentionedBy") and not e["leaves"]:
            best = "unknown"
            flags.append("mentioned-only:" + ",".join(e["mentionedBy"][:3]))
        for s in e["leaves"]:
            L = leaves[s]
            if L["level"] == "unknown":
                if best == "data":
                    best = "unknown"
            elif best == "unknown" or LV[L["level"]] > LV.get(best, 0):
                best = L["level"]
            if L.get("partial"):
                flags.append(f"partial:{s}")
            flags += [f"{fl}:{s}" for fl in L["flags"] if fl in ("wired-unverified", "review-REJECT")]
        e["status"], e["statusFlags"] = best, flags

    # --- active modules
    active = {}
    for s, a in assign.items():
        if a["state"] == "active":
            active[s] = {"source": f".lake/root-brain/ASSIGNMENTS.md:{a['line']}", "text": a["text"]}
    for s, ns in notes.items():
        if s not in active and any(not n["superseded"] for n in ns) and assign.get(s, {}).get("state") not in ("reviewed",):
            active[s] = {"source": "side-session notes", "text": ", ".join(n["note"] for n in ns)}
    for s in active:
        if s in leaves:
            leaves[s]["active"] = active[s]

    # --- family rollups
    for f in F.values():
        cnt = Counter(E[m]["status"] for m in f["members"])
        f["statusCounts"] = dict(cnt)
        f["m1"] = any(E[m]["m1"] is True for m in f["members"])
        f["m1Members"] = sum(1 for m in f["members"] if E[m]["m1"] is True)
        f["leaves"] = sorted({s for m in f["members"] for s in E[m]["leaves"]})
        f["active"] = sorted(s for s in f["leaves"] if s in active)

    reg = {
        "schema": "lean4terria-registry/1",
        "generated": datetime.now().strftime("%Y-%m-%d %H:%M"),
        "export": ex["pin"], "counts": ex["counts"], "levels": LEVELS,
        "sharedClosure": sorted(closure),
        "entries": E, "families": F, "leaves": leaves, "active": active,
        "coverageSources": sorted({p for c in cov.values() for p in c.get("_from", [])}),
        "coverageUnresolved": dict(unresolved),
        "calls": {f"{short_type(t)}::{m}": sorted({c for ov in ovs for c in ov["callees"]}) for (t, m), ovs in ex["calls"].items()},
    }
    return reg


# ------------------------------------------------------------------ outputs
def write_outputs(reg, status_path):
    REG.mkdir(parents=True, exist_ok=True)
    (REG / "registry.json").write_text(json.dumps(reg, indent=1, ensure_ascii=False, sort_keys=True) + "\n")
    with open(REG / "entries.tsv", "w") as f:
        f.write("id\tkind\tfamily\tname\tm1\tstatus\tleaves\tflags\n")
        for e in sorted(reg["entries"].values(), key=lambda e: e["id"]):
            f.write("\t".join([e["id"], e["kind"], e["family"], str(e["name"]).replace("\t", " "), str(e["m1"]), e["status"],
                               ",".join(e["leaves"]), ",".join(e["statusFlags"])]) + "\n")
    with open(REG / "families.tsv", "w") as f:
        f.write("family\tkind\tmembers\tm1Members\t" + "\t".join(LEVELS[1:]) + "\tunknown\theads\tleaves\tactive\n")
        for fam in sorted(reg["families"].values(), key=lambda x: x["id"]):
            c = fam["statusCounts"]
            f.write("\t".join([fam["id"], fam["kind"], str(len(fam["members"])), str(fam["m1Members"])] +
                              [str(c.get(l, 0)) for l in LEVELS[1:]] + [str(c.get("unknown", 0)), ",".join(fam["heads"][:4]),
                              ",".join(fam["leaves"]), ",".join(fam["active"])]) + "\n")
    status_path.write_text(status_md(reg))


M1_ORDER = ["worldgen-pass", "system:worldgen-runtime", "system:main-time", "system:main-update", "system:player-update",
            "system:player-itemcheck", "system:npc-update", "npc-ai", "proj-ai", "system:proj-update", "item", "system:ui",
            "system:draw", "system:save"]


def m1_rank(fid):
    for i, k in enumerate(M1_ORDER):
        if fid == k or fid.startswith(k + ":") or fid.startswith(k):
            return i
    return len(M1_ORDER)


def m1_gaps(reg, n=20):
    E, F = reg["entries"], reg["families"]
    gaps = []
    for f in F.values():
        m1m = [E[m] for m in f["members"] if E[m]["m1"] is True]
        if not m1m or f["id"].startswith("methods:"):
            continue
        below = [m for m in m1m if m["status"] in ("none", "data", "unknown")]
        if not below:
            continue
        boss = any(m.get("boss") for m in m1m)
        gaps.append({"family": f["id"], "m1": len(m1m), "open": len(below), "active": f["active"],
                     "boss": boss, "rank": m1_rank(f["id"]),
                     "examples": [m["id"] if m["kind"] == "method" else f"{m['id']} {m['name']}" for m in below[:3]]})
    # boss first (milestone goal), then milestone order, then most open M1 members
    gaps.sort(key=lambda g: (not g["boss"], g["rank"], -g["open"], g["family"]))
    return gaps[:n]


def status_md(reg):
    E, F, Lv = reg["entries"], reg["families"], reg["leaves"]
    out = []
    w = out.append
    w(f"# STATUS — 全游戏清单摘要（自动生成 {reg['generated']}，勿手改）")
    w("")
    w(f"生成：`python3 scripts/registry/build_registry.py`；清单 `.lake/registry/registry.json`、`entries.tsv`、`families.tsv`。"
      f"原版导出 {reg['counts'].get('assembly')}，语料 sha256 `{reg['export']['corpusSha256'][:12]}…`"
      f"（arm64 与 x86_64 {'逐字节一致' if reg['export'].get('archIdentical') else '仅单架构'}）。")
    w("等级：none < data（数据已导出）< transcribed（有 Lean 模块）< verified（RELEASE + root-review ACCEPT*）< wired（共享路线有调用点）< accepted（验收记录）；"
      "unknown = 有证据但无法归类。数字全部是条目计数，不是工作量百分比。")
    w("")
    w("## 各类条目（按状态计数）")
    w("")
    w("| 类 | 条目 | M1 | data | transcribed | verified | wired | accepted | unknown |")
    w("|---|---|---|---|---|---|---|---|---|")
    kinds = Counter(e["kind"] for e in E.values())
    for k in ("npc", "proj", "item", "pass", "method"):
        es = [e for e in E.values() if e["kind"] == k]
        c = Counter(e["status"] for e in es)
        w(f"| {k} | {len(es)} | {sum(1 for e in es if e['m1'] is True)} | " +
          " | ".join(str(c.get(l, 0)) for l in ("data", "transcribed", "verified", "wired", "accepted", "unknown")) + " |")
    w("")
    w("## 家族完成度（只列有进展或 M1 的家族；“≥transcribed”= 成员中达到 transcribed 及以上的个数）")
    w("")
    w("| 家族 | 成员 | M1 成员 | ≥transcribed | ≥verified | wired | 叶 |")
    w("|---|---|---|---|---|---|---|")
    rows = []
    for f in F.values():
        c = f["statusCounts"]
        tr = sum(c.get(l, 0) for l in ("transcribed", "verified", "wired", "accepted"))
        ve = sum(c.get(l, 0) for l in ("verified", "wired", "accepted"))
        wi = sum(c.get(l, 0) for l in ("wired", "accepted"))
        if tr or f["m1"]:
            rows.append((m1_rank(f["id"]), f["id"], len(f["members"]), f["m1Members"], tr, ve, wi, ",".join(f["leaves"][:4]) + (" …" if len(f["leaves"]) > 4 else "")))
    for r in sorted(rows):
        w("| " + " | ".join(str(x) for x in r[1:]) + " |")
    w("")
    w("## M1 路线缺口 Top 20（M1 成员仍在 data/unknown 的家族；首领优先，再按里程碑顺序、缺口数）")
    w("")
    w("| # | 家族 | M1 成员 | 未覆盖 | 正在进行 | 例 |")
    w("|---|---|---|---|---|---|")
    gaps = m1_gaps(reg)
    for i, g in enumerate(gaps, 1):
        mark = "†" if g["family"].startswith("system:") else ""
        w(f"| {i} | {g['family']}{mark} | {g['m1']} | {g['open']} | {','.join(g['active']) or '—'} | {'; '.join(g['examples'])} |")
    w("")
    w("† 系统家族：早期模块（Session/Desktop/Forest*/Movement 等）没有覆盖清单，这里的“未覆盖”包含已实现但未登记的方法；"
      "补登记见 scripts/registry/leaf-coverage.json。下一批派工建议见 `.lake/registry/next-batch.md`（`scripts/registry/next_leaves.py`）。")
    w("")
    w("## 正在进行的模块（ASSIGNMENTS 最后一次提及为派出/进行/待复核/补，或叶会话 WIP 笔记）")
    w("")
    for s, a in sorted(reg["active"].items()):
        L = Lv.get(s, {})
        w(f"- **{s}**（{L.get('level', '?')}）— {a['source']}: {a['text']}")
    w("")
    w("## 叶模块一览（按等级计数）")
    w("")
    c = Counter(L["level"] for L in Lv.values())
    w("、".join(f"{k} {c.get(k, 0)}" for k in ("transcribed", "verified", "wired", "accepted", "unknown")) +
      f"；共 {len(Lv)} 个 `.lake/original-*` 目录。")
    risky = [s for s, L in Lv.items() if "wired-unverified" in L["flags"]]
    if risky:
        w(f"- 已接线但没有 RELEASE+Root 复核（wired-unverified，{len(risky)} 个）：" + "、".join(sorted(risky)))
    unk = [s for s, L in Lv.items() if L["level"] == "unknown"]
    if unk:
        w(f"- unknown（找不到对应 Lean 模块，多为审计/宿主目录，{len(unk)} 个）：" + "、".join(sorted(unk)))
    rej = [s for s, L in Lv.items() if L.get("review") == "REJECT"]
    if rej:
        w("- REVIEW 判 REJECT：" + "、".join(rej))
    w("")
    w("## 覆盖映射的来源与未解析项")
    w("")
    w("覆盖（哪个叶覆盖哪些条目）来自 " + "、".join(f"`{p}`" for p in reg["coverageSources"]) + "；没有列进去的叶不提升任何条目。")
    un = reg["coverageUnresolved"]
    if un:
        w(f"未解析的覆盖项 {sum(len(v) for v in un.values())} 条（见 registry.json `coverageUnresolved`）。")
    w("")
    return "\n".join(out)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--notes", default=str(NOTES_DEFAULT), help="side-session notes dir (WIP notes); '' to skip")
    ap.add_argument("--status", default=str(LAKE / "root-brain" / "STATUS.md"))
    a = ap.parse_args()
    reg = build(a)
    write_outputs(reg, Path(a.status))
    c = Counter(e["status"] for e in reg["entries"].values())
    print(f"entries {len(reg['entries'])} families {len(reg['families'])} leaves {len(reg['leaves'])} active {len(reg['active'])}")
    print("status", dict(c))


if __name__ == "__main__":
    main()
