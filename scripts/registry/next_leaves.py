#!/usr/bin/env python3
"""Dispatcher: suggest the next batch of leaf modules from the registry.

Reads .lake/registry/registry.json (rebuilt first unless --no-rebuild), which already carries the M1 flags
(scripts/registry/m1.json + MILESTONE-M1) and the active modules parsed from .lake/root-brain/ASSIGNMENTS.md.

Rules
- Package by behaviour family: one NPC aiStyle (+ the NPCs it drives) / one projectile aiStyle / a run of
  adjacent world-gen passes is one module. Very large families are cut into chunks of base NPC types.
- M1 first: only families with M1 members whose status is still data/unknown are proposed.
- Dependencies: IL callees of the head method(s) inside NPC/Projectile/WorldGen. A callee that is itself a
  registry method entry still at data/unknown is a dependency; it is bundled into the module when it is
  used by this family only, and emitted as its own prerequisite module when >= 3 families need it.
  Ordering: all dependencies met > met-but-under-review (an active leaf has it) > unmet.
- Never duplicates active modules: members or heads covered by an active leaf are excluded, and a family
  whose remaining M1 members are all covered by active leaves is skipped.
- Tiers: model Opus for bosses, worms/multi-part, town AI, or > 2500 IL instructions, else Sonnet.
  Verification: floatOps/instructions >= 0.06 or floatOps >= 150 -> dual-arch + 15 negatives,
  else single-arch + 10 negatives.

Usage: scripts/registry/next_leaves.py [-n 8] [--json OUT] [--md OUT] [--no-rebuild]
"""
import argparse, json, re, subprocess, sys
from collections import Counter, defaultdict
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REG = ROOT / ".lake" / "registry"
OPEN = ("data", "unknown", "none")
HELPER_MIN = 300
# only executed for special seeds / skyblock: never on the ordinary Classic world of M1
SECRET = re.compile(r"NotTheBees|DontStarve|Remix|GoodWorld|Drunk|Anniversary|NoTraps|Zenith|SecretSeed|Skyblock|DualDungeon|Celebration", re.I)
# pass callees that hand the work to big structure generators -> pass is its own module, Opus
HEAVY = re.compile(r"DungeonCrawler\.(?!Setup)|GenStructure\.Place|MakeDungeon|WorldGen\.Pyramid|GrowLivingTree|Biome\.|ShimmerMakeBiome|JunglePass|TerrainPass|MakeTemple|templeMaker|Hive\(", re.I)   # shared helpers smaller than this (IL instructions) are bundled, not dispatched alone
DONE_ENOUGH = ("transcribed", "verified", "wired", "accepted")


def camel(s):
    return "".join(w[:1].upper() + w[1:] for w in re.split(r"[^A-Za-z0-9]+", s) if w)


def kebab(s):
    return re.sub(r"(?<=[a-z0-9])(?=[A-Z])", "-", s).lower().replace("_", "-")


def load(rebuild):
    if rebuild:
        subprocess.run([sys.executable, str(Path(__file__).with_name("build_registry.py"))], check=True,
                       stdout=subprocess.DEVNULL)
    return json.loads((REG / "registry.json").read_text())


def tiers(metrics, boss, style_kind, style, heavy=False):
    instr = metrics.get("instructions") or 0
    flo = metrics.get("floatOps") or 0
    why = []
    opus = False
    if heavy:
        opus = True; why.append("调用大型结构生成器（地牢/金字塔/生物群系等），复杂度不止 pass 本体")
    if boss:
        opus = True; why.append("首领")
    if style_kind == "npc" and style in (6, 7):
        opus = True; why.append("蠕虫多段" if style == 6 else "城镇 NPC AI")
    if instr > 2500:
        opus = True; why.append(f"IL {instr} 条指令 > 2500")
    model = "Opus" if opus else "Sonnet"
    if not why:
        why.append(f"机械类（IL {instr} 条指令）")
    ratio = flo / instr if instr else 0
    fl = ratio >= 0.06 or flo >= 150
    ver = ("浮点密集：双架构（arm64 + x86_64）+ ≥15 个负控" if fl else "整数为主：单架构（arm64）+ ≥10 个负控")
    return model, "；".join(why), ver, f"floatOps {flo} / 指令 {instr}（{ratio:.3f}）"


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("-n", type=int, default=8)
    ap.add_argument("--json", default=str(REG / "next-batch.json"))
    ap.add_argument("--md", default=str(REG / "next-batch.md"))
    ap.add_argument("--no-rebuild", action="store_true")
    ap.add_argument("--chunk", type=int, default=8, help="max base NPC types per module")
    a = ap.parse_args()
    R = load(not a.no_rebuild)
    E, F, L, calls, active = R["entries"], R["families"], R["leaves"], R["calls"], R["active"]

    # what active leaves already cover (never re-dispatch)
    active_cov = defaultdict(list)
    for s in active:
        for eid in L.get(s, {}).get("covers", []):
            active_cov[eid].append(s)

    def st(eid):
        return E[eid]["status"] if eid in E else "none"

    # callee -> families using it (for shared-helper prerequisites)
    def head_deps(heads):
        deps = set()
        for h in heads:
            for c in calls.get(h, []):
                t = c.split("::")[0]
                if t in ("NPC", "Projectile", "WorldGen") and f"method:{c}" in E and c not in heads and not SECRET.search(c):
                    deps.add(c)
        return deps

    fam_deps = {}
    for fid, f in F.items():
        if f["kind"] in ("npc-ai", "proj-ai"):
            fam_deps[fid] = head_deps(f["heads"])
    passes = sorted((E[e] for e in F["worldgen-pass"]["members"]), key=lambda e: e["id"])
    for p in passes:
        fam_deps[p["id"]] = {c.replace(".", "::", 1) for c in p.get("callees", []) if c.startswith("WorldGen.")
                             and f"method:{c.replace('.', '::', 1)}" in E and not SECRET.search(c)}
    users = defaultdict(set)
    for k, ds in fam_deps.items():
        for d in ds:
            users[d].add(k)

    def classify(deps):
        met, pending, unmet = [], [], []
        for d in sorted(deps):
            eid = f"method:{d}"
            s = st(eid)
            if s == "unknown":     # mentioned by a leaf without a coverage record: may exist already
                pending.append(f"{d}（unknown：被 {','.join(E[eid].get('mentionedBy', [])[:3])} 提及，开工前核对是否已有实现）")
            elif s in DONE_ENOUGH:
                (pending if any(x in active for x in E[eid]["leaves"]) else met).append(f"{d}（{s}）")
            elif eid in active_cov:
                pending.append(f"{d}（进行中：{','.join(active_cov[eid])}）")
            else:
                unmet.append(d)
        return met, pending, unmet

    cands, prereq, skipped = [], {}, []

    def add_prereq(d):
        if d in prereq or f"method:{d}" in active_cov:
            return
        eid = f"method:{d}"
        e = E[eid]
        prereq[d] = {
            "kind": "helper", "family": e["family"], "module": "Original" + camel(d.split("::")[1]),
            "methods": [d], "members": [], "m1Open": len(users[d]), "users": sorted(users[d]),
            "metrics": {"instructions": e.get("instructions") or 0, "floatOps": e.get("floatOps") or 0},
            "boss": False, "styleKind": "helper", "style": None, "depState": 0, "deps": ([], [], []),
        }

    # --- NPC / projectile AI families
    for fid, f in F.items():
        if f["kind"] not in ("npc-ai", "proj-ai"):
            continue
        kind = "npc" if f["kind"] == "npc-ai" else "proj"
        style = int(fid.split(":")[1])
        mem = [E[m] for m in f["members"] if E[m]["kind"] == kind]
        m1open = [m for m in mem if m["m1"] is True and m["status"] in OPEN and m["id"] not in active_cov]
        if not m1open:
            continue
        head_ids = [f"method:{h}" for h in f["heads"]] + [m for m in f["members"] if E[m]["kind"] == "method"]
        busy = sorted({s for h in head_ids for s in active_cov.get(h, [])})
        if busy:     # an active leaf is transcribing this AI itself: extend it later, never in parallel
            skipped.append((fid, busy, len(m1open)))
            continue
        heads = f["heads"] or [m for m in f["members"] if E[m]["kind"] == "method"]
        heads_open = [h for h in f["heads"] if st(f"method:{h}") in OPEN]
        met, pending, unmet = classify(fam_deps.get(fid, set()))
        bundled = [d for d in unmet if len(users[d]) < 3]
        shared = [d for d in unmet if len(users[d]) >= 3]
        big = [d for d in shared if (E[f"method:{d}"].get("instructions") or 0) >= HELPER_MIN]
        bundled += [d for d in shared if d not in big]
        shared = big
        for d in shared:
            add_prereq(d)
        dep_state = 2 if shared else (1 if pending else 0)
        # chunk by base type (variants with negative netIDs share their base type)
        if kind == "npc":
            bytype = defaultdict(list)
            for m in mem:
                if m["status"] in OPEN and m["id"] not in active_cov:
                    bytype[m.get("type")].append(m)
            open_types = sorted(t for t, ms in bytype.items() if any(x["m1"] is True for x in ms))
            chunks = [open_types[i:i + a.chunk] for i in range(0, len(open_types), a.chunk)] or [[]]
        else:
            chunks = [None]
        all_types = len({m.get("type") for m in mem}) if kind == "npc" else len(mem)
        for ci, ch in enumerate(chunks):
            if kind == "npc":
                members = sorted((x for t in ch for x in bytype[t]), key=lambda m: (m.get("type") or 0, int(m["id"].split(":")[1])))
            else:   # projectile families are huge (proj-ai:1 has 160 types): only the M1 members now
                members = [m for m in mem if m["status"] in OPEN and m["id"] not in active_cov and m["m1"] is True]
            if not any(m["m1"] is True for m in members):
                continue
            covered_elsewhere = sorted({s for m in mem for s in m["leaves"]})
            base = (f["heads"][0].split("::")[1] if f["heads"] else "")
            base = re.sub(r"^AI_\d+_?", "", base) or f"Style{style}"
            name = f"Original{'Npc' if kind == 'npc' else 'Proj'}Ai{camel(base)}" + (f"Part{ci + 1}" if len(chunks) > 1 else "")
            cands.append({
                "kind": f["kind"], "family": fid, "module": name, "methods": f["heads"] or [h.replace("method:", "") for h in heads], "owner": "NPC" if kind == "npc" else "Projectile",
                "inline": f["metrics"].get("inlineInAI"), "helpersInDispatch": f["metrics"].get("helpers", []),
                "members": [f"{m['id']} {m['name']}" for m in members],
                "m1Open": sum(1 for m in members if m["m1"] is True), "familySize": all_types,
                "coveredElsewhere": covered_elsewhere, "activeTouching": sorted({s for m in mem for s in m["leaves"] if s in active}),
                "metrics": f["metrics"], "boss": any(m.get("boss") for m in members),
                "styleKind": kind, "style": style, "depState": dep_state, "deps": (met, pending, unmet),
                "bundled": bundled, "sharedPrereq": shared, "headsOpen": heads_open, "chunk": ci + 1, "chunks": len(chunks),
            })

    # --- world-gen passes: adjacent runs of open passes
    run, runs = [], []
    for p in passes:
        open_ = p["status"] in OPEN and p["id"] not in active_cov
        if not open_:
            if run:
                runs.append(run); run = []
            continue
        heavy = any(HEAVY.search(c) for c in p.get("callees", [])) or HEAVY.search(p["method"])
        p["_heavy"] = bool(heavy)
        big = p.get("ilLines", 0) >= 400 or heavy
        if big:
            if run:
                runs.append(run); run = []
            runs.append([p])
        elif run and (sum(x["ilLines"] for x in run) + p["ilLines"] > 600 or len(run) >= 4):
            runs.append(run); run = [p]
        else:
            run.append(p)
    if run:
        runs.append(run)
    for r in runs:
        deps = set().union(*(fam_deps[p["id"]] for p in r))
        met, pending, unmet = classify(deps)
        shared = [d for d in unmet if len(users[d]) >= 3 and (E[f"method:{d}"].get("instructions") or 0) >= HELPER_MIN]
        for d in shared:
            add_prereq(d)
        instr = sum(p.get("instructions") or 0 for p in r)
        flo = sum(p.get("floatOps") or 0 for p in r)
        nm = "".join(camel(p["name"]) for p in r[:2]) + ("Etc" if len(r) > 2 else "")
        cands.append({
            "kind": "worldgen-pass", "family": "worldgen-pass", "module": f"OriginalWorldGen{nm}",
            "methods": [p["method"] for p in r], "members": [f"{p['id']} {p['name']}（IL {p['ilLines']} 行）" for p in r],
            "m1Open": len(r), "metrics": {"instructions": instr, "floatOps": flo}, "boss": False,
            "styleKind": "pass", "style": None, "heavy": any(p.get("_heavy") for p in r), "depState": 2 if shared else (1 if pending else 0),
            "deps": (met, pending, unmet), "bundled": [d for d in unmet if d not in shared], "sharedPrereq": shared,
            "passIndex": r[0]["id"], "coveredElsewhere": [], "activeTouching": [],
        })

    for c in list(prereq.values()):
        cands.append(c)

    # --- order: dependency state, boss, then per-kind priority; round-robin across kinds
    def key(c):
        return (c["depState"], not c["boss"], -c["m1Open"], c.get("passIndex", ""), c["module"])

    lanes = defaultdict(list)
    for c in cands:
        lane = "helper" if c["kind"] == "helper" else c["kind"]
        lanes[lane].append(c)
    for k, v in lanes.items():
        # passes run in registration order (earlier pass = earlier world snapshot); others by key()
        v.sort(key=(lambda c: (c["depState"], c.get("passIndex", ""))) if k == "worldgen-pass" else key)
    order = ["helper", "npc-ai", "worldgen-pass", "proj-ai"]
    batch = []
    # prerequisites that unblock something first
    while len(batch) < a.n and any(lanes[k] for k in order):
        for k in order:
            if lanes[k] and len(batch) < a.n:
                batch.append(lanes[k].pop(0))

    out = []
    for i, c in enumerate(batch, 1):
        model, mwhy, ver, fwhy = tiers(c["metrics"], c["boss"], c["styleKind"], c["style"], c.get("heavy", False))
        slug = kebab(c["module"][len("Original"):])
        met, pending, unmet = c["deps"]
        c.update({"rank": i, "model": model, "modelWhy": mwhy, "verification": ver, "floatWhy": fwhy, "slug": slug})
        out.append(c)

    md = render(out, R, cands, skipped)
    Path(a.md).write_text(md)
    Path(a.json).write_text(json.dumps(out, indent=1, ensure_ascii=False) + "\n")
    print(md)


DEP_STATE = ["依赖已满足", "依赖在复核/进行中（可冻结依赖开工）", "有未转写的共享依赖（先做前置模块）"]


def render(batch, R, cands, skipped):
    lines = []
    w = lines.append
    w(f"# 下一批建议模块（next_leaves.py，清单 {R['generated']}；候选 {len(cands)} 个，取前 {len(batch)} 个）")
    w("")
    w("正在进行（不重复派）：" + "、".join(sorted(R["active"])))
    if skipped:
        w("因进行中的叶正在转写同一 AI 而暂缓的家族：" + "；".join(f"{f}（{','.join(b)}，M1 待覆盖 {n}）" for f, b, n in sorted(skipped)))
    w("")
    for c in batch:
        met, pending, unmet = c["deps"]
        w(f"## {c['rank']}. {c['module']}（{c['family']}{'，第 %d/%d 块' % (c['chunk'], c['chunks']) if c.get('chunks', 1) > 1 else ''}）")
        w("")
        w(f"- **模型档位**：{c['model']}（{c['modelWhy']}）")
        w(f"- **验证档位**：{c['verification']}（{c['floatWhy']}）")
        w(f"- **依赖状态**：{DEP_STATE[c['depState']]}")
        w("")
        w("```text")
        w(f"任务：{c['module']}  （叶目录 .lake/original-{c['slug']}/）")
        if c["kind"] == "helper":
            w(f"共享辅助方法（{c['metrics']['instructions']} 条 IL 指令），被 {len(c['users'])} 个待派家族需要")
        else:
            w(f"家族：{c['family']}；M1 待覆盖成员 {c['m1Open']} 个" + (f"；家族共 {c.get('familySize')} 个基础类型" if c.get("familySize") else ""))
        w("原版方法：" + ", ".join(c["methods"][:6]) + (" …" if len(c["methods"]) > 6 else "") +
          (f"（{c.get('owner')}.AI 内联分支：lk il Terraria.{c.get('owner')} AI 后按 aiStyle 截取）" if c.get("inline") else ""))
        if c.get("members"):
            w("覆盖成员：" + "；".join(c["members"][:14]) + (f" …（共 {len(c['members'])}）" if len(c["members"]) > 14 else ""))
        if c.get("users"):
            w("被这些模块需要：" + ", ".join(c["users"][:8]))
        if c.get("coveredElsewhere"):
            w("同家族已有叶（复用其接口，不重做）：" + ", ".join(c["coveredElsewhere"]))
        if c.get("activeTouching"):
            w("同家族进行中的叶（成员已排除，先读其 WIP/INTERFACE）：" + ", ".join(c["activeTouching"]))
        w("依赖（IL 调用，已满足）：" + (", ".join(met[:8]) + (" …" if len(met) > 8 else "") if met else "无"))
        if pending:
            w("依赖（复核/进行中，冻结当前版本使用）：" + ", ".join(pending[:8]))
        if c.get("bundled"):
            w("随本模块一起转写的私有辅助方法：" + ", ".join(c["bundled"][:10]) + (" …" if len(c["bundled"]) > 10 else ""))
        if c.get("sharedPrereq"):
            w("需先完成的前置模块：" + ", ".join(c["sharedPrereq"]))
        w(f"写入范围：Lean4Terria/{c['module']}.lean（+ 同名子目录）与 .lake/original-{c['slug']}/；不改共享文件，不跑共享 Lake。")
        w("流程：.lake/root-brain/LEAFKIT.md（lk il → capture → build/replay → negatives → release → verify）。")
        w("关闭标准：")
        if c["kind"] == "worldgen-pass":
            w("  - 每个 pass 用原版跑到上一 pass 的世界快照作输入，≥3 个种子（含小世界）整图 tile/wall/liquid 逐位一致；")
        elif c["kind"] == "helper":
            w("  - 方法的所有分支在语料中至少出现一次；按调用方的真实参数分布生成 case；")
        else:
            w("  - 每个成员 netID/type 都有独立语料段（出生 + 连续更新 ≥600 帧，含转向/落地/受击分支）；")
        w(f"  - 负控按验证档位：{c['verification']}；全部 DETECTED 或在 leaf.json 声明等价/缺口；")
        w("  - lk release 写出 RELEASE.json（leafkit/1），lk verify 结论 ACCEPT 或 ACCEPT-WITH-NOTES；")
        w("  - INTERFACE.md 写清接线入口与前置条件，REPORT.md 写清范围、限制和原版怪癖。")
        w("```")
        w("")
    rest = [c for c in cands if c not in batch]
    if rest:
        w(f"## 其余候选（{len(rest)} 个，按同一规则排序的前 12 个）")
        w("")
        rest.sort(key=lambda c: (c["depState"], not c["boss"], -c["m1Open"], c["module"]))
        for c in rest[:12]:
            w(f"- {c['module']}（{c['family']}，M1 待覆盖 {c['m1Open']}，{DEP_STATE[c['depState']]}）")
        w("")
    sysf = []
    for fid, f in R["families"].items():
        if f["kind"] == "system" and f["m1"]:
            c = f["statusCounts"]
            openn = sum(c.get(k, 0) for k in OPEN)
            sysf.append((openn, fid, len(f["members"])))
    w("## 系统家族（不自动派：先补覆盖映射，再拆模块）")
    w("")
    w("这些家族的方法大多已被早期模块（Session/Desktop/Forest*）部分实现，但这些模块没有 RELEASE 覆盖清单，"
      "自动派工会重复。先在 scripts/registry/leaf-coverage.json 里补登记，再让派工器拆。")
    for openn, fid, n in sorted(sysf, reverse=True):
        w(f"- {fid}：{openn}/{n} 个方法仍是 data/unknown")
    w("")
    return "\n".join(lines)


if __name__ == "__main__":
    main()
