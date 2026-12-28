# scripts/registry — 全游戏清单与派工器

> 归档说明。可直接浏览[清单快照](https://github.com/lyw-ops/Lean4Terria-archive/tree/pause-2026-12-28/evidence/registry)和[模块报告](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/INDEX.md)。本地对照环境、完整采集语料与协作会话记录未打包。重跑前需要重新准备环境。`build_registry.py` 默认跳过会话笔记，可通过 `--notes` 指定自己的笔记目录。

| 脚本 | 作用 | 产出 |
|---|---|---|
| `export_tables.py` | 把 `exporter/Probe.cs` 放进 `.lake/registry/`，用 leafkit 私有 Mono 宿主（APFS 克隆、沙箱、en-US）在 arm64 与 x86_64 各跑一次，要求语料逐字节一致 | `.lake/registry/captures/tables-*`，`export.json`（钉住语料与 sha256） |
| `extract_spawn_sets.py` | 从刷怪叶 RELEASE 绑定的原版语料里收集实际出生的 netID（只读） | `.lake/registry/spawn-sets.json` |
| `build_registry.py` | 合成清单并推断状态 | `.lake/registry/registry.json`、`entries.tsv`、`families.tsv`，`.lake/root-brain/STATUS.md` |
| `next_leaves.py` | 读清单（含 M1 与 ASSIGNMENTS 解析结果），输出下一批模块和任务说明 | `.lake/registry/next-batch.md`、`next-batch.json` |

重跑全部：`export_tables.py`（只在原版或探针变化时需要，约 15 s）→ `extract_spawn_sets.py`（刷怪叶语料变化时）→ `build_registry.py`（秒级）→ `next_leaves.py`。不跑共享 Lake，不改任何 `Lean4Terria/*.lean`。

## 导出内容（原版 1.4.5.8）
- NPC 697 个正 ID + 65 个负 netID（-1…-65，SetDefaults 后 netID 能回读的才算）、投射物 1136、物品 6196：编号、内部名、英文名、aiStyle 和 SetDefaults 关键字段（浮点存 bits）。
- 40 个核心类型的方法清单（token、IL 字节、指令数、浮点指令数、数学/随机调用数），全部 GenPass 子类。
- `NPC.AI` / `Projectile.AI` 的 aiStyle 分派：从 IL 识别 `ldfld aiStyle; ldc N; bne/beq` 和 `switch`，得到每个 aiStyle 调用的 `AI_NNN_*` 方法，或内联分支的指令区间。
- 系统入口的有序调用表：`Player.Update/ItemCheck/UpdateEquips/ResetEffects/UpdateBuffs`、`Main.DoUpdate/UpdateTime/DoDraw/DrawInterface/UpdateWeather`、`WorldGen.GenerateWorld/AddPasses/UpdateWorld`、`NPC.UpdateNPC/SpawnNPC/AI`、`Projectile.Update/AI`，以及每个 `AI_*` 方法和常用 WorldGen 辅助方法。
- 世界生成 pass 列表复用 `.lake/original-world-gen-plan/PASSES.md`（106 个，token 与方法清单一一对上）。

## 条目与家族
- 稳定 id：`npc:<netID>`、`proj:<type>`、`item:<type>`、`pass:<NNN>`、`method:<Type>::<Name>`（内联 AI 分支为 `method:NPC::AI@aiStyle=N`）。
- 家族：`npc-ai:<aiStyle>`、`proj-ai:<aiStyle>`、`worldgen-pass`、`system:<组>`（由入口调用表划分）、`item:<类别>`（由 SetDefaults 字段分类）、`methods:<Type>`（其余方法目录）。

## 状态推断（不猜）
- 叶等级：有 Lean 模块 → transcribed；RELEASE.json + `root-review/REVIEW.md` 判 ACCEPT* → verified；再加上 Main/Lean4Terria 的 import 闭包里有别的文件导入并点名调用 → wired；`accepted.json` 有记录 → accepted。已接线但没复核的标 `wired-unverified`，等级仍是 transcribed。找不到模块的叶目录（审计/宿主目录）为 unknown。
- 条目只有在某个叶的覆盖记录列出它时才升级：覆盖记录 = `.lake/registry/leaf-coverage.auto.json`（子代理从各叶文档整理，带 path:line 出处）+ 本目录 `leaf-coverage.json`（人工覆盖，逐字段优先，必须写 why）。`itemsAspect`（例如 weapon-stats 只覆盖数值）不提升状态。
- 没有覆盖记录的叶，其文档里点名的方法标 unknown（mentioned-only），不当作已覆盖。
- 正在进行：ASSIGNMENTS.md 里最后一次提到该模块的那一行含 已派/进行中/新派/排队/补/待复核/RELEASED 等（「已补」除外），或 side-session notes 里有未被 RELEASED 取代的 WIP 笔记。

## M1 标记（`m1.json`）
true 的来源：显式列表（EoC、随从、可在 EoC 前入住的城镇 NPC、雨天 NPC、地精）、刷怪叶语料里实际出生的 netID、显式物品内部名、M1 物品射出的投射物、M1 系统家族。其余为 `unknown`，只有明确不在路线上的（King Slime）标 false。

## 派工规则（`next_leaves.py`）
见脚本头注释：按家族打包、只派 M1、依赖来自头方法的 IL 调用（小的私有辅助方法随模块转写，≥300 条指令且被 ≥3 个家族需要的单独成前置模块，被叶提及但无覆盖记录的列为“开工前核对”）、进行中的叶正在转写同一 AI 时整个家族暂缓、特殊种子专用方法不算依赖。
