# Lean4Terria 交接

**2026-12-28 暂停开发。** 两个仓库均以 `pause-2026-12-28` 标记本次快照。主仓库存放源码与构建脚本，[验证资料库](https://github.com/lyw-ops/Lean4Terria-archive)保留对照工具、用例和历史报告。此次归档核对了文件内容，没有重新构建或验收游戏。

## 继续开发时从哪里开始

1. 在新的工作目录中检出源码，按 [README](README.md) 准备工具链和本机 Steam 安装。原先的兼容链接、磁盘监控和会话轮换配置已停用。
2. 先读 [M1 里程碑](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/MILESTONE-M1.md)、[模块分工与复核结论](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/ASSIGNMENTS.md)和[接线记录](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/SOCKET-REQUESTS.md)。进度表按当时的生成日期解读，旧任务分派均已暂停。
3. 11 月最后一次交接记录显示，S07 已留出接入区域，需先核对实际接入情况。ProjAiStyle14、WavyCaves 与 IceBiome、NpcAiStyle64 的复核附有保留意见。继续前先读各模块的报告，再检查入口调用和回归测试。
4. 验证资料的 `evidence/` 对应原先的 `.lake/`。历史脚本可能依赖本机路径和未收录的文件，复测需要重新准备环境并采集数据。请勿用旧副本覆盖现有源码或构建目录。

```sh
git clone https://github.com/lyw-ops/Lean4Terria.git
git clone https://github.com/lyw-ops/Lean4Terria-archive.git
```

11 月的[历史交接记录](docs/history/HANDOFF-archive-2026-11.md)保留了早期版本的决定和验证范围，已清理本机标识。下文的协作流程和验收版本均为历史记录。

## 项目定位

用 Lean 4 手工复现《泰拉瑞亚》的趣味测试，对照基准是**桌面版 1.4.5.8 普通难度（Classic）**，存档格式 326。面向想试玩的玩家和想读 Lean 源码学原版机制的读者。先把游戏做好；tModLoader 接入、Mod 打包和 Steam 创意工坊发布留到后续阶段。

## 实现规则

- **玩法和数值以原版程序为准。** 机制先查 [官方 Wiki](https://terraria.wiki.gg/)；数值、触发条件、更新顺序、边界行为以同版本原版实现与实测为准。Wiki 与程序不一致时记录版本与复现条件，按程序实现。液体也按原版处理，不留项目自创规则。
- **逐段手工转译原版 C#（CIL）。** 保留影响玩法的计算、分支、随机数调用和更新顺序；用相同初始状态、输入和随机流在私有 Mono 宿主里逐位对照原版（浮点按 bits 比），再从正常游戏入口确认玩家看到的效果。适配、未覆盖分支和验证范围写进 REPORT。
- **素材只用原版。** 贴图、UI、字体、音效从本机 Steam 安装的 XNB 读取；缺失时提示安装并停止启动。试玩包只放应用与许可文件。
- **UI 照原版桌面版。** 世界选择、地图（小地图/叠加/全屏、Tab/M、拖动缩放）等的布局、点位和键鼠行为逐项核对。
- **Steam 安装和真实存档只读。** 私有副本一律 `cp -c -p` 克隆；采集前后核对哈希。

## 协作方式

- **Root 大脑**（Claude 桌面会话）：拆里程碑、派工、复核、提交。提交和推送只由 Root 按用户指示做；其他会话不 commit、push、reset、clean、切分支，不删证据，大文件删除先报告用户。
- **主会话 A**（世界、NPC、时间、入口）独占共享文件；**主会话 B**（玩家动作、投射物池、光照、角色绘制）只写自己的胶水文件和 `B-ZONE` 挂接区，经 SOCKET-REQUESTS 申请挂接点。细则见 OWNERSHIP.md。
- **叶会话**：只写新的 `Lean4Terria/Original<Name>.lean`（+同名子目录）和 `.lake/original-<slug>/`，按 LEAFKIT.md 走 `lk il → capture → build/replay → negatives → release → verify`。没过 Root 复核的叶不接线；有 notes 的按 notes 接。
- **派工规则**：按行为家族拆模块（一个 aiStyle + 它驱动的 NPC，或一段相邻的世界生成 pass）；M1 路线优先；机械类用 Sonnet、首领/复杂 AI 用 Opus；整数逻辑单架构 + 约 10 个负控，浮点密集双架构 + 约 15 个负控；叶会话每个只做 1–2 个模块，交付后收尾。
- **构建**：共享构建/测试/打包一律 `lockf -k .lake/root-brain/build.lock <命令>`；私有构建在各自 `.lake/<私有目录>`，不需要锁。开工前看 `.lake/root-brain/DISK-STATUS`（CRITICAL 不开工）。
- **交接**：新会话先读本文件和下面的状态链接；会话内的长记录写进自己叶目录的 WIP/REPORT 或 side-session notes，不再往本文件追加流水账。用户说「做完这块再暂停」时只推进指定范围。

## 历史清单与工具

- [STATUS.md](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/STATUS.md)：全游戏清单的一页摘要（各家族完成度、M1 缺口 Top 20、正在进行的模块），由脚本生成。
- [ASSIGNMENTS.md](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/ASSIGNMENTS.md)：叶模块分派账本和复核结论。
- [OWNERSHIP.md](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/OWNERSHIP.md)：A/B 文件归属、挂接区、构建锁。
- [MILESTONE-M1.md](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/MILESTONE-M1.md)：当前里程碑「新建世界 → 第一周 → 克苏鲁之眼」。
- [LEAFKIT.md](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/LEAFKIT.md)：叶会话标准流程与 Root 复核。
- [SOCKET-REQUESTS.md](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/root-brain/SOCKET-REQUESTS.md)：B 的挂接点申请；`DISK-STATUS`：磁盘状态。

历史清单生成命令依赖未收录的原始数据，详见[脚本说明](scripts/registry/README.md)。

```sh
python3 scripts/registry/export_tables.py     # 原版 ID 表/方法清单（私有 Mono 宿主，arm64 与 x86_64 必须逐字节一致）
python3 scripts/registry/build_registry.py    # 重建 .lake/registry/registry.json 和 STATUS.md
python3 scripts/registry/next_leaves.py -n 8  # 下一批建议模块 → .lake/registry/next-batch.md
```

## 最近验收版本

**v3.33.0**（紧凑世界路线）接上丛林蜥蜴和飞蛇：与 1.4.5.8 原版对照 9,360 帧位移、变形、碰撞和动画，384 组神庙刷新率与上限一致；掉落表直接读原版。Lean 全套回归通过，打包版实测自然刷新、Save & Exit 续读、F5 保存重开、低血量档击败与掉落。刷新位置和随机流按紧凑世界适配；液体与异常状态、部分特效、旗帜和蜥蜴蛋宠物待接入。[对照结果](https://github.com/lyw-ops/Lean4Terria-archive/blob/pause-2026-12-28/evidence/temple-enemies/1.4.5.8/compare.log)

更早的版本（v3.27–v3.32：世界选择与地图、毁灭者、机械骷髅王、世纪之花、神庙与石巨人）和地牢入口仪式、原版小世界对照记录见归档。原版路线（Original*）各叶的验收结论以 ASSIGNMENTS.md 和各叶 `root-review/REVIEW.md` 为准。

[试玩说明](README.md) · [开发路线图](docs/roadmap.md) · [原版世界说明](docs/original-world.md)
