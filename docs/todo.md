<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Open work and open decisions

Items that are known and not done yet, each with what to do and why, split by area. When an item is done,
remove it from its area file and say so in the commit that does it. `tools/ci/todo-sync.py` cross-checks
and syncs these pages against GitHub or Forgejo (`git.scarletnx.dev`) issues and local links.

For active phase ordering, non-overlapping file ownership, and active/parked PR tracking, see [docs/plan.md](plan.md) and [#2098](https://github.com/scarletnx/xspe/issues/2098).

| Area | File | Sections covered |
|---|---|---|
| ISAs | [docs/todo/isa.md](todo/isa.md) | [Hexagon](todo/isa.md#hexagon), [Xtensa](todo/isa.md#xtensa), [CDC](todo/isa.md#cdc), [Older open questions](todo/isa.md#older-open-questions), [Classic MAME CPUs](todo/isa.md#classic-mame-cpus), open isa issues |
| Instruction selection & recompilers | [docs/todo/isel.md](todo/isel.md) | [The bus](todo/isel.md#the-bus), [The CPU shader path (grvx64)](todo/isel.md#the-cpu-shader-path-grvx64), [Frames and the guest stack](todo/isel.md#frames-and-the-guest-stack), [Shared hooks: left when sce-hooks stopped (2026-12-10)](todo/isel.md#shared-hooks-left-when-sce-hooks-stopped-2026-12-10), [MIPS -> x86-64 recompiler flaws (branch mips-flaws, stopped 2026-12-11)](todo/isel.md#mips---x86-64-recompiler-flaws-branch-mips-flaws-stopped-2026-12-11), [Recompiler strategies](todo/isel.md#recompiler-strategies), open isel issues |
| GPUs, shaders & presentation | [docs/todo/gpu.md](todo/gpu.md) | [grv on i915](todo/gpu.md#grv-on-i915), [Windows and present](todo/gpu.md#windows-and-present), [Dynamic builds](todo/gpu.md#dynamic-builds), open gpu issues |
| Host platforms, input, media & Android | [docs/todo/host.md](todo/host.md) | [Command ISAs and the frame](todo/host.md#command-isas-and-the-frame), [Input paths](todo/host.md#input-paths), [Media](todo/host.md#media), [Android](todo/host.md#android), [a32 host](todo/host.md#a32-host), open host issues |
| Machines & system HLE/LLE | [docs/todo/sys.md](todo/sys.md) | [PS5](todo/sys.md#ps5), [Horizon IPC: hand declarations against the dumps](todo/sys.md#horizon-ipc-hand-declarations-against-the-dumps), [Switch lle](todo/sys.md#switch-lle), [Q35](todo/sys.md#q35), [MAME oracle coverage](todo/sys.md#mame-oracle-coverage), open sys issues |
| Transpiler & tools | [docs/todo/tools.md](todo/tools.md) | [ctil](todo/tools.md#ctil), [xcc](todo/tools.md#xcc), open tools issues |
| Archive | [docs/todo/archive.md](todo/archive.md) | Closed and not-planned issues (one-line summaries) |
