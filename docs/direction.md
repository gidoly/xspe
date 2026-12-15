<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Direction

## Index

* [The goal](#the-goal)
* [What the solver covers](#what-the-solver-covers)
* [Examples of the aim](#examples-of-the-aim)
* [Contextual semantic optimisations](#contextual-semantic-optimisations)
* [Principles](#principles)
* [Layers the user sees](#layers-the-user-sees)
* [Accuracy: hle, mle and lle](#accuracy-hle-mle-and-lle)
* [Costs paid at build time](#costs-paid-at-build-time)
* [Searches that resume](#searches-that-resume)
* [For contributors](#for-contributors)

Where xspe is going, as the maintainer set it out. [why.md](why.md) says
what xspe gives today and [design.md](design.md) the decisions it is built
on; this page says what the work is for. Each section marks what is in the
tree and what is direction: an item marked direction is not done.

## The goal

One unified, universal recompiler. Its targets are not CPU/GPU pairs: they
are any compute or behaviour resource a system has, as a guest and as a
host. Every guest/host pairing is filled automatically from the
descriptions, with no recompiler of its own for any pair.

## What the solver covers

The solver places and translates work, and it also solves for behaviour.
Each line says what is in the tree today; the rest is direction.

| Resource or behaviour | In the tree | Direction |
|---|---|---|
| CPU instruction sets | the generic matcher and search ([isel.md](isel.md), [meta.md](meta.md)); the pairs [rec.md](rec.md) lists | every ISA on every ISA (an A64 guest on x86-64, as the PowerPC is today) |
| GPU command sets and shaders | the RSX, the GS and others on Vulkan and raw GPU hosts ([gfx.md](gfx.md), [shade.md](shade.md)) | every GPU on every GPU host |
| Host calls, waits and dispatching | host APIs as command ISAs; the solver orders the calls and chooses for each wait a block, a helper thread, a fiber or interleaved polls ([hostisa.md](hostisa.md)) | the same for every host API |
| Thread models | guest threads on one machinery, `src/core/sched` | the solver chooses the model for each build: native threads, fibers, semi-threads, cooperative scheduling and others |
| Syscalls and `defhost` | host interfaces declared with `defhost` and implemented by resolutes ([ctil.md](ctil.md)) | a resolute that is mostly host calls becomes a command ISA the solver plans |
| ABIs, thunks and hooks | ABI-aware argument places for hooks (`hook-layout`, [design.md](design.md), "Hooking is shared"); the solver follows an import thunk's GOT load ([relaxations.md](relaxations.md)) | dethunking and ABI-aware contexts as solver strategies for every pair |
| NPUs, TPUs, DMA engines, crypto engines, DSPs | the TPU v1 described as an ISA (`src/isa/tpu`); the pass planner's open capability tags for these domains (`src/core/passplan.lisp`) | each one a host the solver places work on, when it pays |
| Fixed-function units as arithmetic units | none | a raw video or texture unit used for arithmetic: a bilinear filter unit computes weighted sums, chosen when the transfer cost is low enough and the solver proves the result and the gain |
| Batching and SIMD | none in general | the solver splits work into batches and makes it SIMD by itself, with no tiling written into a description. The model case is the PS3's PPU and SPUs: x86-64 vector code on a PS3 almost at native speed. Not done |

## Examples of the aim

Direction, not support: these pairings show how wide "any to any" is
meant. None of them runs today, and the table above says what does.

* **Any ISA on any ISA**: Malbolge -> 6502, x86 -> UNIVAC 1100,
  PowerPC -> CDC 6600-series, SPARC64 -> CRAY-1, x86 -> CUDA,
  CUDA -> x86.
* **Any system on any system**: Atari 2600 -> Commodore 64, NEO-GEO ->
  PS2, Zeebo -> Atari 7800, PS1 -> Mac Quadra 800. A hand-written
  emulator has shown that last pairing at 30 frames a second with
  UltraHLE-like techniques; xspe gets part of such techniques today
  through its superoptimisation ([meta.md](meta.md)), not all of them.

## Contextual semantic optimisations

This is the solver's strategy. The solver is given two things about each
object (a buffer, a register, a guest region, a host call, a thread, a
wait, a unit of an accelerator):

* its **context**: what it is used for (who writes it, who reads it, how
  often, from which memory);
* its **semantics**: what that use means (the bytes a consumer must see,
  the order it must see them in, what may be skipped).

From these, the solver derives its strategies. A strategy is derived once,
in the shared core, and every backend gets it, whatever resource it is: the
backends of today and the many more to come.

The buffer plan (`src/core/bufplan.lisp`) is one small example in the
tree. A backend declares its memories, its rates and its buffers' facts;
the solver chooses for each flow a strategy (`:elide`, `:alias`, `:import`,
`:write-in-place`, `:shadow`, `:defer`, `:convert`, `:target`) and the
backend keeps only the branch the plan chose. No backend writes a zero-copy
path by hand.

## Principles

* **Fold the hand-written parts into the solver.** The hand-written pair
  recompilers and the manual tilers and lifters of `src/isel/` become the
  generalised solver's work, one at a time, each step proved to give the
  same result (`docs/todo/isel.md`, "Recompiler strategies").
* **The core stays general.** The core names no vendor, no GPU family and
  no kind of accelerator.
  A vendor's quirks are a backend's weights and facts: numbers, not code
  paths. An example: the native screen format is preferred (UBWC on
  Adreno) because the backend prices it lower, not because a branch names
  Adreno.
* **Glue waste is the solver's to remove.** Copies, conversions and moves
  between two parts are removed by the generic solver, never by a hack for
  one target.
* **The build never looks at a game** ([meta.md](meta.md), "A general
  recompiler"). Rules come from the descriptions alone.

## Layers the user sees

| Layer | In the tree | Direction |
|---|---|---|
| Preconfigured machines: the user picks "PS3" and does not wire the PPU, the six SPUs and the RSX by hand | each machine of `src/sys` with its processors, chosen with `XSPE_MACHINE` or in the kit builder ([machines.md](machines.md), `tools/gui`) | every machine preconfigured so |
| An OS-specific contextual acceleration layer | the shared hooks (`src/core/hook.lisp`, [design.md](design.md), "Hooking is shared") and the HLE areas, such as the PS1 BIOS HLE (`src/sys/ps1/bios`) | the solver uses each such layer as context |
| A known ABI beforehand (commercial games on most consoles share one ABI) | each platform names its ABI for its hooks (`hook-layout`); the platform's rules given to the solver as facts ([relaxations.md](relaxations.md)) | the ABI as context for every strategy, not only for hooks |

## Accuracy: hle, mle and lle

Accuracy is a choice of the build: `hle`, `mle` or `lle` (`XSPE_MODE`;
[design.md](design.md), "HLE, MLE and LLE", gives what each one is for).
In the tree: the three modes as build switches, and a friendly accuracy
selector (**Fast (HLE)**, **Balanced (MLE)**, **Accurate (LLE)**) in the
kit builder (`tools/gui`) that reads each machine's supported modes from
its `machine.cmake` and maps them to `XSPE_MODE` and its relaxations
([relaxations.md](relaxations.md)).

## Costs paid at build time

Each cost that can move to build time moves there: the search, the proofs,
the tables, the cost models and the facts of the building system
([meta.md](meta.md), "Build time pays, run time does not"). The run time
only matches what the build proved. This is in the tree for the pairs that
[rec.md](rec.md) lists, and it is the rule for every new strategy.

## Searches that resume

Direction. As the solver takes on more, ctil's solve times grow from
minutes to hours, and for heavy systems perhaps days. A search therefore
must be restartable: a user runs it at an effort they choose, keeps the
result, and later resumes it to find more gains (each one smaller than the
last). The rule cache ([meta.md](meta.md), "Rule cache"), keyed by the
inputs of a rule set, is the start of this; a search that resumes from
its own state at a higher effort is not done.

ctil's own speed still matters: ctil builds the final executable for a
pair such as (PPU + SPU) -> (x86-64 + i915), and each hour it saves is an
hour of search a user gets back.

## For contributors

* Do not write a path for one backend, one pair, one vendor or one
  accelerator. Write the context and the semantics, and let the solver
  choose.
* A vendor's quirk is a fact or a weight of its backend.
* A hand-written tiler, lifter or emitter that a pull request touches is a
  candidate to fold into the solver; say so in the pull request.
* Mark what is direction as direction in a document; do not describe it
  as done.
