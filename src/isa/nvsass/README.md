# nvsass — Unified NVIDIA SASS Shader ISA

`src/isa/nvsass/` (`:isa.nvsass`) unifies NVIDIA's SASS shader architectures into a multi-model ISA family selected at build time via `XSPE_NVSASS_MODEL`, mirroring [`src/isa/nvmme/`](../nvmme/README.md).

## Models

- `sm53` (`model/sm53.lisp`): Maxwell 2nd-gen (Tegra X1 / GM20B) — 64-bit encodings with 3-instruction control words
- `sm86` (`model/sm86.lisp`): Ampere (GA10x / Tegra239 GA10F) — 128-bit encodings, uniform datapath, tensor MMA, SPH v4, DocumentSASS cost model `nvsass-sm86`
- `sm89` (`model/sm89.lisp`, `sm89-*.lisp`, `gen/sm89-enc.lisp`): Ada Lovelace (SM89) — full 128-bit instruction set, warp execution state, assembler, runtime encoder, and DocumentSASS cost model `nvsass-sm89` (consolidated from retired `src/isa/sm89/`)

Per-model CMake file lists `XSPE_NVSASS_<MODEL>` are generated from `model/*.lisp` and tested independently in [`tests/isa/nvsass/tests.cmake`](../../../tests/isa/nvsass/tests.cmake).

## Shared DocumentSASS Cost Layer

`cost.lisp` provides a single shared scheduling and latency query API over `:isa.nvsass` cost models (`nvsass-default-cost-model`, `nvsass-mnemonic-base`, `nvsass-op-sets-of`, `nvsass-op-class`, `nvsass-op-pipe`, `nvsass-insn-cost`, `nvsass-insn-cost-units`, `nvsass-pair-latency`, and `nvsass-pipeline-occupancy`).

## Roadmap

1. **Scaffold & shared cost query layer** (done): package, model descriptors, `nvsass-model-*` compile-time dispatch helpers, and shared DocumentSASS queries.
2. **SM89 consolidation** (done): moved `src/isa/sm89/` encodings, semantics, warp executor, assembler, and emitter into `src/isa/nvsass/` and retired `src/isa/sm89/`.
3. **SM86 & SM53 consolidation**: merge remaining warp states, instruction definitions, encodings, semantics, and assemblers from `src/isa/sm86/` and `src/isa/sm53/` into `src/isa/nvsass/` and retire the standalone directories.
4. **Full DocumentSASS SM expansion**: add remaining SM75..SM121 instruction tables and scheduling latency models.
