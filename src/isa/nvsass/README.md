# nvsass — Unified NVIDIA SASS Shader ISA

`src/isa/nvsass/` (`:isa.nvsass`) unifies NVIDIA's SASS shader architectures into a multi-model ISA family selected at build time via `XSPE_NVSASS_MODEL`, mirroring [`src/isa/nvmme/`](../nvmme/README.md).

## Models

- `sm53` (`model/sm53.lisp`): Maxwell 2nd-gen (Tegra X1 / GM20B) — 64-bit encodings with 3-instruction control words
- `sm86` (`model/sm86.lisp`): Ampere (GA10x / Tegra239 GA10F) — 128-bit encodings, uniform datapath, tensor MMA, SPH v4, DocumentSASS cost model `nvsass-sm86`
- `sm89` (`model/sm89.lisp`): Ada Lovelace (SM89) — 128-bit encodings, uniform datapath, FP8 QMMA, SPH v4, DocumentSASS cost model `nvsass-sm89`

Per-model CMake file lists `XSPE_NVSASS_<MODEL>` are generated from `model/*.lisp` and tested independently in [`tests/isa/nvsass/tests.cmake`](../../../tests/isa/nvsass/tests.cmake).

## Shared DocumentSASS Cost Layer

`cost.lisp` provides a single shared scheduling and latency query API over `:isa.nvsass` cost models (`nvsass-default-cost-model`, `nvsass-mnemonic-base`, `nvsass-op-sets-of`, `nvsass-op-class`, `nvsass-op-pipe`, `nvsass-insn-cost`, `nvsass-insn-cost-units`, `nvsass-pair-latency`, and `nvsass-pipeline-occupancy`).

## Roadmap

1. **Scaffold & shared cost query layer** (current): package, model descriptors, `nvsass-model-*` compile-time dispatch helpers, and shared DocumentSASS queries.
2. **Consolidation of `sm53`, `sm86`, `sm89`**: merge warp state, instruction definitions, encodings, semantics, and assemblers into `src/isa/nvsass/` and retire the standalone directories once callers migrate.
3. **Full DocumentSASS SM expansion**: add remaining SM75..SM121 instruction tables and scheduling latency models.
