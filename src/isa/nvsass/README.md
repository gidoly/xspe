# nvsass — Unified NVIDIA SASS Shader ISA

`src/isa/nvsass/` (`:isa.nvsass`) unifies NVIDIA's SASS shader architectures into a multi-model ISA family selected at build time via `XSPE_NVSASS_MODEL`, mirroring [`src/isa/nvmme/`](../nvmme/README.md).

## Models

- `sm53` (`model/sm53.lisp`): Maxwell 2nd-gen (Tegra X1 / GM20B) — 64-bit encodings with 3-instruction control words
- `sm75` (`model/sm75.lisp`, `cost/sm75.lisp`): Turing (TU10x) — 128-bit instructions, uniform datapath, tensor MMA, DocumentSASS cost model `nvsass-sm75`
- `sm80` (`model/sm80.lisp`, `cost/sm80.lisp`): Ampere (GA100) — 128-bit instructions, TF32/BF16/FP64 MMA, DocumentSASS cost model `nvsass-sm80`
- `sm86`, `sm87` (`model/sm86.lisp`, `model/sm87.lisp`, `sm86-*.lisp`, `gen/sm86-enc.lisp`): Ampere (GA10x / GA10F / Orin) — full 128-bit instruction set, warp execution state, assembler, SPH v4 host interface, and DocumentSASS cost model `nvsass-sm86`
- `sm89` (`model/sm89.lisp`, `sm89-*.lisp`, `gen/sm89-enc.lisp`): Ada Lovelace (SM89) — full 128-bit instruction set, warp execution state, assembler, runtime encoder, and DocumentSASS cost model `nvsass-sm89`
- `sm90`, `sm90a` (`model/sm90.lisp`, `model/sm90a.lisp`, `cost/sm90.lisp`): Hopper (GH100) — WGMMA, TMA, DPX, DocumentSASS cost model `nvsass-sm90`
- `sm100`, `sm100a`, `sm100f`, `sm103`, `sm103a`, `sm103f`, `sm110`, `sm110a`, `sm110f`, `sm120`, `sm120a`, `sm120f`, `sm121`, `sm121a`, `sm121f` (`model/sm1*.lisp`, `cost/sm1*.lisp`): Blackwell family DocumentSASS models (`nvsass-sm100`, `nvsass-sm103`, `nvsass-sm110`, `nvsass-sm120`)

Per-model CMake file lists `XSPE_NVSASS_<MODEL>` and `XSPE_NVSASS_ALL_COSTS` are generated from `model/*.lisp` and `cost/sm*.lisp`, and tested in [`tests/isa/nvsass/tests.cmake`](../../../tests/isa/nvsass/tests.cmake).

## Shared DocumentSASS Cost Layer

`cost.lisp` provides a single shared scheduling and latency query API over all 9 `:isa.nvsass` DocumentSASS cost models (`nvsass-default-cost-model`, `nvsass-mnemonic-base`, `nvsass-op-sets-of`, `nvsass-op-class`, `nvsass-op-pipe`, `nvsass-insn-cost`, `nvsass-insn-cost-units`, `nvsass-pair-latency`, and `nvsass-pipeline-occupancy`).

## Roadmap

1. **Scaffold & shared cost query layer** (done): package, model descriptors, `nvsass-model-*` compile-time dispatch helpers, and shared DocumentSASS queries.
2. **SM89 consolidation** (done): moved `src/isa/sm89/` into `src/isa/nvsass/` and retired `src/isa/sm89/`.
3. **SM86 consolidation** (done): moved `src/isa/sm86/` into `src/isa/nvsass/` and retired `src/isa/sm86/`.
4. **DocumentSASS SM75..SM121f expansion** (done): moved all DocumentSASS cost models from `src/isa/cuda/cost/` into `src/isa/nvsass/cost/` and added model descriptors for SM75..SM121f.
5. **SM53 consolidation & SIDL encoding tables**: merge `src/isa/sm53/` shader ISA into `src/isa/nvsass/` and wire full SM75..SM121f instruction encoding tables.
