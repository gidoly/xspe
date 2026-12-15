# src/isa/mtl: Metal 4 GPU host ISA

This directory describes the Apple Metal 4 API as a host ISA acting on
`src/core/gfx/gfx.lisp`, mirroring `src/isa/vk/` for the `MTLGPUFamilyMetal4`
baseline (`Apple7` and later, `[MTLFST]` Footnote 1).

## Core files

- `package.lisp`, `files.cmake`: `ISA.MTL` package and build load order.
- `registry.lisp`, `limits.lisp`, `model/apple{7..11}.lisp`: compile-time
  SDK lookup tables, LP64 struct layouts, build-time limit/feature
  folding (`mtl-limit`, `mtl-feature`, `mtl-family`), and Apple GPU
  `defmodel` definitions.
- `layout.lisp`, `arena.lisp`: flat LP64 C bridge structs (`:desc`) for
  Objective-C descriptor classes and the fixed byte buffer `mtl-arena`
  (`mtl-alloc`, `mtl-set`, `mtl-read`, supporting 32-bit `float` and
  64-bit `double`).
- `defmtl.lisp`: `defmtl` command specification form, `mtl-model`
  reference interpreter, canonical <-> Metal enum maps (including reversed
  `MTLWinding` and `MTLColorWriteMask`), and `defmodel` helpers for
  `MTLStorageMode`, programmable blending, and `MTLResidencySet`.
- `sem.lisp`: Metal 4 dynamic encoder state, TBDR render pass load/store
  actions, `MTL4ArgumentTable` buffer/texture/sampler slots, residency,
  and draw/dispatch commands.
- `pipe.lisp`: split state baking for `MTLRenderPipelineState` and
  `MTLDepthStencilState` so depth/stencil changes avoid pipeline switches.
- `sem-mtl4.lisp`, `sem-render.lisp`, `sem-compute-blit.lisp`, `sem-device.lisp`:
  complete declarative `defmtl` semantics across all 457 Metal 3 and Metal 4
  commands (command allocators, command buffers, encoders, compute/blit/mesh/tile
  work, stage bindings, residency sets, synchronisation, sparse tiles, and
  `MTLDevice` creation and capability queries).
- `cost.lisp`: `:role :gpu` cost classes, `mtl-state-change-plan`,
  `mtl-op-plan`, and `mtl-op-case`.
- `format.lisp`: maps `src/core/texfmt.lisp` formats to `MTLPixelFormat`
  and `MTLVertexFormat` (with LSB-to-MSB packed layout handling,
  `Depth32Float_Stencil8` fallback for `D24S8`, and native ASTC/BC).
- `host.lisp`, `emit.lisp`, `sampler.lisp`: `defhost` declarations,
  reference trace (`*mtl-trace*`), and static-Lisp run-time emitters
  (including binary Metal IR library loading via `newLibraryWithData:error:`).

## Generation (`tools/mtlgen/`) and limits (`cmake/mtllimits.cmake`)

- `tools/mtlgen/mtlgen.c`: parses Metal 3 and Metal 4 headers from
  `[MTLSDK]` into `gen/{enums,types,structs,cmds}.lisp` (`-DXSPE_REGEN=ON`).
- `tools/mtlgen/limits.cmake`: generates `gen/limits.lisp` and
  `gen/formats.lisp` from `[MTLFST]` (23 October 2026).
- `XSPE_MTL_LIMITS=device|spec`: runs `cmake/mtldevice.m` on Metal 4
  hardware or emits pinned `[MTLFST]` tables for `XSPE_MTL_FAMILY`.

## Validation (`tests/isa/mtl/`)

- `mtl_registry`, `mtl_models`, `mtl_layout`: validate generated SDK
  tables, family models, and LP64 C struct layouts against `<Metal/Metal.h>`.
- `mtl_limits`, `mtl_limits_fold`, `mtl_limits_spec`, `mtl_limits_device`:
  validate constant folding and hardware/spec limits.
- `mtl_sem`, `mtl_cost`, `mtl_emit_sem`: validate `defmtl` semantics,
  pipeline/depth-stencil splitting, and cost selection.
- `mtl_trace` (and `mtl_trace_ecl` under `XSPE_ECL_ORACLE=ON`): lowers
  the emitter via `ctil --emit` against a generated C trace resolute.
- `mtl_fmtdiff`: verifies texel, vertex-element, and write-back format
  plans against canonical `texfmt-texel` values.
