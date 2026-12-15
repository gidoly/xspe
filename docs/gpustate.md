# Raw GPU state shadowing, batching and fast-clear metadata

## Index

* [Overview](#overview)
* [Hardware state profiles and context-roll elimination](#hardware-state-profiles-and-context-roll-elimination)
  * [Compile-time planners and draw reordering](#compile-time-planners-and-draw-reordering)
  * [Zero-allocation C99 runtime shadow](#zero-allocation-c99-runtime-shadow)
* [Fast-clear and compression metadata state machine](#fast-clear-and-compression-metadata-state-machine)
  * [Built-in backend profiles](#built-in-backend-profiles)
  * [Bounded soundness verification](#bounded-soundness-verification)
* [Presenter wiring](#presenter-wiring)
* [Tests](#tests)

## Overview

Raw GPU back ends driven directly over kernel interfaces (`amdgpu`, `adreno`, `i915`, `d3dkmt_nv`, `mali`, `rsx`) do not hand-code per-backend register deduplication, context-roll avoidance, draw-batch grouping, or fast-clear resolve tables. `src/core/gfx/gpustate.lisp` lifts those strategies into shared declarative `core` machinery so every raw GPU back end inherits them by declaring its hardware facts once:

1. **`define-gpu-state-profile`** declares state groups, register/method slot counts, emission classes, hardware context-roll / pipeline-stall flags, stall and write costs, IB-reset clobber masks, and command-batching rules.
2. **`define-gpu-meta-profile`** declares colour and depth/stencil compression and fast-clear capabilities, clear-value restrictions, bounded clear tables, and minimal per-consumer resolve/decompress transitions.

Both layers provide compile-time Lisp planners/verifiers and static-subset, Data-Oriented runtime structures (`gpustate-shadow`, `gpustate-batch`, `gpumeta-table`) that `ctil` lowers directly to zero-allocation C99 using `u32` indices, `0 = invalid/empty`, and explicit upper bounds.

## Hardware state profiles and context-roll elimination

```lisp
(define-gpu-state-profile :rdna
  :architecture :imr
  :context-roll-depth 8
  :batch-rules (:max-ib-dwords 16384 :coalesce-contiguous-regs t :reorder-window 16 ...)
  :groups ((:render-target :id 0 :slots 8 :class :context-reg :rolls-context t :stall-cost 45 :write-cost 4 ...)
           (:sh-constants  :id 8 :slots 8 :class :sh-reg      :rolls-context nil :stall-cost 0 :write-cost 2 ...)))
```

Each state group declares whether mutating a slot forces a hardware context roll or pipeline stall (`:rolls-context t`) versus a cheap shader-register / push-constant / descriptor update (`:rolls-context nil`). Command-batching rules capture whether contiguous dirty register offsets coalesce into a single packet (`:coalesce-contiguous-regs`), maximum IB length, inline-constant thresholds, and the hazard-safe draw reordering window.

### Compile-time planners and draw reordering

- `gpu-state-diff` computes the minimal dirty group bitmask, dirty word count, coalesced packet count, whether a context roll is triggered, and write/stall costs between two state snapshots.
- `gpu-state-batch-plan` simulates a draw stream comparing naive full state emission against shadowed emission, reporting exact writes, context rolls, packets, and cost saved.
- `gpu-state-reorder-draws` reorders hazard-free independent draws within `:reorder-window` to group compatible context-rolling states while preserving every RAW, WAR, and WAW resource dependency as well as IB breaks, barriers, and external state clobbers.
- `gpu-state-verify-reorder` independently verifies that a reordered draw stream is a valid permutation preserving every resource hazard and fence boundary.

### Zero-allocation C99 runtime shadow

`define-gpustate-rt-profile` bakes a declarative profile into a static-subset `gpustate-profile-rt` initialiser with zero runtime dispatch. At run time:

- `gpustate-shadow-init`, `gpustate-reset-ib`, and `gpustate-clobber-mask` manage validity across IB boundaries and external compute/blit clobbers.
- `gpustate-set-slot`, `gpustate-set-group1`, `gpustate-set-group2`, `gpustate-set-group4`, and `gpustate-set-group` stage register words, deduplicating unchanged values against committed hardware state (`hw-vals`) via 128-bit `slot-valid` / `slot-dirty` masks.
- `gpustate-emit-dirty` commits dirty words, returns the dirty group bitmask for packet emission, and tracks exact `gpustate-writes-saved` and `gpustate-rolls-saved`.
- `gpustate-batch-add-draw` and `gpustate-batch-order` perform zero-allocation hazard-safe draw-batch state grouping on `u32` resource masks.

## Fast-clear and compression metadata state machine

`define-gpu-meta-profile` declares per-backend colour and depth compression and fast-clear rules, baked into a `gpumeta-profile-rt` lookup table by `define-gpumeta-rt-profile`.

Per-surface slots in `gpumeta-table` follow the `0 = invalid` convention (handles `1..63`) and transition cleanly across `+gm-state-uncompressed+`, `+gm-state-compressed+`, `+gm-state-fast-cleared+`, and `+gm-state-zbc-cleared+`:

- `gpumeta-on-clear` decides whether a clear is a zero-bandwidth metadata fast-clear (`+gm-act-meta-fast-clear+`) or falls back to a full shader/BLT clear (`+gm-act-fallback-clear+`) when partial (`full-rect = 0`), non-compressible/linear, outside `0.0/1.0` on `:zero-one-only` hardware, or overflowing a bounded ZBC table.
- `gpumeta-on-use` selects the minimal transition (`+gm-act-none+`, `+gm-act-fast-clear-color-update+`, `+gm-act-partial-resolve+`, `+gm-act-full-resolve+`, or `+gm-act-decompress+`) for each consumer (`:render-target`, `:texture-sample`, `:compute-read`, `:compute-write`, `:cpu-readback`, `:scanout`, `:copy-src`, `:copy-dst`), respecting per-surface format/modifier flags (`+gm-flag-sample-comp+`, `+gm-flag-scanout-comp+`) and never issuing redundant resolves.

### Built-in backend profiles

| Profile | Architecture | Roll / stall model | Colour metadata | Depth metadata |
|---|---|---|---|---|
| `:rdna` | IMR (8-deep context FIFO) | `SET_CONTEXT_REG` rolls; `SET_SH_REG` / `SET_UCONFIG_REG` zero-roll | `DCC` + `CMASK` (arbitrary clear-color reg, partial resolve on DCC scanout) | `HTILE` (0/1 fast-clear, full resolve on sample) |
| `:adreno` | TBDR | PM4 `TYPE4` context vs `TYPE7` / HLSQ state | `UBWC` (tile fast-clear, direct UBWC sample/scanout, decompress on CPU/non-UBWC) | `LRZ` (arbitrary depth clear, resolve on sample) |
| `:i915` | IMR | `PIPELINE_SELECT` / `STATE_BASE_ADDRESS` / `3DSTATE_*` stall vs push constants | `CCS_E` / `CCS_D` (partial resolve on sample -> compressed, full resolve on CPU) | `HiZ` (arbitrary depth clear, full resolve on sample/CPU) |
| `:d3dkmt-nvidia` | IMR | 3D class methods vs `LOAD_CONSTANT_BUFFER` inline updates | `ZBC` (16-entry clear table, hit/miss fallback, direct sample, decompress on pitch copy/CPU) | `ZBC` depth (16-entry table) |
| `:mali` | TBDR | Framebuffer descriptor pass split vs stateless draw descriptors | `AFBC` (tile clear, direct sample/scanout, decompress on CPU) | `AFBC` depth |
| `:rsx` | IMR | NV4097 surface/depth FIFO flushes vs VP/FP constants | Tiled-region fast-clear | `ZCULL` fast-clear |

### Bounded soundness verification

`gpumeta-verify` runs a bounded exhaustive state-space exploration across every combination of surface capability flags (colour/depth, compressible/linear, sample-compressed, scanout-compressed) and reachable clear/use sequences for a profile. It proves:

1. No consumer ever observes stale, unresolved, or incompatible compressed/fast-clear metadata.
2. No redundant resolve or decompress is ever emitted for an already-uncompressed surface.
3. Repeating any read-only consumer twice in a row always yields `+gm-act-none+` on the second use.
4. Partial clears never leave a surface falsely marked fast-cleared or ZBC-cleared.

## Presenter wiring

Both raw 3D presenters consume the static-subset runtime profiles directly:

- **RDNA Raw 3D (`src/present/am3d.lisp`, `:rdna`):**
  - Bakes `:rdna` state-shadow and metadata tables via `define-gpustate-rt-profile` and `define-gpumeta-rt-profile`.
  - Deduplicates compute `PKT3_SET_SH_REG` packets (`:pipeline-ps`, `:uconfig`, `:bindings`), saving 27 of 36 PM4 dwords per repeated-program dispatch, and resets cleanly on IB flush (`gpustate-reset-ib`).
  - Shadows all six context-rolling draw groups (`:render-target`, `:depth-stencil`, `:blend`, `:raster`, `:viewport`, `:scissor`), deduplicating per-draw GTT texture descriptor blocks and FP constant banks.
  - Uses `:rdna`'s declarative `:max-draws-per-flush` batching rule, a zero-allocation disjoint-bbox hazard tracker (avoiding `CS_PARTIAL_FLUSH` + `ACQUIRE_MEM` stalls between non-overlapping draws), and `gpumeta-table` identical-clear elision + minimal resolve tracking across draws, RTT sampling, readback, and scanout.
  - Fuses VRAM-to-GTT readback into the single per-frame IB and streams directly to the screen or guest memory without `*sw-color*` float round-trips.
- **Adreno Raw 3D (`src/present/a8raster.lisp`, `:adreno`):**
  - Bakes `:adreno` state-shadow and metadata tables via `define-gpustate-rt-profile` and `define-gpumeta-rt-profile`.
  - Batches sequential draws into a single KGSL indirect buffer up to `:max-draws-per-flush` (512), flushing cleanly on sync, flip, write-back, texture descriptor change, or room limits.
  - Stages all ten `:adreno` state groups; when `gpustate-emit-dirty` returns `0` inside an open IB, emits a 9-dword zero-context-roll continuation draw (`VFD_VERTEX_BUFFER[0].BASE`, `VFD_VERTEX_BUFFER[0].SIZE`, `CP_DRAW_INDX_OFFSET`) and defers a single trailing `apr-caches` flush to IB submission.
  - Tracks per-surface colour and depth state in `gpumeta-table` to elide redundant identical full clears and fuse deferred clears into the draw IB.

## Tests

- `core_gpustate` (`tests/core/gpustate.lisp`, `tests/golden/core_gpustate.out`): exercises all six profiles, state diffs, coalescing, hazard-safe draw reordering (positive and negative hazard checks), fast-clear/resolve state machines (including 16-entry ZBC overflow), and `gpumeta-verify` across all six backends.
- `lower_gpustate` (`tests/lower/gpustate.lisp`, `tests/golden/lower_gpustate.out`): lowers the Data-Oriented runtime `gpustate-shadow`, `gpustate-batch`, and `gpumeta-table` via `ctil --emit`, compiles with strict C99 (`-std=c99 -O2 -Wall -Wextra -Werror`), and verifies exact native execution across all six profiles.
- `present_am3d_gpustate` (`tests/present/am3d_gpustate.lisp`, `tests/golden/present_am3d_gpustate.out`): GPU-free RDNA wave32 (`rdnaexec.lisp`) end-to-end test verifying `:rdna` state shadowing, PM4/GTT dedup, disjoint-bbox barrier elision, overlapping-blend barrier correctness, `gpumeta` identical clear elision, single fused IB submit, and 0-pixel-diff parity against the CPU rasterizer.
- `present_a8_gpustate_a610`, `present_a8_gpustate_a830` (`tests/present/a8_gpustate.lisp`, `tests/golden/present_a8_gpustate_a610.out`, `tests/golden/present_a8_gpustate_a830.out`): GPU-free KGSL reference tests on both Adreno A610 and A830 verifying `:adreno` state shadowing, batched single-IB submission, 9-dword zero-context-roll continuation draws, `gpumeta` clear elision/fusion, and PM4 packet validity (`adreno-pkt-valid`) across the entire command stream.
