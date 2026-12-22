<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/core/gfx: abstract graphics state and host-agnostic presenter support

Host-independent graphics state models and shared presenter infrastructure, separated from the host-specific GPU presenter backends in [src/present/](../../present/README.md).

## Core abstract graphics state (`:core`)

Loaded directly by `XSPE_CORE` (or on demand by presenters for `bufplan.lisp`):

| File | Load site | Role |
|---|---|---|
| [gfx.lisp](gfx.lisp) | `XSPE_CORE` via [files.cmake](files.cmake) | Canonical abstract graphics state: `defgfxstate`, `defgfxenum`, `gs`, `gfx-draw`, `gfx-clear`, `gfx-clear-masked`, `gfx-flip` ([docs/gfx.md](../../../docs/gfx.md)) |
| [gpustate.lisp](gpustate.lisp) | `XSPE_CORE` (after `core/passplan.lisp`) | Declarative raw GPU state-shadow, context-roll elimination, hazard-safe draw batching, and fast-clear metadata ([docs/gpustate.md](../../../docs/gpustate.md)) |
| [gpusync.lisp](gpusync.lisp) | the command ISAs that use it, from their own `files.cmake` | What a GPU's accesses need of each other: a resource's last writers, the places that see them, the readers since. Barriers, events, semaphores, fences and layout changes as one join, the vocabulary of the command ISAs' bodies |
| [rtcache.lisp](rtcache.lisp) | `XSPE_CORE` (after `core/gfx/gpustate.lisp`) | Generic guest render-target cache with dirty-box sync, line write-epoch tracking, overlap checks, and attachment tracking |
| [streamexec.lisp](streamexec.lisp) | `XSPE_CORE` (after `core/gfx/rtcache.lisp`) | Zero-allocation Data-Oriented GFX command-stream execution bridge over `streamplan.lisp` (syncpoint elision, bubble hoisting, VRAM/temperature multiplexing) |
| [epoch.lisp](epoch.lisp) | `XSPE_CORE` (after `core/gfx/streamexec.lisp`) | Per-resource-range submission-epoch hazard tracker replacing conservative global idle waits |
| [usnap.lisp](usnap.lisp) | `XSPE_CORE` (after `core/gfx/epoch.lisp`) | Backend-neutral in-pass uniform snapshot ring allocator with aligned wrap-around and epoch reclamation |
| [slab.lisp](slab.lisp) | `XSPE_CORE` (after `core/gfx/streamexec.lisp`) | Epoch-recycled fixed-size staging slab allocator (default 64 MiB x 8 slabs, 512-byte alignment) shared across all GPU backends |
| [psolib.lisp](psolib.lisp) | `XSPE_CORE` (after `core/gfx/streamexec.lisp`) | Backend-neutral two-tier split-stage pipeline library tracker (fast-link placeholder -> async optimized promotion) |
| [mirror.lisp](mirror.lisp) | `XSPE_CORE` (after `core/gfx/psolib.lisp`) | 64 KiB coarse-granule VRAM mirror dirty tracker (256 MiB bitmap with `ctz` run coalescing) and descriptor-table page release predicate |
| [cachepolicy.lisp](cachepolicy.lisp) | `XSPE_CORE` (after `core/gfx/mirror.lisp`) | Content-hash GRV shader deduplication table and loading-screen-only cache compaction gate |
| [bufplan.lisp](bufplan.lisp) | [src/present/files.cmake](../../present/files.cmake) | Zero-copy buffer-flow solver: buffers described by their facts, each flow's strategy derived |

## Host-agnostic presenter state (`:present`, `:gputrack`)

Loaded in exact order by [src/present/files.cmake](../../present/files.cmake) after the active GPU host's presenter package and host declarations, while host-specific backends (`vkstate.lisp`, `frame.lisp`, `dx12*.lisp`, `mtl*.lisp`, `vd*.lisp`, `sg*.lisp`, `d8*.lisp`, `pc*.lisp`, `i9*.lisp`, `am*.lisp`, `a8*.lisp`, `d3dkmt*.lisp`, `sw*.lisp`, `sx*.lisp`, SPIR-V/grv shader emitters) remain in `src/present/`:

| File | Package | Role |
|---|---|---|
| [state.lisp](state.lisp) | `:present` | Shared presenter state struct definition across GPU hosts (Vulkan, Metal) |
| [common.lisp](common.lisp) | `:present` | Backend-neutral presenter logic shared by Vulkan, Metal, and future backends |
| [texcache.lisp](texcache.lisp) | `:present` | Generic guest texture cache keyed by address/format/extent with write invalidation |
| [progs.lisp](progs.lisp) | `:present` | Generic translated shader-program cache with write invalidation |
| [input.lisp](input.lisp) | `:present` | Generic vertex-input and constant-buffer staging from guest memory |
| [detilebody.lisp](detilebody.lisp) | `:present` | Sink-agnostic SX detile shader body shared by SPIR-V (`detile.lisp`) and `grv` (`detilegrv.lisp`) |
| [texdeck.lisp](texdeck.lisp) | `:present` | The compressed texture codecs, one row each: the core function of a texel, its arguments and its result; the decoder graphs (`texdecg.lisp`), the codec numbers and names come from the rows |
| [gputrack.lisp](gputrack.lisp) | `:gputrack` | Shared raw-GPU 4 KiB page/range tracker, static/dynamic splitter, budget predictor, and N-in-flight submission ring |
| [bake.lisp](bake.lisp) | `:present` | Host register baking as affine/enumerated forms of run-time values from a state planner |
| [line.lisp](line.lisp) | `:present` | Guest line-to-two-triangles expansion for hosts without matching line rules |
| [noraster.lisp](noraster.lisp) | `:present` | Fallback `PRESENT-RASTER-*` surface for GPU hosts without a compute rasterizer |
