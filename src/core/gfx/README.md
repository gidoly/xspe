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
| [streambridge.lisp](streambridge.lisp) | `XSPE_CORE_STREAMBRIDGE` (loaded by GPU command-stream bridges) | Declarative `DEFINE-GPU-STREAM-CTX` / `DEFINE-GPU-STREAM-BRIDGE` macro generating zero-allocation command-queue bridges into `core:stream-exec` / `core:streamplan` |
| [streamexec.lisp](streamexec.lisp) | `XSPE_CORE` (after `core/gfx/rtcache.lisp`) | Zero-allocation Data-Oriented GFX command-stream execution bridge over `streamplan.lisp` (syncpoint elision, bubble hoisting, VRAM/temperature multiplexing) |
| [bufplan.lisp](bufplan.lisp) | [src/present/files.cmake](../../present/files.cmake) | Zero-copy buffer-flow solver: buffers described by their facts, each flow's strategy derived |
| [covshade.lisp](covshade.lisp) | `XSPE_CORE_GRV` / `XSPE_PRESENT_VK` | Host-neutral `core:grv` fragment graphs (`cov-bit-fp-graph`, `cov-resolve-fp-graph`, `msaa-unpack-fp-graph`, `msaa-pack-fp-graph`, `msaa-resolve-fp-graph`) for multisample/TIR coverage bit masks, alpha-to-coverage, dithering, modulation, coverage-to-color, MSAA <-> single-sampled guest grid pack/unpack (color & depth), and multisample resolve (average, sample0, min/max depth) |
| [envshade.lisp](envshade.lisp) | `XSPE_CORE_GRV` / `XSPE_PRESENT_VK` | Host-neutral `core:grv` vertex/fragment graphs (`env-shade-vs-graph`, `env-shade-fp-graph`) for fixed-function texture-environment combiner stages, fragment lighting, shadow/cube textures, procedural textures, fog LUT, and alpha test |
| [gxtev.lisp](gxtev.lisp) | `XSPE_CORE_GRV` / `XSPE_PRESENT_VK` | Host-neutral `core:grv` vertex/fragment graphs (`gx-tev-vs-graph`, `gx-tev-fp-graph`) for integer TEV combiner stages, per-draw 2x3 indirect texture transforms from constant bank 1, swap tables, constants, compare modes, and two-clause alpha test |

## Host-agnostic presenter state (`:present`, `:gputrack`)

Loaded in exact order by [src/present/files.cmake](../../present/files.cmake) after the active GPU host's presenter package and host declarations, while host-specific backends (`vkstate.lisp`, `frame.lisp`, `dx12*.lisp`, `mtl*.lisp`, `vd*.lisp`, `sg*.lisp`, `d8*.lisp`, `pc*.lisp`, `i9*.lisp`, `am*.lisp`, `a8*.lisp`, `d3dkmt*.lisp`, `sw*.lisp`, `sx*.lisp`, SPIR-V/grv shader emitters) remain in `src/present/`:

| File | Package | Role |
|---|---|---|
| [gfxcache.lisp](gfxcache.lisp) | `:present` | Unified growable Data-Oriented cache and retire-queue table interface (`host-gfxcache-*`, backed by `tools/ctil/resolute/common/gfx_cache.h` with pure-Lisp reference fallback) |
| [statememo.lisp](statememo.lisp) | `:present` | Host-neutral per-presenter draw/dispatch state & descriptor-binding memoization (`gfx-state-memo`, `pr-draw-memo`, `pr-dispatch-memo`) for program, UBO/SSBO/texture/sampler, dynamic-state dirty tracking, and surgical resource/range/pass/frame invalidation |
| [state.lisp](state.lisp) | `:present` | Shared presenter state struct definition across GPU hosts (Vulkan, Metal) and the `texrefusal` accounting record |
| [common.lisp](common.lisp) | `:present` | Backend-neutral presenter logic shared by Vulkan, Metal, and future backends, including render-target and texture refusal accounting |
| [texcache.lisp](texcache.lisp) | `:present` | Generic guest texture cache keyed by address/format/extent with write invalidation |
| [progs.lisp](progs.lisp) | `:present` | Generic translated shader-program cache with write invalidation |
| [pairtab.lisp](pairtab.lisp) | `:present` | What a GPU's pair keeps between draws, on any host: samplers, views, textures and vertex arrays by key, the shader stages' cache, the replay state (`replay`) |
| [replay.lisp](replay.lisp) | `:present` | `present-replay-*`: `core:gfx` draws replayed for any guest and host. The host gives its calls as the `rh-*` macros (`src/present/vkhook.lisp`, `src/present/dx12hook.lisp`) |
| [input.lisp](input.lisp) | `:present` | Generic vertex-input and constant-buffer staging from guest memory |
| [detilebody.lisp](detilebody.lisp) | `:present` | One grv detile shader body shared by Vulkan and i915 |
| [querybody.lisp](querybody.lisp) | `:present` | Shared `core:grv` compute shader bodies (`query-pred-body`, `query-cmp-body`, `xfb-indirect-body`) lowered through `grvspv` (Vulkan) and `grvdxil` (Direct3D 12) |
| [texdeck.lisp](texdeck.lisp) | `:present` | The compressed texture codecs, one row each: the core function of a texel, its arguments and its result; the decoder graphs (`texdecg.lisp`), the codec numbers and names come from the rows |
| [gputrack.lisp](gputrack.lisp) | `:gputrack` | Shared raw-GPU 4 KiB page/range tracker, static/dynamic splitter, budget predictor, and N-in-flight submission ring |
| [gpucard.lisp](gpucard.lisp) | `:gpucard` | What a system gives a raw GPU presenter: open the card, memory, a channel, submit and wait. Names and promises; `src/hostisa/nvrm/card.lisp` (Linux) and `src/hostisa/d3dkmt/card.lisp` (Windows) define them for any number of cards, and `src/present/nvframe.lisp` stands on them |
| [bake.lisp](bake.lisp) | `:present` | Host register baking as affine/enumerated forms of run-time values from a state planner |
| [line.lisp](line.lisp) | `:present` | Guest line-to-two-triangles expansion for hosts without matching line rules |
| [noraster.lisp](noraster.lisp) | `:present` | Fallback `PRESENT-RASTER-*` surface for GPU hosts without a compute rasterizer |
