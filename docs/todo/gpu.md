<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Open work: GPUs, shaders and presentation

Back to [docs/todo.md](../todo.md).

## grv on i915

Every exact float kind passes on the UHD 630; BC1-7 and E5B9G9R9 decoders match. Open:

1. **Register spilling, then ASTC.** The three ASTC decoders run out of registers. Proposed design: spill
   everywhere (store after the definition, reload at each use), victims with the furthest last use, retry on each
   refusal; θ/γ values that share registers excluded. **Target: open question for the user.** The user chose
   linear scratch first, hardware scratch once measured; the linear frame lacks a per-thread index on 2-D
   dispatch and needs new data-port messages, while Mesa's hardware scratch (MEDIA_VFE_STATE per-thread scratch,
   scratch block messages) is simpler to emit. Proposal: ask whether to go straight to hardware scratch.
2. **grv to SPIR-V and the reference test.** A full grv → SPIR-V back end (all kinds, γ/θ as structured
   control flow, memory, images, atomics, barriers, codec-call frames), texdec.lisp moved into tests/ as the
   reference, and the metrics test (exact diffs, max abs diff, PSNR, SSIM or ΔE) on lavapipe and i915. About
   1.5-2.5k lines.
3. **Transcendentals in exact builds** are refused, since core's fex2/flg2/fsin/fcos come from the host libm and
   are not correctly rounded. Proposal: make core's versions correctly rounded (src/core/fwide.lisp is close),
   then derive exact sequences.
4. **fsqrt/frsq in exact builds** are refused. Proposal: an integer square-root expansion like fdiv's (about
   100 instructions).
5. **NaN canonicalization** costs 2 instructions per float op, also in unsafe builds. Proposal: let
   XSPE_FLOAT_MODEL=unsafe drop it (any NaN payload), keep it in exact builds. The unsafe model is not yet
   built or measured on the device.
6. **`*grv-kind-expand*` is global per kit,** so i915's expansions also apply to other back ends' graphs in
   the same kit (correct, maybe slower). Proposal: a per-back-end table later.
7. **The plan for transcoding** (ASTC ↔ BC as a solver problem) is in docs/transcode.md, not started.

## Windows and present

[docs/window.md](../window.md). From the multiplexer, DOS VBE and win_raw work.

1. **The direct present (no copy under MAILBOX and IMMEDIATE) is no faster on either driver.** Lavapipe on Xvfb:
   21-46 ms frame end to present return, against 6-23 ms copied. ANV through a headless surface (no DRI3 on
   Xvfb): MAILBOX direct 0.5-1.0 ms average and 36 skipped frames in 600 (the acquire with timeout 0 finds no
   free image), FIFO copied 0.2-0.8 ms with none skipped; the headless surface offers no IMMEDIATE, so that run
   fell back to FIFO. A real display with a compositor and scanout is not measured. Options: (a) the copy for
   every mode, the direct path removed or behind a build constant off by default (the agent's choice);
   (b) keep the direct path with an acquire that waits up to one refresh (not measured); (c) make copy against
   direct a priced choice of the present command ISA per device, the measurements its first prices (proposed).
2. **DOS VBE.** (a) The 4F07h flip at vertical retrace against tearing (needs a second page): when a game shows
   tearing. (b) Read the mode's 15/16-bpp field positions instead of assuming them: small, do it now.
3. **Banked VBE 1.2** (for example the GD5430). Proposal: leave it out; a run on such a card says once that the
   picture is not shown.
4. **Gamepads on Windows.** Proposal: XInput, not raw HID reports.
5. **`KIT_VK_GPU`.** The user asked for it; the agent kept the documented `KIT_VK_DEVICE` (docs/run.md)
   instead. Ask the user: (a) add `KIT_VK_GPU` as an alias of `KIT_VK_DEVICE`, (b) rename to `KIT_VK_GPU`,
   (c) keep `KIT_VK_DEVICE` only.

## Dynamic builds

Build models (`docs/build-models.md`). Branch `dynbuild`, worktree `~/lisp-ps3-dyn`.

1. **Finish the native-format pick in spec and profile builds** (commit "vk: WIP the native-format pick in spec
   and profile builds too"). Why: the user's rule is to always prefer the device's native formats, and the user
   chose a run-time pick for the baseline builds too. A device build stays check-free.
   - Done: both plans are compiled in every build whose format table is the spec's, `KIT_VK_FORMAT_PICK` is in
     `vklimits.h` for spec, profile and dynamic, and `present.c` enables BC and ASTC LDR as the device has them.
   - Where it stopped: the scoped test run was stopped before it ended, so no results are known and the goldens
     are not updated.
   - Next: run the tests below on lavapipe and look at each diff. On lavapipe (which has BC), the spec builds'
     present tests now sample DXT natively. Expect `present_texgpu`, `present_textrace` and
     `present_notexformat` to lose their "decoded on the GPU" lines; check that the pixels do not change, then
     accept the goldens.
   - `present_texbc` exists to test the GPU decode of random DXT blocks. Keep it on the decode path: pass
     `-DKIT_ENV=KIT_VK_OFF=VK_FORMAT_BC1_RGBA_UNORM_BLOCK,VK_FORMAT_BC2_UNORM_BLOCK,VK_FORMAT_BC3_UNORM_BLOCK` (see
     `present_texgpu_dynoff` in `tests/present/tests.cmake`). Then add a second test that samples natively.
   - The reference device (`host-vkp-format-features` in `src/present/hosts.lisp`) has every format, so the
     Lisp eval tests of a spec build now take the native plan. Check the eval goldens that print texture paths
     (for example `present_textrace`).
   - Commands. The maxwell present tests take about 45 minutes each, so leave them out unless the change
     touches them:

     ```sh
     cmake -S ~/lisp-ps3-dyn -B ~/.cache/dynbuild/b-ps3 -G Ninja -DXSPE_VK_GPU=1 \
         -DCPM_SOURCE_CACHE=$HOME/.cache/cpm -DXSPE_ENABLE_TESTING=ON
     ninja -C ~/.cache/dynbuild/b-ps3 ctil
     L=/usr/local/share/vulkan/icd.d/lvp_icd.x86_64.json
     cd ~/.cache/dynbuild/b-ps3 && env VK_ICD_FILENAMES=$L VK_DRIVER_FILES=$L ctest -R \
         '^(present_(gpu|texgpu|texbc|textrace|noformat|notexformat|gpu_dyn|texgpu_dyn|texgpu_dynoff)|rsx_plan|rsx_fmtdiff|maxwell_(formats|ticfmt|rtvk)|pm4_spec_tex|vk_bans)$'
     ```

   - Always set `VK_ICD_FILENAMES` and `VK_DRIVER_FILES` to the lavapipe ICD. Without them the presenter takes
     GPU 0, the Intel iGPU, whatever `XSPE_VK_GPU` says.
   - Then update `docs/build-models.md` ("Formats: the device's native format first"): spec and profile builds
     pick at run time too, and only a device build checks nothing.
2. **ETC has no native host-sampling plan.** Software and GPU ETC2/EAC decode landed (`src/core/etc.lisp`, `a6afe4726`),
   but `vk-format-codec` (`src/isa/vk/format.lisp`) still takes BC and ASTC LDR only, so ETC1/ETC2 guests are
   always decoded. Add ETC2 as a host codec (ETC1 data is valid ETC2 RGB8), with the same optional-format pick.
3. **Metal has no dynamic form.** Baselines and dynamic builds take the spec tables (apple7).
4. **The mobile and Apple generic GPU cost models have one member each** (`vkmobile` = Mali-G715, `applegpu` =
   M5). Measure an Adreno and an older Apple GPU through ucas, then run `tools/costmean/costmean.py`.

## Open GitHub issues

- [#64](https://github.com/scarletnx/xspe/issues/64) — tests: five PS4 GPU goldens differ on main (ps4_flow, ps4_tex, ps4_rect, ps4_state, ps4_cs)
- [#92](https://github.com/scarletnx/xspe/issues/92) — present: coloured garbage along the window's top and side edges
- [#176](https://github.com/scarletnx/xspe/issues/176) — gpu/mtl: native Metal backend for macOS and iOS (`docs/isa.md`, `src/files.cmake`, `src/isa/air/`)
- [#183](https://github.com/scarletnx/xspe/issues/183) — present/raster, present/sx: backend-neutral integer shader expressions for Metal compute rasterisation (`src/present/sx.lisp`, `src/present/raster.lisp`, `src/present/hosts.lisp`)
- [#184](https://github.com/scarletnx/xspe/issues/184) — isel: guest shader and GPU command lowering onto Metal (RSX, USSE, GCN, SPU) (`src/isa/mtl/`, `src/isa/air/`, `src/isel/`)
- [#185](https://github.com/scarletnx/xspe/issues/185) — test, ci: multi-level Metal validation harness and Vulkan-vs-Metal differential suite (`tests/isa/mtl/`, `tests/isa/air/`, `tests/present/`)
- [#230](https://github.com/scarletnx/xspe/issues/230) — GPU model: data from more UMA and dGPU devices
- [#244](https://github.com/scarletnx/xspe/issues/244) — cost: port RX 9060 XT (RDNA4/radv) UCAS compute-cost data to xspe (`tools/costgen/`, `src/isa/mtl/cost/apple-m5.lisp`)
- [#331](https://github.com/scarletnx/xspe/issues/331) — tools/vkcost: collect Vulkan command prices on cloud datacenter GPUs (T4, L4, A100, H100) (`tools/vkcost`)
- [#511](https://github.com/scarletnx/xspe/issues/511) — tests: xspe's GPU goldens on an NVIDIA GPU, which differ and why
- [#526](https://github.com/scarletnx/xspe/issues/526) — cmake, isa/wgpu: webgpu.h generator (tools/wgpugen) and build-time capability profiles (cmake/wgpulimits.cmake) (`tools/mtlgen/`, `cmake/mtllimits.cmake`, `CMakeLists.txt`)
- [#528](https://github.com/scarletnx/xspe/issues/528) — isa/wgpu: describe WebGPU API commands, formats, cost model and reference trace (`src/core/gfx.lisp`, `src/isa/vk/`, `src/isa/mtl/`)
- [#529](https://github.com/scarletnx/xspe/issues/529) — isa/wgsl: describe WGSL as a bidirectional GPU shader ISA (`src/core/shade.lisp`, `src/isa/spirv/`, `src/isa/air/`)
- [#531](https://github.com/scarletnx/xspe/issues/531) — present, cmake: widen XSPE_GPU to wgpu and wire backend-neutral presenter core (`src/present/`, `src/files.cmake`, `cmake/kit.cmake`)
- [#532](https://github.com/scarletnx/xspe/issues/532) — present/raster, present/sx: lower backend-neutral integer shader expressions to WGSL compute (`src/present/sx.lisp`, `src/present/raster.lisp`, `src/present/detile.lisp`)
- [#533](https://github.com/scarletnx/xspe/issues/533) — isel: guest shader and GPU command lowering onto WebGPU and WGSL (RSX, USSE, GCN, SPU, Maxwell, PICA, GX) (`src/isel/`, `src/core/gfx.lisp`, `src/core/shade.lisp`)
- [#574](https://github.com/scarletnx/xspe/issues/574) — gpu: a Snapdragon (Adreno) host without Vulkan: its ISA in src/isa, a resolute on the kernel's devices (a Turnip replacement) (`src/isa`, `src/isa/`, `src/isa/adreno`)
- [#727](https://github.com/scarletnx/xspe/issues/727) — rsx: the reports' and notifies' initial values (RPCS3 sets timestamp and pad to -1, xspe zeroes them)
- [#848](https://github.com/scarletnx/xspe/issues/848) — vk: a SPIR-V instruction the driver table turns off has no other covering (`tools/ctil/resolute/vulkan/bans.h`)
- [#876](https://github.com/scarletnx/xspe/issues/876) — rdna: a KIT_AMDGPU_DEVICE that does not open, or is not amdgpu's, falls back to the search unsaid (`src/isa/rdna/kmd.lisp`, `tools/ctil/resolute/amdgpu/amdgpu.c`, `tests/isa/rdna/kmd.lisp`)
- [#1022](https://github.com/scarletnx/xspe/issues/1022) — adreno: the raw present writer on KGSL, UBWC scanout buffers (`src/isa/adreno/ubwc.lisp`, `tests/isa/adreno/ahbprobe.c`)
- [#1036](https://github.com/scarletnx/xspe/issues/1036) — tests/isa/i915: i915_pack_* fail on Linux, Mesa's u_endian.h needs HAVE_ENDIAN_H (`tests/isa/i915`, `tests/isa/i915/packjudge.cmake`)
- [#1066](https://github.com/scarletnx/xspe/issues/1066) — present: UMA GPUs (integrated, Adreno, Mali, Apple) take guest memory through copies (`src/present/input.lisp`, `tools/ctil/resolute/vulkan/present.c`, `docs/refs.md`)
