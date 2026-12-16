<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Open work: host platforms, command ISAs, input, media and Android

Back to [docs/todo.md](../todo.md).

## Command ISAs and the frame

[docs/hostisa.md](../hostisa.md). The frame table drives the run loop on sw + x11_xcb and on Vulkan (lavapipe):
frame end to show 16.6 to 1.7 ms (sw) and 15.0 to 3.0 ms (vk).

1. **The real CRTC's latch** stays declared and unverified. Proposal: measure it on a display that may be
   driven before trusting its row.
2. **A device without present_wait** (lavapipe) blocks inside vkQueuePresentKHR. The anchor is done: a build
   whose vklimits lack VK_KHR_present_id or VK_KHR_present_wait has none (docs/hostisa.md). Left: the present's
   price is lavapipe's for every device. Proposal: measure RADV's and ANV's present calls (KIT_FRAME_STATS=2) as
   cost models of their own.
3. **Wait hosts still declared:** event ports, /dev/poll, pollset; frame waits on dos (table off
   there; win32 is now in `tools/ctil/resolute/win32/framewait.h` and `src/hostisa/wait/win32.lisp`,
   and `winwin.c` / DX12 present report `frame_crtc` and `frame_vblank` via DXGI/D3DKMT). io_uring is in the kit
   (framewait.h, tests/hostisa/framewait.c); its `:late` is still waitlinux.c's on an idle Linux 6.12 host.
   Proposal: measure the kit's on an idle host (tests/hostisa/kitrun.sh) and update
   src/hostisa/wait/io_uring.lisp.
4. **The resolute conversion proof** needs a ctil form that emits a call sequence from a table. Proposal:
   that form first, then DOS port I/O (VBE, the retrace, the 8042, the gameport).
5. **Declared, not measured:** i915 raw, Adreno, Mali, Metal, DOS VBE, Android, the sdl3 and none windows,
   every input back end (estimates except SDL's 6 us).

## Input paths

[docs/hid.md](../hid.md), section "Paths".

1. **The :ops prices are measured on a FreeBSD/i386 build** of the path code (tools/hidgen/i486ops), not inside
   the DOS loader; 86Box confirms the ranking. Proposal: keep it, and rerun i486ops after a path changes.
2. **Direct paths for pads from raw HID or evdev reports.** No back end delivers a raw pad stream today.
   Proposal: wait until one delivers raw reports as a :stream row.
3. **The NES keys from the keyboard** (L=A, K=B, Backspace=Select, Enter=Start, arrows) come from the
   keyboard-as-pad solver. Proposal: keep it; change keys in hidkeys if wanted.
4. **Guests still on the shim:** all guest pads are ported onto `DEFHID-PAD` and `HOST-HID-SAMPLE` (docs/hid.md);
   only the Cyber console's keyboard (`host-key-event`, no `:direct` path) and touch/mouse `host-pointer` remain.

## Media

[docs/media.md](../media.md).

1. **JPEG on i915 MFX, what remains.** Sequential DCT JPEGs of 8-bit samples decode on the engine
   (`XSPE_MEDIA_HOST=i915`, docs/media.md "The i915 MFX back end"; media_mfx_jpeg on the HD 620). Open:
   - cellJpgDec's RGBA, ARGB and RGB outputs need `mediab_convert`, which this back end does not do (the planes
     are the presenter's), so on an i915 build only its grey output (media.c's own) gives a picture. Proposal:
     the same answer as for H.264's read-back, which the back end does not have either.
   - A motion JPEG with no DHT (AVI's, which takes [T81] K.3's tables) is refused ("no DHT segment defined").
     Proposal: K.3's tables as a `defmediatable` in jpeg.lisp, the tables a stream starts with.
   - An Adobe APP14 JPEG of transform 0 (RGB) is given as Y'CbCr. Proposal: APP14 in jpeg.lisp, its colour
     model in the state.
   - The PRM's forms of `MFX_JPEG_HUFF_TABLE_STATE` and `MFX_JPEG_PIC_STATE` are gen 9's only: on gens 7.5, 8
     and 11 genxml has the same 831-dword form. Proposal: those gens' PRM pages when a model of them decodes.
2. **H.264's decoding process is hand-written C** in medmfx.c (picture order counts, reference lists, reference
   marking, output order, the scaling-list fallback rules). Only the syntax and the command fields are derived.
   This goes against "codecs are never hand-written". Proposal: describe the process as data beside the syntax
   (H.264 clause 8.2) and derive it; keep medmfx.c's version as the oracle until then.
3. **The tiled output:** the engine writes Y-tiled NV12 and the CPU detiles it (about 200 us a 720p picture).
   Proposal: the presenter imports the tiled surface (same GPU), the detile kept for read-back only.
4. **A buffer's first submit binds it:** `submit` in src/hostisa/media/i915.lisp prices a submit whose buffers
   were bound before (popola, HD 620: 17 us at QCIF, 36 us at 720p). A stream's first 3 to 5 submits list
   buffers for the first time and take 0.1 to 0.3 ms each at QCIF, about 1 ms at 720p (medians), and no row
   prices them. Proposal: bind the surfaces when the stream's size is known, priced as a row of their own.
5. **No HLE drains yet:** `host-media-flush` is in the interface (docs/media.md, "The state"), but no machine's
   video HLE calls it at its end of stream. Proposal: the first video HLE that reorders (H.264 in output order)
   calls it at the guest's end of sequence.
6. **Long or short slice format:** long is used (the driver gives the header's fields); anv uses short on gen 12.
   Proposal: keep long.
7. **Where MFX's prices live:** src/hostisa/media/i915.lisp as the back end's steps; the ioctl layouts stay in
   kmd.lisp. Proposal: accept, or move the submit/wait blocking data into src/isa/i915.
8. **Untested:** long-term references and MMCO operations (x264 does not make them).

## Android

[docs/android.md](../android.md).

1. **Runs on a device.** `tools/android/apk.sh` (`cde4eba8e`) now packs a non-rooted kit library into an APK.
   Remaining: device runs of full kits (rooted headless via `adb push`/`adb shell`, and APK runs with the raw
   Adreno presenter: [#574](https://github.com/scarletnx/xspe/issues/574), [#1022](https://github.com/scarletnx/xspe/issues/1022)).

## a32 host

Branch `a32host` (worktree ~/lisp-ps3-a32host, scratch ~/.cache/a32host, build ~/.cache/a32host/build:
subleq, `XSPE_ENABLE_TESTING=ON`). The aim: `XSPE_HOST=a32`, so that armeabi-v7a and armeabi build and run kits.
The work stopped at the coordinator's order. Where it stopped:

Done (WIP commit):
- `src/isa/a32/model/v7a.lisp` (armeabi-v7a floor: ARMv7-A, Thumb-2, VFPv3-D16), `v7aneon.lisp` (with NEON,
  D32), `v5te.lisp` (armeabi: ARMv5TE User, soft float, `:fetch-bytes 4`). Not in any build list yet.
- `src/isel/guest-a32.lisp`: the host-neutral reading of the A32 semantics (the condition AL, the IT state,
  the slots, `a32-canon`, `a32-writes`), moved out of `a32x86.lisp`. `isel_a32` and `isel_prove_a32` pass.
- `src/isel/a32.lisp`: the host layer. The tiles of a host model, one table for each set (`:arm` A32,
  `:thumb` T32+T16), the forms of an encoding (flag fields, LSL #0) as tiles `NAME/k` (`*a32-forms*`), flag
  writes as `:clobbers (:cpsr)`, T16 `:low-regs`, the traps on Rd 13/15 removed (the map never gives them),
  static values as register leaves (`a32-leaf-p`, `a32-leaf-cost`), `a32-pick-set` (A32 or Thumb by price).
  On v7a: 178 A32 tiles, 240 Thumb tiles. Its last edit (trap pruning, leaf cost) is not run yet.
- `src/isa/a32/cost.lisp`: the price of a form = max(its semantics under generic-cpu, its fetch, bytes /
  `:fetch-bytes`); `a32-const-units`. Not in `files.cmake` yet.

Next steps, in order:
1. Run `a32.lisp` again (`sh ~/.cache/a32host/ev.sh v7a <guest-a32.lisp + a32.lisp> x2.lisp`; ev.sh loads
   core, a32 with the given models, isel core) and fix what fails.
2. `src/isa/a32/files.cmake`: the host role. When `XSPE_HOST=a32`, add `XSPE_A32_HOST_MODEL` to the model list
   (after the guest models), load `cost.lisp`. Add `a32` to the `XSPE_HOST` strings in `src/files.cmake`.
3. Guest model -> host model via `src/isel/pair.lisp` (`insn-pair-tilings`, `verify-insn-pair`, and
   `prove-insn-pair`; test `isel_a32host` in `tests/isel/tests.cmake`. Then a second guest, `sha32.lisp`
   (SH-2/SH-4 -> a32, 32-bit registers, the cheapest pair; needs the static leaves for SH's immediates).
4. Encoders in `src/isa/a32/enc.lisp` from `gen/enc.lisp` (as `src/isa/sh/enc.lisp`: insn-match | fields), T32
   as two halfwords (the first the high one). A host test harness: emit a plan as words, run them in the a32
   guest interpreter (the oracle), compare with the source guest's interpreter.
5. `cmake/androidapi.cmake`: `xspe_android_host` gives a32 for armeabi-v7a and armeabi; a model from the ABI
   and `XSPE_ANDROID_CPU` (armeabi v5te; armeabi-v7a v7a; a NEON core v7aneon and `-mfpu=neon`; an ARMv8 core
   a57); `cmake/android.cmake` drops its refusal. Kits (machine subleq, interpreted, as arm64-v8a's) with
   `~/.cache/xspe-kitgate.sh`: armeabi-v7a r30 and r23c, armeabi r14b and r10e, app and rooted rows.
6. The recompiler for a32 (regmap with AAPCS r4-r11 callee-saved, emit, gen) does not exist: `src/rec` is
   x86-only (docs/isa.md, "3. The recompiler"). The code region is host-neutral; the unix resolute calls
   `__builtin___clear_cache` after a commit (check it on r10e's clang 3.6, which calls libgcc's
   `__clear_cache`, and the `cacheflush` syscall as a fallback).
7. A second oracle: `/usr/local/bin/qemu-arm` is bsd-user (FreeBSD/armv7 binaries only), so it cannot run an
   Android (Linux) kit. It can run a freestanding FreeBSD/armv7 test binary with raw syscalls.
8. Docs: docs/android.md's ABI table, docs/isa.md's hosts, docs/refs.md ([NDK-ABIS]: the NDK's ABI page with
   its version; [ARMARM7], [ARMARM5] and [AAPCS32] are already there).

Decisions for the user: (a) the A32/Thumb choice per block by price (the solver's choice) or per kit;
(b) armeabi-v7a's default model v7a (no NEON) when `XSPE_ANDROID_CPU` is empty.

## Open GitHub issues

- [#110](https://github.com/scarletnx/xspe/issues/110) — Dynamic generic target: the CPU and GPU cost models picked at run time (`cmake/costauto.cmake`, `cmake/hostcpu.cmake`, `cmake/hostgpu.cmake`)
- [#117](https://github.com/scarletnx/xspe/issues/117) — Formal holes: every defhost the descriptions call (`src/isa/vk/host.lisp:47`, `src/core/console.lisp`, `src/core/console.lisp:6`)
- [#247](https://github.com/scarletnx/xspe/issues/247) — cost: CPU models declare their clock in MHz, not a 1000 MHz assumption (`src/core/cost`, `src/isa/x86/cost`)
- [#256](https://github.com/scarletnx/xspe/issues/256) — run: every machine's window title names the game's ID after the first hyphen
- [#257](https://github.com/scarletnx/xspe/issues/257) — run: video out at the best mode by default, and each machine's native modes when asked (`src/run`)
- [#293](https://github.com/scarletnx/xspe/issues/293) — run: the control mode stops pumping window events while it waits for a command
- [#467](https://github.com/scarletnx/xspe/issues/467) — platform/macos: native Apple Silicon (arm64) and macOS host support (`tests/rec`)
- [#468](https://github.com/scarletnx/xspe/issues/468) — tests/rec, cmake: gate x86-64 JIT execution tests by host architecture and support non-x86 hosts (`tests/rec`, `tests/rec/tests.cmake`, `tests/isa/x86/tests.cmake`)
- [#522](https://github.com/scarletnx/xspe/issues/522) — platform/web, gpu/wgpu: WebAssembly (WASM) host/guest target and native WebGPU/WGSL backend (`src/present/raster.lisp`, `src/present/detile.lisp`, `src/rec/`)
- [#524](https://github.com/scarletnx/xspe/issues/524) — docs, refs: pin WebAssembly, WebGPU, WGSL specifications and reference projects (`docs/refs.md`, `docs/design.md`, `tools/ci/check-docs.py`)
- [#530](https://github.com/scarletnx/xspe/issues/530) — resolute/web, resolute/wgpu, cmake: WebAssembly platform resolute (XSPE_PLATFORM=web) and shared webgpu.h resolute (`cmake/dosplat.cmake`, `tools/ctil/resolute/sdl3/`)
- [#534](https://github.com/scarletnx/xspe/issues/534) — test, ci, skills: multi-level WASM and WebGPU validation harness and agent skills (`docs/design.md`, `docs/run.md`, `docs/tests.md`)
- [#554](https://github.com/scarletnx/xspe/issues/554) — tests/rec: the rec tests cannot run in an IA-32 host build (their lists load the x86-64 pairs) (`tests/rec`)
- [#760](https://github.com/scarletnx/xspe/issues/760) — Bare metal: boot a recompiled program with no OS under it (`tools/dosload`, `tools/ctil/resolute/dos/dosrt.c`, `tools/ctil/resolute/dos/vdpci.c`)
- [#1005](https://github.com/scarletnx/xspe/issues/1005) — tests/lib: hid_latency_sdl3 sees 1000 of 2000 changes late with SDL 3.4.18 (`tests/lib`)
- [#1028](https://github.com/scarletnx/xspe/issues/1028) — isel_hostisa_media fails on main: grv not loaded, then :cost-by-codec refused (`src/isel/grv.lisp`, `tests/media/tests.cmake:61`, `src/hostisa/media/ffmpeg.lisp`)
