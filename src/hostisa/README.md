<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Host-Only APIs and Command ISAs (`src/hostisa`)

`src/hostisa/` models **host-only OS, platform, driver, windowing, wait, and submission bindings** as declarative command ISAs and wire-layout/thunk packages ([docs/hostisa.md](../../docs/hostisa.md)).

## Strict boundary: `src/hostisa/` vs `src/isa/`

> **CRITICAL RULE:** `src/hostisa/` is **strictly for host-only OS, platform, driver, windowing, and submission bindings that are NEVER guest ISAs** (for example X11/XCB, Wayland, Win32 GDI/D3DKMT, Direct3D 8 fixed-function calls, `kevent`/`epoll`/`io_uring`, DRM/KMS page flips, ALSA/PulseAudio/PipeWire, FFmpeg, evdev).
>
> **If an architecture or API can EVER be used as a guest too** (such as `x86`, `a64`, `rv64`, `vk`, `spirv`, `dxil`, `mtl`, `rdna`, `i915`, `adreno`, `cuda`, `voodoo`), **it MUST go in [`src/isa/`](../isa/README.md)** — never here. Duplicate descriptions are forbidden: ISAs in `src/isa/` annotate their waits in `src/isa/<isa>/wait.lisp` and are referenced via `:api :<isa>`.

## Layout

- **`cpu.lisp`:** Host CPU callee-saved register footprints and save costs for fiber switches (`defhostcpu` in `:isel`).
- **`<option>/<host>.lisp`:** Per-back-end command ISA schedules (`defhostisa`, `defhostcmd` in `:isel`, loaded by `cmake/hostisa.cmake` for `platform`, `gpu`, `window`, `input`, `audio`, `wait`, `media`).
- **`<binding>/` (`d3d8/`, `d3dkmt/`, [`sample/`](sample/README.md)):** Multi-file host-only wire-struct/thunk/planner packages (`package.lisp`, `files.cmake`, `*.lisp`) using `core` (`defkmd-struct`, `defhost`, `defcallapi`) without guest ISA state.
