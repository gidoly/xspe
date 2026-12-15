<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/os/sample` — Sample OS and HLE Layer

Instructional template demonstrating how to write an ISA-parametric OS/ABI/HLE layer under `src/os/` following [src/os/README.md](../README.md).

## Scope

- **Package:** `:os.sample` (`(:use :cl :core :lib)` — no guest ISA or host-backend API dependency).
- **Abstract interfaces:**
  - **Audio (`core:audio`):** [src/core/audio/audio.lisp](../../core/audio/audio.lisp) (`aud-rs`, `aud-rs-set`, `aud-rs-feed`, `aud-sat16`) feeding `lib:audio-put`.
  - **Graphics (`core:gfx`):** [src/core/gfx/gfx.lisp](../../core/gfx/gfx.lisp) (`make-gfx`, `gfx-clear`, `gfx-flip`).
  - **Input (`lib:hid`):** [src/lib/hid.lisp](../../lib/hid.lisp) (`host-hid-sample`).
- **ISA-parametric hooks:** Boards in `src/sys/<machine>/` compose `set(XSPE_MACHINE_OS sample)` in `machine.cmake` ([docs/machines.md](../../../docs/machines.md#directory-layout-and-os-layers)) and override `notinline` ABI hooks (`sample-os-read-arg`, `sample-os-write-ret`).
- **No `machine.cmake`, no host backends:** Never reference `isa.vk`, `isa.dx12`, `hostisa.*`, or `XSPE_GPU`/`XSPE_HOST` conditionals.
