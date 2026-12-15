<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/video/sample` — Sample Video / Display Device

Instructional template showing how to model a reusable display controller, CRTC, or VDP under `src/dev/video/`.

## Modeling rules

- **Layout & package:** Declare `:dev.video.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Abstract scanout & graphics state:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)), post flips to `core`'s abstract `gfx` state (`gfx-flip` in [src/core/gfx/gfx.lisp](../../../core/gfx/gfx.lisp); see [docs/gfx.md](../../../../docs/gfx.md)), and reuse `:dev.video.fb` ([src/dev/video/fb/fb.lisp](../fb/fb.lisp)) for pixel format conversion and frame hashing.
- **Zero host display APIs:** Never reference `isa.vk`, `isa.dx12`, `hostisa.window.*`, SDL3, or X11 inside `src/dev/`.
