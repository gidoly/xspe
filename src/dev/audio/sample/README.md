<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/audio/sample` — Sample Audio Device

Instructional template showing how to model a reusable audio chip under `src/dev/audio/`.

## Modeling rules

- **Layout & package:** Follow the 2-level convention in [src/dev/README.md](../../README.md) (`package.lisp` declaring `:dev.audio.sample`, `files.cmake` appending to `XSPE_LISP`).
- **Declarative device state:** Derive from `:dev` (`(:include dev)`) in [src/dev/dev/dev.lisp](../../dev/dev.lisp) for the 32-bit register file, byte-lane merging, W1C status bits, IRQ lines, and one-shot `dev-refuse` diagnostics.
- **Abstract `core:audio` interface:** Use `defaudbank`, `aud-q15`, `aud-sat16`, `aud-evq`, and `aud-rs` from [src/core/audio/audio.lisp](../../../core/audio/audio.lisp) (see [docs/audio.md](../../../../docs/audio.md)) instead of referencing host mixers or audio backends (`sdl3`, `alsa`, `pulse`, `hostisa.*`).
- **No `machine.cmake` or host specifics:** Machines in `src/sys/` wire the device onto their bus and choose the host audio backend at build time.
