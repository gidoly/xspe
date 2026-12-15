<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/bus/sample` — Sample Bus Device

Instructional template showing how to model a reusable bus or bridge under `src/dev/bus/`.

## Modeling rules

- **Layout & package:** Declare `:dev.bus.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Declarative decoding & routing:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)), keep slot/window tables fixed-size and allocation-free, and report unmapped accesses once via `dev-refuse`.
- **Abstract bus interface:** CPU-to-memory bus routing uses `defbus` / `defbusmap` in [src/core/bus.lisp](../../../core/bus.lisp) (see [docs/bus.md](../../../../docs/bus.md)).
- **No `machine.cmake` or host specifics:** Board address maps belong in `src/sys/<machine>/`.
