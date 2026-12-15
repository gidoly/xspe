<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/mem/sample` — Sample Memory Controller

Instructional template showing how to model a reusable memory controller, mapper, or DRAM/SRAM subsystem under `src/dev/mem/`.

## Modeling rules

- **Layout & package:** Declare `:dev.mem.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Core memory primitives:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)) and express backing transfers via `core`'s `mem-read`/`mem-write` or `wmem-read`/`wmem-write` ([src/core/mem.lisp](../../../core/mem.lisp)), keeping host `mmap` / `VirtualAlloc` details inside resolutes.
- **No `machine.cmake` or host specifics:** Board RAM maps belong in `src/sys/<machine>/`.
