<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/coproc/sample` — Sample Coprocessor Device

Instructional template showing how to model a reusable coprocessor or fixed-function accelerator block under `src/dev/coproc/`.

## Modeling rules

- **Devices vs. ISAs:** Fixed-function MMIO/DMA accelerators live in `src/dev/coproc/`; programmable coprocessors with an instruction set live in `src/isa/` (see [docs/processors.md](../../../../docs/processors.md)).
- **Layout & package:** Declare `:dev.coproc.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Declarative MMIO & DMA:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)) and use `dev-dma-read32` / `dev-dma-write32` over `core`'s wide physical address space (`wmem-read` / `wmem-write`), with zero host-backend APIs.
