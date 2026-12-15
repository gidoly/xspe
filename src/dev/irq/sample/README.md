<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/irq/sample` — Sample IRQ Controller

Instructional template showing how to model a reusable interrupt controller under `src/dev/irq/`.

## Modeling rules

- **Layout & package:** Declare `:dev.irq.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Deterministic line aggregation:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)), represent pending/enable/in-service bitmasks in MMIO registers, and drive `dev-irq` so machines in `src/sys/` wire it straight to the CPU exception/interrupt input.
- **No `machine.cmake` or host specifics:** Never reference host signals or platform threading APIs.
