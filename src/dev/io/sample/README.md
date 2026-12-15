<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/sample` — Sample I/O Device

Instructional template showing how to model a reusable GPIO, serial, or parallel I/O peripheral under `src/dev/io/`.

## Modeling rules

- **Layout & package:** Declare `:dev.io.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Declarative register model:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)), use `dev-merge` / `dev-store` / `dev-w1c` for byte-lane-safe MMIO, and expose line state through `dev-irq`.
- **No host I/O calls:** Keep host console/PTY/serial wiring in `src/sys/` or `tools/ctil/resolute/`, never inside `src/dev/`.
