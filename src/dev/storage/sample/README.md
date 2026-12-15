<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/sample` — Sample Storage Device

Instructional template showing how to model a reusable block, flash, or disk controller under `src/dev/storage/`.

## Modeling rules

- **Layout & package:** Declare `:dev.storage.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Shared block medium & DMA:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)), transfer via `dev-dma-read*`/`dev-dma-write*`, and back real disks/SD cards with `:dev.storage.blk` ([src/dev/storage/blk/blk.lisp](../blk/blk.lisp)) for raw/sparse images and `.xov` overlays.
- **No `machine.cmake` or host specifics:** Never call host filesystem APIs directly from `src/dev/`.
