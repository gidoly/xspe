<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/misc/sample` — Sample Miscellaneous Device

Instructional template showing how to model reusable board glue or firmware configuration blocks under `src/dev/misc/`.

## Modeling rules

- **Layout & package:** Declare `:dev.misc.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Declarative state:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)), keep slot tables fixed-size, and refuse unsupported selectors once via `dev-refuse`.
- **No `machine.cmake` or host specifics:** Machine-specific firmware blobs or board wiring belong in `src/sys/<machine>/`.
