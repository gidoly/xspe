<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/crypto/sample` — Sample Crypto Device

Instructional template showing how to model a reusable cryptographic engine or security accelerator under `src/dev/crypto/`.

## Modeling rules

- **Layout & package:** Declare `:dev.crypto.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Shared primitives:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)) and reuse `src/lib/` cipher/hash helpers (`aes-set-key`, `aes-ecb-encrypt`, `sha256-message` in [src/lib/aes.lisp](../../../lib/aes.lisp)) rather than re-implementing algorithms or calling host crypto APIs.
- **No `machine.cmake` or host specifics:** Never reference host libraries or `hostisa.*`.
