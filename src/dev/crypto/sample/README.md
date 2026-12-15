<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/crypto/sample` — Sample Crypto Device

Instructional template showing how to model a reusable cryptographic engine or security accelerator under `src/dev/crypto/`.

## Modeling rules

- **Layout & package:** Declare `:dev.crypto.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Shared primitives:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)) and reuse `src/core/crypto/` cipher/hash helpers (`aes-set-key`, `aes-ecb-encrypt` in [src/core/crypto/aes-modes.lisp](../../../core/crypto/aes-modes.lisp), `sha256-message` in [src/core/crypto/sha256.lisp](../../../core/crypto/sha256.lisp)) rather than re-implementing algorithms or calling host crypto APIs.
- **No `machine.cmake` or host specifics:** Never reference host libraries or `hostisa.*`.
