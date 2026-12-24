<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/hpux: HP-UX

Packages `OS.HPUX.PA32` and `OS.HPUX.IA64`, over [`src/os/unix`](../unix/README.md). HP-UX is described at its library
boundary, by symbol name. It gives no stable system-call numbers, and none is declared.

**Sources: HP's reference and the runtime documents only [HPUXREF2] [PARUN32] [IA64CONV]. Never use HP-UX source code
or headers, or another system's HP-UX compatibility tables.**

| File | What |
|---|---|
| `abi.lisp` | the calling conventions: 32-bit PA-RISC and 64-bit Itanium |
| `hpux.lisp` | the conventions, the C library's symbols and the systems |

`(define-unix-dispatch NAME hpux-pa32)` answers a call by its binding id, and `(define-unix-binder NAME hpux-pa32)`
gives the id of an imported symbol.

## Gaps

- No machine uses this layer. No loader, no import glue, no `errno` object.
- Served: `_exit`, `read`, `write`, `close` and `getpid`. `open` and `lseek` are refused: their argument values are not
  in the documents. So `read` has no descriptor to read, and fails.
- No errno value is declared, ENOSYS too. A call that fails or is refused gives -1, stores no `errno` and is said by
  name.
- 64-bit PA-RISC and the 32-bit Itanium model are not declared: no cited document gives them for HP-UX.
- Only `_open` is bound as a synonym. Itanium imports that name a library are not bound.
