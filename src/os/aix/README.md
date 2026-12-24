<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/aix: AIX

Packages `OS.AIX.PPC32` and `OS.AIX.PPC64`, over [`src/os/unix`](../unix/README.md). AIX is described at its library
boundary, by symbol name. It gives no stable system-call numbers, and none is declared.

**Sources: IBM's published documentation only [AIXBTR] [AIXLINK]. Never use AIX source code or headers.**

| File | What |
|---|---|
| `abi.lisp` | the linkage convention, 32-bit and 64-bit [AIXLINK] |
| `aix.lisp` | the conventions, the symbols of `libc.a` and the systems |

`(define-unix-dispatch NAME aix-ppc32)` answers a call by its binding id, and `(define-unix-binder NAME aix-ppc32)`
gives the id of an imported symbol.

## Gaps

- No machine uses this layer. No loader, no import glue, no `errno` object.
- Served: `_exit`, `read`, `write`, `close` and `getpid`. `open` and `lseek` are refused: their argument values are not
  in the documents. So `read` has no descriptor to read, and fails.
- No errno value is declared, ENOSYS too. A call that fails or is refused gives -1, stores no `errno` and is said by
  name.
- `fstat` is refused: the layout of `struct stat` is not declared.
- An import that names a member (`libc.a(shr.o)`) is not bound: the machine gives the archive's name only.
- The 64-bit-file symbols (`open64`, `lseek64`, `llseek`) and `dup` are not listed.
