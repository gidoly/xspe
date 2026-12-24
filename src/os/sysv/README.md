<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/sysv: System V Release 4

Packages `OS.SYSV.I386` and `OS.SYSV.MIPS`, over [`src/os/unix`](../unix/README.md). The system is described at its
library boundary: a program imports the services from the C library by name, and the ABI does not define their traps
[SYSVGABI]. Edition 4.1 of the generic ABI removed `libsys`: its services are in `libc.so.1`. The MIPS supplement
still names `libsys`.

**Sources: the published ABI, its processor supplements and the SVID only. Never use System V source code.**

| File | What |
|---|---|
| `consts.lisp` | errno, open and mapping constants of each supplement [SYSVI386] [SYSVMIPS] |
| `sysv.lisp` | the conventions, the libraries' symbols and the systems |

## Composing from a machine

`(define-unix-dispatch NAME sysv-i386)` answers a call by its binding id, and `(define-unix-binder NAME sysv-i386)`
gives the id of an imported symbol. The machine loads the program, resolves its imports, reads the arguments as the
ABI's C call passes them, and writes `unix-result-errno` to the program's `errno`.

## Gaps

- No machine uses this layer. No loader, no import thunks, no `errno` object (`errno`, `__thr_errno`).
- Served: what `src/os/unix` serves. `_fxstat` is refused. A symbol that is not listed is not bound.
- Not declared: the `_exit` trap of the Intel386 supplement (`%eax` = 1, `lcall $7, $0`), the structure layouts, the
  signals, and `sysconf`'s names.
- Not read: the SVID, and the supplements for other processors (SPARC, m68k, m88k, PowerPC).
