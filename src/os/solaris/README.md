<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/solaris: Oracle Solaris 11.4

Packages `OS.SOLARIS.AMD64` and `OS.SOLARIS.SPARC` (32-bit), over [`src/os/unix`](../unix/README.md), with the
errno values that [`src/os/sysv`](../sysv/README.md) declares. A system call is a C library function
[SOLINTRO], so the system is bound at `libc.so.1` by symbol [SOLLIBC].

**Sources: Oracle's reference manuals and the System V ABI only. Never use illumos, CDDL or Solaris source code.**

| File | What |
|---|---|
| `consts.lisp` | errno [SOLINTRO]; SPARC's open and mapping constants [SYSVSPARC] |
| `solaris.lisp` | the conventions, the libraries' symbols and the systems |

## Composing from a machine

As `src/os/sysv`: `define-unix-dispatch`, `define-unix-binder`, and `unix-result-errno` for the program's errno.

## Gaps

- No machine uses this layer. No loader, no import thunks, no errno object (`___errno` is refused).
- AMD64: `open` and `openat` are refused. No document that was read gives the values of the open flags, and the
  mapping constants are not declared. So a guest cannot open a file.
- SPARC: the open and mapping constants are those of the System V supplement, third edition. That Solaris 11.4
  keeps them is *(unverified)*. `openat` is refused: the supplement gives no `AT_FDCWD`. The large file symbols
  are refused.
- Not declared: SPARC V9 (64-bit) and 32-bit x86, the structure layouts, the signals, and `exit` (it is not
  `_exit`). No `_name` synonym is bound: [SOLLIBC] lists none for these calls.
