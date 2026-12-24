<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/hurd: GNU Mach's traps and the Hurd's remote procedures

Package `OS.HURD`. A Hurd program has no system call for a POSIX call. Its C library sends a message with `mach_msg`
to a server: a file's, the process server or the kernel. This layer answers those messages for a guest on x86-64,
with the shared semantics of [`src/os/unix`](../unix/README.md) and what [`src/os/mach`](../mach/README.md) shares
with Darwin.

| File | What |
|---|---|
| `package.lisp`, `files.cmake` | the area |
| `model.lisp` | the declaration forms, all read at transpile time |
| `gen/traps.lisp` | GNU Mach's traps: number, name, argument count |
| `gen/consts.lisp` | the Hurd's errno and open flags, and Mach's message and kernel codes |
| `gen/rpc.lisp` | each routine of nine interfaces: message id and the type of each item |
| `hurd.lisp` | the trap convention, and the procedures that glibc uses for each shared POSIX call |
| `msg.lisp` | the message header, the item types and a reply |
| `serve.lisp` | the servers, and `define-hurd-dispatch` |

`gen/` is made by `tools/osgen/osgen.py hurd` (`tools/osgen/hurd.py`) from the GNU Mach, Hurd and glibc files that
`cpmfile.json` pins (`osgen-hurd:*`). The `.defs` reader runs them through `gcc -E` first. The ids and item types of
its output were compared with the stubs that [MIG] makes from the same files.

## Use

`(define-hurd-dispatch NAME)` is `(NAME number a0 a1 a2 a3 a4 a5)`: the trap's number register and its six argument
registers, and the result in `rax`. A machine gives the files with `os.unix:unix-path-open`; a name that starts with
`/` is below the root. `(hurd-port :stdout)` is the name of a port that a program starts with.

## Served

The self traps, `syscall_mach_port_deallocate` and `mach_msg`. By `mach_msg`: `io_read`, `io_write`, `io_seek`,
`dir_lookup`, `file_set_size`, `mach_port_deallocate`, `proc_getpids`, `proc_mark_exit` and `task_terminate`. These
carry `_exit`, `read`, `write`, `open`, `openat`, `close`, `lseek`, `getpid` and `getppid`.

## Refusals

A routine with no server gets `MIG_BAD_ID`, an item of the wrong type `MIG_BAD_ARGUMENTS` (one of a fixed size out of
line too), and a trap that is not served `KERN_INVALID_ARGUMENT`, each with its name or number in the log. A name that is no port is
`MACH_SEND_INVALID_DEST`.

## Gaps

- The loader of a Hurd program and `exec_startup`, which give a program its ports, are not described.
- No kit that runs on the Hurd makes these calls: the declarations answer a guest only.
- x86-64 only. i386 has a different message layout; its traps and messages are not declared.
- Guest addresses are the low 32 bits, as in `src/os/unix`. A message above 4 GB is refused.
- `mach_msg` is a send and then a receive, of one reply, with no timeout or notification.
- `io_read` gives at most 2048 bytes (what a reply holds inline), so a longer read is short.
- `io_read` and `io_write` use the file's own offset only.
- `dir_lookup` with `O_TRUNC` truncates the file itself; a Hurd file system leaves that to `file_set_size`, which
  here takes only the size that the file has. A lookup with no read or write access (for `stat`) is refused.
- A second `dir_lookup` of a file gives a new port. Port reference counts (`mach_port_mod_refs`) are not described.
- An end by a signal is refused.
