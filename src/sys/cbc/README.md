# src/sys/cbc - the C bitcode as a machine

Package `SYS.CBC.MAIN` (uses `CL`, `CORE`, `LIB`, `ISA.CBC` and `RUN`). The C bitcode of `src/isa/cbc` is what
`tools/xcc` lowers C to; this machine runs one such program, as a process runs one: its words recompiled onto the
CPU host (`src/isel/cbcx86.lisp`, `src/rec/cbcx86.lisp`), its system calls (`sys`, `src/isa/cbc/sys.lisp`)
answered by the platform's resolute, its exit status the binary's. `-DXSPE_MACHINE=cbc` makes a binary of it
(docs/run.md, "The C bitcode"). It is how xspe runs C it compiled itself: `ctil` built by `xcc` (#214).

| File | Contents |
|---|---|
| `machine.cmake` | The build's guest (`cbc`), its mode and its recompiler. |
| `main.lisp` | The machine in the binary: IMAGE read through the platform's host files, the program's arguments, the run interface's hooks (`src/run/machine.lisp`). |

## Use

```sh
xcc --exe hello.exe hello.c tools/xcc/libc/start.c tools/xcc/libc/stdio.c tools/xcc/libc/sys.c \
    tools/xcc/libc/malloc.c tools/xcc/libc/ctype.c tools/xcc/libc/stdlib.c
build-cbc/kit --deterministic --log 0 hello.exe -- one two
```

IMAGE is what `xcc --exe` writes (tools/xcc/README.md): fourteen 64-bit little-endian words (the magic
`CBCEXE04`, the base, the entry, the number of words, the flags, the TLS block's size, the address and size of its
initial values, the bytes after the words that start as zeros, the host table's address and number of entries, the
code words, the symbol table's place in the file and count), then the words, loaded at the base, then the symbol
table, which the machine does not read; the zeroed bytes follow the words. An image with an older header
(`CBCEXE01` to `CBCEXE03`) is refused: rebuild it. An image with a host table is refused too: this machine calls no host function.
The flags must be 0: bit 0, the native memory mode, is an ahead-of-time image's. The one thread's TLS block (at
most 1 MiB) is from the stack's top to 1 GiB, its initial values copied and the rest zero, and r252, the thread
pointer, holds its address. The program starts at its entry,
`__xcc_start` (`tools/xcc/libc/start.c`), which calls `main` and `exit`. Its argument 0 is IMAGE and the rest
are those after `--`. At the start r255, the stack pointer of xcc's convention, is 1 GiB less 1 MiB, below the
pages the sys call `map` gives (1 GiB and up), and r254, the return address, is a `halt`.

The run ends when the program calls `exit` or runs a `halt`: the binary's exit status is r0's low 8 bits, as a
process's. Any other exception (an illegal word, a division by zero) stops the run with the exception and the pc,
and status 3. `--deterministic` runs it as fast as the host goes, with no pacing and no pace line in the output;
`--log 0` leaves the output the program's alone. A "frame" is a slice of 1000000 instructions (for `--frames` and
the watchdog); the virtual clock counts 1000 instructions a microsecond, a nominal rate.

## Gaps

- No state loads: a program's state is also the host files it opened and the pages the resolute mapped, which
  no state holds. A load is refused with that reason.
- Each resolute answers the sys call (`HOST-CBC-SYS`: unix, win32, dos). On DOS a path is DOS's as given (8.3
  names, 127 bytes, no `--fs-root`), the real time is 0 (DOS has no date: said once), and a seek's offset is 32
  bits (`EOVERFLOW` past it). On Windows a file is opened in binary, and a rename replaces its target as on unix.
- The first 64 registers are the ones host registers may hold (`src/rec/cbcx86m.lisp`, `:held`); xcc's stack
  pointer, r255, is read from the state where a block uses it.

## The command line

`kit [options] IMAGE [-- ARGS]`. The options and settings of every machine, what the command line refuses and
what a run says first are in [docs/run.md](../../../docs/run.md#options-of-every-machine). This page has the
machine's own.

<!-- modes -->
Modes: `lle` (the only one; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `-- ARGS` | none: the program's argument 0 alone | the program's arguments 1 and on: the kit reads no option after `--` |
