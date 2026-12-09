# tools/dosload: XSPE.COM, the MS-DOS loader

XSPE.COM runs a 32-bit xspe program on MS-DOS. The program is an i386 ELF
that ctil lowered with the dos resolute (tools/ctil/resolute/dos). The
loader comes from [OPTN64] `dos/o64.asm`, translated to AT&T syntax
(docs/refs.md).

| File | What it is |
|------|------------|
| dosload.S | The loader. AT&T syntax, `.code16` and `.code32` parts. The header comment gives the system calls. |
| dosload.ld | The ld.lld script: a flat .COM at 0x100. |
| dosprog.cmake | `dos_program()`: compile and link a program for the loader. |
| dos86.py | Run a program in 86Box under FreeDOS, headless. |
| bench.py | The ms a frame of a DOS emulator binary in 86Box (gamerun_n64_dos). |
| CMakeLists.txt | Builds XSPE.COM (needs clang and ld.lld). |

## What the machine needs

- An i486 or later, with an FPU (the loader stops on a 386 or a 486SX).
- MS-DOS or FreeDOS with an XMS driver (HimemX). No EMM386 or other V86
  monitor: the loader switches the CPU to protected mode itself.
- XMS memory: the loader locks the largest block. Each 4 KiB page that the
  program touches takes one frame. Clean file pages are dropped when the
  frames run out. Written pages stay. 16 MiB is enough for the tests.

## Build a program and run it

The build makes XSPE.COM (`ninja dosload`, in `<build>/tools/dosload`).
A ctil program for DOS:

```
ctil --emit prog.c -R dos --prefix kit core.lisp ... prog.lisp
```

Then compile and link it as `dos_program()` in dosprog.cmake does: clang
`-m32 -march=i486 -ffreestanding -fno-pic -O2`, with `-DCTIL_PREFIX=kit
-DCTIL_ENV_PREFIX="KIT_" -DCTIL_MEM_WINDOW=0x40000000u` and
`-I tools/ctil/resolute/{dos,unix,common}`, the files `prog.c`, `dos/dos.c`,
`dos/dosrt.c`, `dos/vdpci.c`, `dos/isa.c`, `dos/sbhost.c`. Link with `ld.lld -m elf_i386 -static -e
_start --image-base=0x80400000` and `/usr/lib32/libcompiler_rt.a` (FreeBSD's
32-bit compiler runtime: 64-bit division). Do not link `/usr/lib32/libm.a`:
it uses SSE, which an i486 does not have. dosrt.c has the math.h functions
that the generated C uses.

On DOS: put XSPE.COM and PROG.ELF in one folder, then

```
XSPE PROG.ELF ARG1 ARG2
```

The loader does not look at the name. The emulator binary of an
`XSPE_PLATFORM=dos` build is `<build>/kit.<console>.<model>.<mode>`, with no
`.elf`. On DOS it has the name's first 8.3 part, `KIT.N64` for
`kit.n64.vr4300.hle` (docs/run.md, "MS-DOS"). dos86.py copies `--prog` to
`PROG.ELF`, whatever its name.

The command line is at most 126 bytes. `SET XSPECON=1` copies the console
to port 0xE9. `SET XSPEEXIT=1` writes the exit code to port 0xEA. Settings
are `KIT_<NAME>` variables (`SET KIT_FS_ROOT=C:\SAVE`): DOS keeps the
names in upper case. At the end the loader writes LOG.TXT (the console)
and the `xspe-dos:` report lines.

In 86Box (headless, a 486DX2-66 with 16 MiB):

```
tools/dosload/dos86.py --out work/run --loader <build>/tools/dosload/XSPE.COM \
    --prog PROG.ELF [--data FILE]... [--voodoo] [--machine 486|p5] -- ARG1 @1
```

`@1` is the first `--data` file as the guest sees it (`D:\F<hash>.<ext>`).
`--fs DIR` copies the folder DIR to `C:\RUN\FS` before the run and the
folder back to `<out>/fs` after it: a guest file system the program reads
and writes (the PS3's `--fs-root FS`). FreeDOS has no long names: a name
that is not an upper-case 8.3 name goes in as its DOS alias, with the
folder's `XSPENAME.LST` (below, "The guest's names"), and comes back
under its real name (`app_home/output.txt` as itself). The copy back
says, and does not stop at, an empty folder or a file mcopy refuses.
dos86.py needs: the 86Box binary with [OPTN64]'s `dos/86box.patch`
(`XSPE_86BOX`, default `~/86Box/build/src/86Box`), its ROM folder
(`XSPE_86BOX_ROMS`, default `~/86Box-roms`), the FreeDOS 1.4 Lite USB zip
(`FREEDOS_ZIP`, default `~/mb/FD14-LiteUSB.zip`). It makes the disks in
`XSPE_DOS_CACHE` (default `~/.cache/xspe-dos`, not tmpfs): `boot.img`
(FreeDOS, once) and `data.img` (FAT32, the `--data` files, under a lock).
The console is `<out>/con.txt`. The interpreted N64 runs in 16 MiB. A recompiled one needs `--mem 65536`. The machine settings: `machine = alfredo`,
`cpu_family = i486dx2`, `cpu_speed = 66666666`, `cpu_multi = 2`,
`fpu_softfloat = 1`, `mem_size = 16384`, `gfxcard = cl_gd5430_pci`;
`--voodoo` adds `voodoo = 1` and `[3Dfx Voodoo Graphics] type = voodoo_2`.

## The tests

`dos_hello` (tests/dos/hello.lisp), `lower_x87_dos` (tests/lower/x87.lisp),
`lower_fltdiff_dos` (tests/core/fltdiff.lisp), `lower_hostmem_dos`
(tests/core/hostmem.lisp), `lower_fmalias_dos` (tests/core/fmalias.lisp:
X_ALIAS) and `dos_vdcard`
(tests/dos/vdcard.lisp, with the Voodoo2) run in 86Box. They compare the
port 0xE9 output with golden files. Configure
with `-DXSPE_86BOX=... -DXSPE_86BOX_ROMS=... -DXSPE_FREEDOS_ZIP=...` to
register them (tests/dos/tests.cmake). Each takes about 35 s.

## What the DOS host gives

The dos resolute implements all of `unix.h`. These parts work:

- The console (fd 1 and 2: the screen, LOG.TXT, port 0xE9).
- The arguments, the settings and the DOS environment.
- Guest memory: one window of `CTIL_MEM_WINDOW` bytes at 0x40000000,
  zero pages on the first touch. The wide space at 0xC0000000 (at most
  768 MiB). Or, with `CTIL_MEM_REGIONS` (XSPE_HOST_MEM=regions, the PS3), a
  zero region of 256 MiB for each region r of offsets in the mask, at its
  own address `r << 28`: guest address = host address, as the unix
  resolute's regions (`CTIL_N(mem)` is 0; no displacement in an access).
  Regions 0 to 7 and C to E can be memory; 8 to B and F are refused (the
  loader's), and there is no wide space beside them. A guest access to a
  region that is not memory faults: the run ends with reason 7 and
  `cr2=` the guest address.
- The loader's places (linear addresses; dosload.S's header has the map):

  | Addresses | What | Pages |
  |---|---|---|
  | 0x00000000-0x7FFFFFFF | the program's regions (the window, the PS3's regions 0 to 7) | user |
  | 0x80000000-0x803FFFFF | the physical low 4 MiB a second time (the loader, DOS, the BIOS data, the text screen, the DMA buffer) | supervisor, but the DOS environment (read-only) and the DMA buffer |
  | 0x80400000-0x8FFFFFFF | the program's ELF | user |
  | 0x90000000 | the console's log (1 MiB) | supervisor |
  | 0xA0000000-0xA03FFFFF | the program's stack | user |
  | 0xB0000000-0xEFFFFFFF | the program's regions (the code cache at 0xB0000000, the wide space at 0xC0000000, the PS3's regions C to E) | user |
  | 0xF0000000-0xFF7FFFFF | X_MAPPHYS | user, uncached |
  | 0xFFC00000 | the page tables (PD[1023] = PD) | supervisor |

  The loader runs through the alias at 0x80000000 (its segments' bases).
  Linear 0 to 4 MiB is the program's: only while the CPU switches between
  real mode and paging (rm_call for DOS and the BIOS, the start, the end)
  is PD[0] the identity again. A stray access of the program to a
  supervisor page faults (reason 3, `err=` with bit 0 set); one to the
  program's ELF, stack or code cache does not.
- Two views of guest memory's pages (`host_fmem_share`, `_alias`,
  `_unalias`): X_ALIAS(to, from, len) maps the pages at to onto the frames
  of the pages at from (whole pages, the ranges apart; from's pages are
  paged in and then never evicted or freed), X_UNALIAS(to, len) gives to
  pages of its own again. A zeroed range (X_DISCARD) reads zeros at both
  views. The wide space's aliases are refused (no DOS machine has one).
- The audio ring on a Sound Blaster (`dos/sbhost.c`): X_DMAMAP(to, len)
  maps the pages at to onto the frames of the X_DMABUF buffer (whole
  pages, at most 64 KiB), so the mixer writes its ring, the card's DMA
  buffer, at its own guest addresses: no copy.
  X_IRQ(irq, port, sel) opens IRQ 3-7: the loader's stub writes sel's
  value (bits 23:16) to its port (bits 15:0) when sel is not 0, reads port
  (the card's acknowledge), counts the IRQ and sends the EOI; X_IRQN(irq)
  gives the count. sbhost.c and gushost.c wait on it with IF set.
- The keyboard (`dos/hiddos.c`, the dos input back end, docs/hid.md):
  X_IRQ(1, 0x60, 0) opens IRQ 1, whose stub puts every byte the 8042
  holds (status bit 0 set, bit 5, the mouse's, clear: QEMU's pckbd.c,
  *unverified* against IBM's or Intel's documents) into a ring of
  256; X_KBREAD(buf, max) empties the 8042 into the ring too, then
  copies the ring's bytes out, oldest first, so that it also works with
  IRQ 1 closed and takes what came while a real-mode call masked it.
  X_IRQN(1) counts the bytes taken. At the end the BIOS's masks come back
  and the BIOS's IRQ 1 handler has the keyboard again.
- Host files (`host-file-*`): open, size, read. A read of 64 KiB or more
  on page boundaries maps the file (X_MAPFILE) and does not copy it.
- The guest file system below `KIT_FS_ROOT` (default `KITFS`): open,
  read, write, seek, size, stat, mkdir, unlink (int 21h 41h), rmdir
  (3Ah), rename (56h; the target removed first), directory entries
  (4Eh, 4Fh), times (the find's date and time), ftruncate (40h with
  CX 0 at the size; longer: zeros written). These go through X_DOS (int
  21h with the given registers and a buffer: dosload.S's header). `/`
  becomes `\`.
- The guest's names: each component of a guest path has a DOS name in its
  folder. An 8.3 name in upper case is itself. An 8.3 name with lower-case
  letters is its upper-case form. Any other name (long, a byte 8.3 does
  not take, a device's name, `XSPENAME.LST`), or one whose upper-case
  form is another name's already, is an alias: up to 3 of its letters in
  upper case (`_` for a byte 8.3 does not take), `~`, 4 base-32 digits of
  an FNV-1a hash of its exact bytes and a salt (the next salt while the
  alias is taken), its extension when that is 1 to 3 letters 8.3 takes.
  The folder's `XSPENAME.LST` holds a line `ALIAS real-name` (CR LF) for
  each name that is not itself: the directory entries give the real
  names and hide the list; the names stay from run to run; names that
  differ in case only are two files. A name that has no line, whose
  upper-case form is an entry no line names (put there by DOS tools), is
  that entry. A list is at most 8 KiB, a listed directory 256 entries.
- Far folders: DOS takes a path of at most 66 bytes with its drive
  (FreeDOS 1.4: a mkdir of 67 failed, of 59 worked), and a PS3 path is
  deep. A new folder whose entries' whole DOS paths could pass 66 bytes
  (int 21h 60h gives the root's) is made at `ROOT\~FAR\<8 base-32 digits
  of a hash of its parent's DOS path and its name>`, and its parent's list
  names it by the line `*DIGITS real-name`: the folder's entries list it,
  rmdir removes it, a rename moves its line (to any folder). The root's
  `~FAR` is not listed.
- A write is committed (int 21h 68h): DOS sets a file's size in its
  directory entry at the close, and a run that stops with a file open (a
  timeout, a crash) keeps what was written, as on unix. A stat of an open
  file gives its handle's size.
- The clock: the TSC (a Pentium) or the PIT (an i486: 1193182 Hz). It
  never goes back: the loader runs channel 0 in mode 2 (one count a
  unit; mode 3 counts by two, twice a tick) and adds, at each read, the
  IRQ0 ticks since the last read and the count's change; a wrap seen
  before its IRQ0 is one tick, owed (dos_clock: 300000 reads, none back).
- The exit status, the fatal-error path (exit 70), a trap.
- The code cache of the recompiler: `host-code-commit` and `host-code-run`
  at 0xB0000000 (128 MiB, paged on use).
- PCI configuration (mechanism #1 or #2, found at the first use) and
  uncached physical mappings (X_MAPPHYS): the voodoo primitives of
  src/isa/voodoo/host.lisp.
- math.h for the i486 (dosrt.c). Do not link the host's 32-bit libm.a: it
  uses SSE.

The gaps (each is refused, and said once on the console when used):

- Host threads: none. A DOS build has the deterministic scheduler only
  (`XSPE_THREADS_HOST` off).
- The guest file system: a directory moved to another directory (MS-DOS
  renames a directory in its own folder only); a file's time set to the
  guest's date (the times are the DOS clock's). Host directory entries
  (`host-file-dirent`, `host-file-dirent-size`): none.
- Save states, audio output, the media layer (no FFmpeg), pads and the pad
  script: none.
- The PS3's disc key and licences, RSX dumps: none.
- The date (`host-time-usec 1`): 0.
- Memory above the XMS block: none. A program that touches more pages
  than the block has frames, and cannot drop clean file pages, stops with
  the report's reason.
- Pictures: only through a 3dfx Voodoo2 (the N64: src/sys/n64/showvd.lisp).
  The presenter (Vulkan) is not there: run with `--no-gpu`.
- Only the N64 and the PS3 were run on DOS (docs/run.md, "MS-DOS").
  Other machines build the same way, but nobody has run them.
