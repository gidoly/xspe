<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/os/ps1`: the PS1's BIOS

The BIOS in the PS1's ROM is its kernel and its C library. xspe answers its calls for a guest, on the PS1's hardware
([src/sys/ps1](../../sys/ps1/README.md)), with the R3000A of `src/isa/mips` as the guest ISA. A call is declared here
once, so that a kit which runs on a PS1 can take the same declarations. No kit does that yet.

- `svc.lisp` (package `OS.PS1`): one `defsvc-decl` for each call of the A, B and C tables and for `SYS(0)` to
  `SYS(3)`: number, name, result and arguments ([`svcdef.lisp`](../svcdef.lisp)). `#xA2A` is `A(2Ah)`. A declaration
  with no `:ret` names a call that nothing answers yet.
- `files.cmake`: the declarations alone.
- `bios/` (package `SYS.PS1.BIOS`, the sub-area that the machine selects with `os/ps1/bios`): the HLE BIOS, described
  below. A body takes its numbers and prototype from the declaration: `(defbios :a "memcpy" body...)`, and
  `(defps1-sc "EnterCriticalSection" body...)` for `SYS(n)`.

A call that nothing answers returns 0, is counted, and is named at `--log 2`: `bios: no A(07) isatty ra ...`.

The bodies use `SYS.PS1` (the CPU, the bus, the disc, the memory cards). They are not parametrised over the machine
state.

## The HLE BIOS (`bios/`)

No BIOS image is needed. The kernel's RAM (0000h-FFFFh) is laid out as the real one's ([PSXSPX] "BIOS Memory Map"):
vectors at 80h/A0h/B0h/C0h jump into a trap range of the ROM's addresses (BFC10000h-BFC1FFFFh) that the run loop
hands to the HLE; the A, B and C tables in RAM point there (games patch them). The functions are Lisp (`calls.lisp`):

- the C library: strings, memory, numbers, heap, printf to the console,
- files on the disc's ISO 9660 (cdrom: paths), PS-X EXE loading and Exec (`files.lisp`),
- events (EvCBs in RAM: open, enable, test, wait, deliver), threads (TCBs), root counters,
- the pads (InitPAD/StartPAD buffers at vblank), the GPU helpers, interrupt chains (SysEnqIntRP),
  SetCustomExitFromException,
- memory cards (`_card_info` and the sector functions on the cards of `--cards`, and their files on "bu00:" and
  "bu10:": open and make, read, write, lseek, close, firstfile2/nextfile, erase, rename, format, `bu.lisp`),
- the exception handler (interrupts, syscalls 1-3, breaks).

`--bios FILE` runs a real BIOS image instead (untried: no image at hand).

The ROM's Kanji font, which Japanese programs draw their text from (B(51h) Krom2RawAdd gives a Shift-JIS code's glyph
address): charsets 2 and 3 at BFC66000h and BFC69D68h as [PSXSPX] "BIOS Character Sets" places them, with OpenBIOS's
glyphs, the public domain Shinonome 14-dot font in the BIOS's 16x15 format ([OPENBIOSFONT]), which `cmake/ps1.cmake`
fetches at configure time and embeds in `<build>/gen/ps1font.lisp` so the kit carries them with no build-machine path;
the boot copies them into the ROM (`kanji.lisp`). A build that could not fetch them says so at boot,
and Krom2RawAdd answers -1. The 8x15 charsets past them (ASCII, BFC7F8DEh) are not there.

Guest functions the BIOS calls (event callbacks, interrupt handlers, qsort's comparison) run on the machine as the
real BIOS's do: the HLE sets the CPU up to call one with its return address at BFC1FFF0h, and resumes from a
continuation frame when it returns (`kernel.lisp`); the host never recurses into the machine.

The boot: the hardware as the BIOS leaves it, SYSTEM.CNF's BOOT, TCB, EVENT and STACK, the executable loaded and
started in kernel mode with interrupts off. `--exe` side-loads a PS-X EXE instead.

Tests: `tests/sys/ps1` (`ps1_bios`, `ps1_hookdecl`, `ps1_kanji`, the disc runs).
