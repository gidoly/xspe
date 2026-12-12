<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/towns: FM Towns Marty

The FM Towns Marty machine (`-DXSPE_MACHINE=towns`, target `kit.towns.i486.hle`), running on
the unified IA-32 system-level CPU in `src/isa/x86/ia32` (`XSPE_I386_BUS`, `XSPE_I386_SYSTEM`).

## Implemented hardware and HLE

- **CPU (`machine.cmake`, `bus.lisp`, `sched.lisp`):** IA-32 (`i486` model, 16 MHz clock, 60 Hz
  frame cadence) in system mode with flat 32-bit protected-mode GDT/IDT setup, linear-to-physical
  translation when `CR0.PG` is enabled, and real `INT`/`IRETD`/`HLT`/`IN`/`OUT` execution.
- **Memory map (`bus.lisp`):**
  - `00000000h..003FFFFFh`: 4 MiB main RAM
  - `80000000h..8007FFFFh`: 512 KiB two-layer Graphics VRAM (Layer 0 + Layer 1)
  - `81000000h..8101FFFFh`: 128 KiB Sprite RAM (up to 1024 8-byte sprite attributes + patterns)
  - `C2000000h..C203FFFFh`: 256 KiB Font ROM
  - `C2180000h..C2180FFFh`: 4 KiB CMOS NVRAM
  - `FFFC0000h..FFFFFFFFh`: 256 KiB System ROM region (including `FFFE0000h` IDT trap page)
- **Video & compositor (`video.lisp`, `present.lisp`, `show.lisp`):** 320x240 scan-out via
  `src/host/present`, supporting two priority-ordered VRAM layers in 15-bit `GRB555`, 8-bit
  256-colour, and 4-bit 16-colour modes with the 256-entry RGB palette (`FD90h..FD96h`), plus
  16x16 hardware sprites (both 16-colour indexed and direct `GRB555` patterns with H/V flip).
- **I/O ports (`hw.lisp`):** Master/Slave 8259 PIC (`0000h..0012h`), System/Power control
  (`0020h`, `0022h`), 1 µs free-running timer (`0026h`/`0027h`), Machine ID (`0030h`/`0031h` =
  `0004h`), 8253/8254 PIT (`0040h..0046h`), CRTC (`0440h..0443h`), Video Out (`0448h`/`044Ah`),
  Sprite controller (`0450h`/`0452h`), CD-ROM (`04C0h..04CEh`), Joypads (`04D0h`, `04D2h`,
  `04D6h`), YM2612 FM (`04D8h..04DFh`), RF5C68 PCM (`04F0h..04F7h`), Palette DAC (`FD90h..FD96h`),
  and Video mode (`FDA0h`).
- **Towns OS / Phar Lap HLE (`dos.lisp`, `loader.lisp`):**
  - Loaders for Phar Lap `.EXP` (`MP` and `P3`), IA-32 `ELF32`, and raw flat 32-bit binaries.
  - Real IDT trap gates dispatching declarative `src/core/hook.lisp` (`deftowns-int` / `hook-syscalls`)
    handlers for `INT 21h` (console output, time, DOS/Towns OS version, heap allocation, clean exit)
    and `INT 90h` TBIOS (screen/VRAM query, VBlank/present, joypad read).

## Tests

- `towns_dev`: unit tests for physical memory, CRTC/palette/layers/sprites compositor, I/O ports,
  and Phar Lap `.EXP` / `ELF32` loaders.
- `towns_low` & `lower_towns_low`: executes a 32-bit IA-32 program exercising I/O ports, `INT 21h`,
  `INT 90h`, Layer 0 + Layer 1 + Sprite rendering, and verifies deterministic frame hash and pixels.
- `towns_mkimg`, `towns_kit_exp`, `towns_kit_elf`: builds both a Phar Lap `MP` `.exp` and an
  IA-32 `ELF32` executable and runs them end-to-end through `kit.towns.i486.hle`.
