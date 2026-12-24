<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/nes: Nintendo Entertainment System

The machine: the 2A03 (src/isa/m6502's `rp2a03` model: the NMOS 6502 core without
decimal mode), its APU, the 2C02 PPU, the controllers and the cartridge. A build with
`-DXSPE_MACHINE=nes` runs it (`build-nes/kit.nes.rp2a03.hle`, docs/run.md). The bar it is built to is
AccuracyCoin's 147 tests, which Amberlith runs (`tools/autotests.py accuracycoin`).

The 2A03 runs in its interpreter, on the machine's bus as the Atari 2600's 6507 does
(`XSPE_M6502_BUS`): each read or write of the CPU is a cycle of twelve master clocks,
in which the PPU makes its dots and the APU its cycle (`mem.lisp`). The machine has no
firmware the games call: hle, mle and lle are the same machine.

## The areas

| File | What it holds |
|---|---|
| `sched.lisp` | the master clock, the CPU's cycles, where each memory sits in guest memory, the IRQ sources |
| `cart.lisp` | the iNES header, the image read in, PRG RAM's save (`--saves`) |
| `mapper.lisp` | the mappers (NROM, MMC1, UxROM, CNROM, MMC3): the PRG and CHR banks, PRG RAM, the nametables' wiring, the MMC3's IRQ on the PPU's A12 |
| `present.lisp` | the 512 colours from the 2C02's signal, the screen's hash (`--frame-hash`), a frame's end |
| `ppu.lisp` | the PPU's registers, its I/O latch and its decay, its memory, VBlank and the NMI, dot by dot |
| `render.lisp` | what `src/isa/ppu2c02` is given: its memories, the screen's lines, the dot's run |
| `apu.lisp` | the frame counter and its IRQ, the channels' length counters, envelopes, sweeps and linear counter, the DMC (timer, output unit, reader, IRQ), `$4015`, the channels' sound and the mixer at 48 kHz |
| `pad.lisp` | the two controllers' shift registers and their strobe |
| `mem.lisp` | the memory map, the data bus, a CPU cycle's clocks and the NMI's sampling, the sprite DMA and the DMC's |
| `boot.lisp` | power on and reset |
| `loop.lisp` | the run loop |
| `show.lisp` | the screen through the presenter (the binary's) |
| `main.lisp` | the binary's entry: its options, boot, a frame's run, the status and the summary |

## The facts and where they come from

Each fact is [NESDEV]'s (docs/refs.md) unless a file names another; the files name the
page they used. AccuracyCoin's tests ([ACCURACYCOIN]), each checked on an NTSC console
(RP2A03G, RP2C02G), are what the timings are held to.

## Choices this description makes

- The memories start at 0 at power on; the CPU and PPU clocks are aligned at the
  master clock's 0.
- A CPU read's access falls five master clocks into its cycle, a write's seven.
- The APU's get cycles are the even CPU cycles.
- The PPU's I/O latch decays after 600 ms.
- A PPUMASK write takes effect 3 dots after it: AccuracyCoin gives 2 to 5 by the PPU and
  the clock alignment, and 3 is the one at which its tests pass with the alignment above.
- The CPU takes the PPU's NMI output a master clock before its cycle ends.
- The colours come from the 2C02's measured signal levels decoded as YUV, with no
  copied palette (`present.lisp`); the 2C07 takes the same colours, its emphasis bits for
  red and green swapped.
- PAL (`--tv 2`): a master clock of 26.601712 MHz, a CPU cycle of 16 of it and a dot of 5,
  312 lines with no skipped dot, the APU's own frame counter steps, noise and DMC periods.
  The 2A07's accesses are taken 7 and 9 master clocks into its cycle, the 2A03's fraction.

## What is not described yet

- The picture's last corners (AccuracyCoin): the OAM corruption a mid-frame rendering
  change makes ("OAM Corruption"), `$2007`'s read buffer two dots after the read and its
  conflicts with the fetches ("$2007 Stress Test"), the rest of the buffer `$2004` reads
  ("$2004 Stress Test"), the PPU address bus under a `$2007` read or a `$2006` write during
  the fetches ("ALE + Read", "Hybrid Addresses"), where the serial-in strip lands ("BG
  Serial In"), and the dot `$2002`'s sprite flags are set at ("$2002 flag timing").
- SHA, SHX, SHY and SHS with RDY, and the interrupt sequence's NMI timing (BRK and IRQ
  hijacked): src/isa/m6502's.
- The console's other audio filters (a 667 Hz high-pass, a 14 kHz low-pass).
- Mappers past 0-4: an image that names another is refused by its number.
- PAL's OAM refresh during its long vertical blank, and the 2A07's own DMA quirks.

## Options

The options of every machine are in
[docs/run.md](../../../docs/run.md#options-of-every-machine). This page has
the machine's own.

<!-- modes -->
Modes: `hle`, `mle`, `lle` (the first is the default; `-DXSPE_MODE`). They are the same machine: it has no firmware
the games call.

<!-- options -->
| Option | Default | |
|---|---|---|
| `--saves` | off: none kept | battery RAM kept in `FS-ROOT/nes/NAME.sav`, NAME the image's file name |
| `--frame-hash N` | 0: never | print `frame F hash H size 256x240` every N frames: an FNV-1a hash of the screen's RGB, row by row |
| `--tv N` | 1: NTSC | the TV standard: 1 NTSC (the 2A03 and the 2C02), 2 PAL (the 2A07 and the 2C07) |

## Inputs

- Cartridge images (local only). No game, ROM, BIOS, firmware or key goes into git;
  tests take them through `xspe_test_input` (`tests/input.cmake`) or are left out
  (docs/tests.md).
