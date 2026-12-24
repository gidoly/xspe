<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/cpc: Amstrad CPC 464/6128 Home Computer

Zilog Z80 (`src/isa/z80`) at 4.00 MHz, Motorola MC6845 CRTC (`src/dev/video/mc6845`, I/O
`BCxx`–`BFxx`), Gate Array (I/O `7Fxx`: 27-colour hardware palette, Modes 0/1/2 640x200
scanout, 52-line HSync 300 Hz IRQ divider, 128 KiB RAM & ROM banking), AY-3-8912 PSG
(`src/dev/audio/ay8910`, bridged through Intel 8255A PPI `src/dev/io/i8255` at `F4xx`–`F7xx`),
10-row keyboard/joystick matrix, and `.sna` (`MV - SNA`) snapshot / binary loader.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `z80`, shared `dev/video/mc6845`, `dev/audio/ay8910`, `dev/io/i8255`, `vk`/`sw` presenter |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.cpc` package and exports |
| `sched.lisp` | PAL 4.00 MHz timing (256 T-states/line, 312 lines/frame) and 128 KiB RAM layout |
| `audio.lisp` | AY-3-8912 (1 MHz) resampled to 48 kHz stereo f32 blocks |
| `ga.lisp` | Gate Array pens and inks, the picture's lines over `src/isa/cpcga`'s pixel, and the 52-line IRQ divider |
| `mem.lisp` | 128 KiB RAM/ROM banking, PPI-to-PSG bridge, and high-byte Z80 I/O decode |
| `loader.lisp` | CPCEMU `.sna` snapshot, raw Z80 binary, and optional `--lrom`/`--urom` loader |
| `present.lisp`, `show.lisp` | 640x200 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, PAL scanline/IRQ loop, and CLI entry |

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--lrom FILE` | none | optional 16 KiB CPC lower firmware ROM |
| `--urom FILE` | none | optional 16 KiB CPC upper BASIC ROM |

## Gaps

- NEC uPD765A floppy disk controller, cassette tape loading, and CPC Plus ASIC sprites/DMA are not described yet.

## Tests

In a `cpc` build (`tests/sys/cpc/tests.cmake`):

- `cpc_dev`: Gate Array palette & Mode 0/1/2 rendering, 128 KiB RAM banking, MC6845 CRTC registers, and PPI-to-AY-3-8912 register programming.
- `cpc_low` / `lower_cpc_low`: runs a synthetic Z80 program programming Gate Array inks and Mode 1 VRAM pixels, playing AY-3-8912 audio through the PPI, handling 52-line IM 1 IRQs, and verifying deterministic 640x200 pixels, frame hash, and audio output.
- `cpc_kit`: runs a generated `.sna` snapshot in the `cpc` binary and checks `--frame-hash 1` and `--peek`.
