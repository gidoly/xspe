<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/zxspec: Sinclair ZX Spectrum 48K

Zilog Z80 (`src/isa/z80`) at 3.500000 MHz (PAL: 224 T-states/line, 312 lines/frame, 50 Hz ULA
frame IRQ), 16 KiB System ROM (`0000h`–`3FFFh`) + 48 KiB RAM (`4000h`–`FFFFh`), ULA 320x240
display (256x192 non-linear bitmap + 32x24 attribute/BRIGHT/FLASH + scanline border), 1-bit
EAR beeper audio, 8x5 keyboard matrix (`FEh`), Kempston joystick (`1Fh`), and 48K `.sna`
snapshot / ROM loader.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `z80`, `vk`/`sw` presenter, and binary entry |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.zxspec` package and exports |
| `sched.lisp` | PAL 3.5 MHz timing (224 T-states/line, 312 lines/frame) and memory regions |
| `ula.lisp` | what each line of the 320x240 picture sees (a pixel is `src/isa/zxula`) and 1-bit EAR 48 kHz audio |
| `mem.lisp` | 16 KiB ROM / 48 KiB RAM bus, port `FEh` keyboard/border/beeper, Kempston `1Fh` |
| `loader.lisp` | 48K `.sna` snapshot (49,179 bytes), 16 KiB ROM, and flat binary loader |
| `present.lisp`, `show.lisp` | 320x240 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, 32 T-state 50 Hz IRQ pulse, PAL frame loop, and CLI entry |

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--rom FILE` | none | optional 16 KiB ZX Spectrum 48K System ROM |

## Gaps

- ULA memory contention delays, `.tap`/`.tzx` tape loaders, `.z80` compressed snapshots, and 128K bankswitching / AY-3-8912 (`7FFDh`) are not described yet.

## Tests

In a `zxspec` build (`tests/sys/zxspec/tests.cmake`):

- `zxspec_dev`: ROM write protection, 48 KiB RAM access, non-linear bitmap/attribute rendering + border colour, 8x5 keyboard matrix scan, Kempston joystick, and 1-bit EAR beeper.
- `zxspec_low` / `lower_zxspec_low`: loads a synthetic 48K `.sna` snapshot whose Z80 code draws bitmap glyphs and BRIGHT/normal colour attributes into `4000h`/`5800h`, handles 50 Hz IM 1 IRQs (changing border colour & toggling EAR beeper), and verifies deterministic 320x240 pixels, frame hash, and non-zero audio.
- `zxspec_kit`: runs a generated `.sna` snapshot in the `zxspec` binary and checks `--frame-hash 1` and `--peek`.
