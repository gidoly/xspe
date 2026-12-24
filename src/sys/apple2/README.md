<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/apple2: Apple II / II+ Home Computer

MOS 6502 (`src/isa/m6502`, model `mos6502`, cycle-by-cycle `XSPE_M6502_BUS`) at
1.023 MHz, 48 KiB Main RAM + 16 KiB Language Card RAM/ROM, `C000h`–`C0FFh` soft-switches,
280x192 Text, Lo-Res, Hi-Res and Mixed video modes, 1-bit `C030h` speaker audio resampled
to 48 kHz stereo f32, keyboard latch & pushbutton inputs, and DOS-3.3 binary / flat loader.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `m6502` (`mos6502`), `XSPE_M6502_BUS`, `vk`/`sw` presenter |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.apple2` package and exports |
| `sched.lisp` | NTSC 1.023 MHz timing (65 cycles/line, 262 lines/frame) and 64 KiB layout |
| `audio.lisp` | 1-bit `C030h` speaker toggle resampled to 48 kHz stereo f32 blocks |
| `video.lisp` | the soft switches and the picture's lines over `src/isa/apple2video`'s pixel; writes mark what the lines read |
| `mem.lisp` | `C000h`–`C0FFh` soft-switches, Language Card banking, and 6502 bus hooks |
| `loader.lisp` | 4-byte `addr+len` binary, flat binary, and optional `--rom` loader |
| `present.lisp`, `show.lisp` | 280x192 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, cycle-accurate scanline loop, and CLI entry |

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--entry ADDR` | 0: auto from header or 0800h | override start address in decimal |
| `--rom FILE` | none | optional 12 KiB Monitor/Applesoft ROM (D000h-FFFFh) |

## Gaps

- Disk II 5.25" controller (Slot 6), Apple IIe 80-column/Double-Hi-Res/auxiliary 64 KiB RAM, and Mockingboard expansion audio are not described yet.

## Tests

In an `apple2` build (`tests/sys/apple2/tests.cmake`):

- `apple2_dev`: soft-switch mode switching (Text, Lo-Res, Hi-Res, Mixed, Page 2), non-linear VRAM rendering, keyboard latch/clear, and `C030h` speaker toggles.
- `apple2_low` / `lower_apple2_low`: runs a synthetic 6502 program that enables Hi-Res + Mixed mode, draws Hi-Res pixels and Text characters, toggles the `C030h` speaker, and verifies deterministic 280x192 pixels, frame hash, and audio output.
- `apple2_kit`: runs a generated binary in the `apple2` binary and checks `--frame-hash 1` and `--peek`.
