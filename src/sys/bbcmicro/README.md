<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/bbcmicro: BBC Micro Model B Home Computer

MOS 6502 (`src/isa/m6502`, model `mos6502`, cycle-by-cycle `XSPE_M6502_BUS`) at
2.00 MHz, Motorola MC6845 CRTC (`src/dev/video/mc6845`, `FE00h`–`FE01h`), Video ULA
(`FE20h`–`FE21h`, 16-entry logical-to-physical palette, 640x256 Modes 0/1/2/4/5),
Texas Instruments SN76489 PSG (`src/dev/audio/sn76489`, driven through the System VIA IC32
slow-bus strobe), dual MOS 6522 VIAs (`src/dev/io/m6522`, System VIA `FE40h` with VSync
CA1 IRQ + User VIA `FE60h`), 32 KiB Main RAM, sideways ROM banking (`FE30h`), and
binary / optional MOS OS ROM loader.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `m6502` (`mos6502`), `dev/video/mc6845`, `dev/audio/sn76489`, `dev/io/m6522`, `vk`/`sw` presenter |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.bbcmicro` package and exports |
| `sched.lisp` | PAL 2.00 MHz timing (128 cycles/line, 312 lines/frame) and flat memory layout |
| `audio.lisp` | SN76489 PSG (4 MHz) resampled to 48 kHz stereo f32 blocks |
| `vula.lisp` | Video ULA control and palette, and the picture's lines over `src/isa/bbcvula`'s pixel |
| `mem.lisp` | SHEILA I/O decode, IC32 slow bus, dual 6522 VIAs, and 6502 bus hooks |
| `loader.lisp` | 4-byte `addr+len` binary, flat binary, and optional `--os`/`--srom` loader |
| `present.lisp`, `show.lisp` | 640x256 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, cycle-accurate VIA/CRTC/audio loop, and CLI entry |

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--entry ADDR` | 0: auto from header or 0E00h | override start address in decimal |
| `--os FILE` | none | optional 16 KiB MOS OS ROM (C000h-FFFFh) |
| `--srom FILE` | none | optional 16 KiB Sideways ROM (slot 15, 8000h-BFFFh) |

## Gaps

- Mode 7 SAA5050 Teletext, Intel 8271/WD1770 floppy controller, Acorn 6850 ACIA cassette/serial, and Tube co-processor interface are not described yet.

## Tests

In a `bbcmicro` build (`tests/sys/bbcmicro/tests.cmake`):

- `bbcmicro_dev`: MC6845 CRTC registers, Video ULA palette & Mode 1 rendering, System VIA IC32-to-SN76489 slow-bus writes, and dual 6522 VIA timer/CA1 IRQs.
- `bbcmicro_low` / `lower_bbcmicro_low`: runs a synthetic 6502 program programming Video ULA palette and VRAM pixels, writing SN76489 audio through the System VIA IC32 strobe, handling System VIA VSync CA1 IRQs, and verifying deterministic 640x256 pixels, frame hash, and audio output.
- `bbcmicro_kit`: runs a generated binary in the `bbcmicro` binary and checks `--frame-hash 1` and `--peek`.
