<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/vb: Nintendo Virtual Boy

NEC V810 + VUE at 20 MHz (`src/isa/v810`, model `v810vue`, `XSPE_V810_BUS`), 64 KiB Work RAM,
64 KiB Cartridge SRAM, up to 16 MiB Cartridge ROM mapped with power-of-2 reset vector mirroring at
`FFFFFFF0h`, Virtual Image Processor (VIP) stereo 384x224 dual-eye 2bpp renderer, Virtual Sound
Unit (VSU) 6-channel wavetable + noise synthesis through `core:audio`, hardware timer & wait
control, and dual-D-pad controller through `lib:hid`.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `v810` (`v810vue`), `XSPE_V810_BUS`, `vk`/`sw`, and entry |
| `files.cmake` | Load order for the machine's hardware description |
| `package.lisp` | `:sys.vb` package and exports |
| `sched.lisp` | 20 MHz V810 clock, 50.27 Hz frame + 44.1 kHz audio slots, guest memory layout |
| `hw.lisp` | 5-source IRQ mux, hardware timer, wait control, `defhid-pad vb-pad` dual-D-pad latch |
| `vip.lisp` | VIP registers (`0005E000h`), `FB`/`CHR_RAM`/`DRAM`, Worlds/BGs/Affine/OBJ, stereo scan-out |
| `vsu.lisp` | VSU registers (`01000000h`), 5 wavetables + LFSR noise, `aud-rs-feed` -> `aout-frame` |
| `bus.lisp` | 27-bit memory map and V810 memory/I/O bus callbacks |
| `loader.lisp` | `.vb` ROM loader with power-of-2 mirroring at `FFFFFFF0h` |
| `present.lisp`, `show.lisp` | Screen pixel reader, frame hashing, and presenter show hook |
| `loop.lisp`, `main.lisp` | Reset, V810 IRQ delivery, run loop, and CLI options |

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--stereo MODE` | 1 | stereo mode: 0 mono red, 1 red/cyan anaglyph, 2 side-by-side |
| `--cpi N` | 3 | V810 cycles per instruction, 1 to 64 |
