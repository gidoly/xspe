<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/dreamcast: Sega Dreamcast

Hitachi SH-4 at 200 MHz (`src/isa/sh`, model `sh4`, `XSPE_SH_BUS`), 16 MiB Main RAM, 8 MiB VRAM,
2 MiB AICA Sound RAM, Holly System Bus with Ch2/PVR/Maple/G1/G2 DMAs, PowerVR2 (CLX2) display
scan-out and Tile Accelerator polygon rasterisation, AICA sound synthesis with ARM7DI (`src/isa/a32`,
model `arm7di`, `XSPE_A32_BUS`) and Yamaha 4-bit ADPCM/PCM mixer through `core:audio`, Maple Bus
controller polling via `lib:hid`, GD-ROM ATA/SPI & G1 DMA, and `1ST_READ.BIN` / ELF32 loaders.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `sh` (`sh4`) + `a32` (`arm7di`), `XSPE_SH_BUS`, `XSPE_A32_BUS`, `vk`/`sw`, and entry |
| `files.cmake` | Load order for the machine's hardware description |
| `package.lisp` | `:sys.dreamcast` package and exports |
| `sched.lisp` | 200 MHz SH-4 clock, 525-line SPG + 44.1 kHz AICA event slots, guest memory layout |
| `holly.lisp` | Holly System Bus (`005F6800h`), IRQs (`SB_IML2/4/6`), Ch2/PVR/G2 DMAs, SH-4 P4 TMU/INTC/SCIF/DMAC |
| `pvr.lisp` | PowerVR2 CLX2 registers, SPG timing, VRAM scan-out, Tile Accelerator FIFO & triangle rasteriser |
| `aica.lisp` | 64-channel AICA PCM/ADPCM mixer (`core:audio`), RTC, timers, and ARM7DI (`arm7di`) execution |
| `maple.lisp` | `defhid-pad dc-pad` mapping (`lib:hid`) and Maple Bus descriptor DMA |
| `gdrom.lisp` | GD-ROM ATA/SPI commands (`005F7000h`) and G1 DMA (`SB_GDSTAR`/`GDLEN`/`GDST`) |
| `bus.lisp` | SH-4 29-bit physical + P4 memory map and AICA ARM7DI memory bus |
| `loader.lisp` | Little-endian SH-4 ELF32, `1ST_READ.BIN`, Boot ROM, Flash, and GD-ROM disc image loaders |
| `present.lisp`, `show.lisp` | Screen pixel reader, frame hashing, and presenter show hook |
| `loop.lisp`, `main.lisp` | Reset, SH-4 + HLE syscall stub boot, run loop, and CLI options |

<!-- modes -->
Modes: `hle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--cpi N` | 1 | SH-4 cycles per instruction, 1 to 64 |
| `--bios FILE` | none | optional 2 MiB Boot ROM |
| `--flash FILE` | none | optional 128 KiB Flash ROM |
| `--disc FILE` | none | optional GD-ROM disc image |
