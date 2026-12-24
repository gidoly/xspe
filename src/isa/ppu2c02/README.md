<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/ppu2c02: the picture of the NES's PPU

What each dot of the 2C02's picture does and shows (package `:isa.ppu2c02`).  The registers of the clocked part are a
register file, each thing a dot does is an instruction, and the schedule says which instructions run at which dot.  The
machine (`src/sys/nes`) gives the memories, the line's run and the screen.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_PPU2C02`) |
| `package.lisp` | `:isa.ppu2c02` package and exports |
| `state.lisp` | the registers (`defregs chip`) and the hooks the machine gives |
| `actions.lisp` | `defisa dot`: the fetches, shifters, scroll, evaluation, sprite fetches, units and pixel |
| `schedule.lisp` | `define-schedule`: the words of each kind of line and dot |
| `pixel.lisp` | `deflayers picture`: background, sprite, priority, clipping, greyscale, emphasis, sprite 0 hit |

## Tests

`nes_dev` (`tests/sys/nes`) reads pixels from the picture. `tools/ci/picture-sweep.py nes` draws random states, with register writes inside lines, and compares the picture with the one the old text drew by hand.
