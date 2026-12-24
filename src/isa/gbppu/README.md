<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/gbppu: the picture of the Game Boy's PPU

The picture of the Game Boy's PPU, the Color's too (package `:isa.gbppu`), described as layers and sprites
(`DEFLAYERS`, `src/core/layers.lisp`). The machines are `src/sys/gb` and `src/sys/gbc`; the registers, the OAM scan,
the mode 3 length and the interrupts are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.gbppu` package and exports |
| `lcd.lisp` | `deflayers lcd`: a scrolling map of cells, the window over it, 10 objects a line |

From the description come the instructions of a pixel (`defisa lcd`), the registers of a line and the search for the
line's objects (`DEFINE-LAYER-ROWS`, `src/sys/gb/present.lisp`). The processor's code (`lcd-step`) and the graph that
a graphics chip runs come from the same instructions.

## Tests

In `tests/sys/gb/tests.cmake` and `tests/sys/gbc/tests.cmake`: `gb_picture`, `gb_graph`, `gbc_picture`, `gbc_graph`.
