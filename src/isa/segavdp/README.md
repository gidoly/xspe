<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/segavdp: the pictures of the 315-5124

The pictures of the 315-5124 and its kin (package `:isa.segavdp`), described as layers and sprites (`DEFLAYERS`,
`src/core/layers.lisp`). The machine is `src/sys/sms`; its registers, ports and interrupts are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list |
| `package.lisp` | `:isa.segavdp` package and exports |
| `mode4.lisp` | `deflayers mode4`: the 315-5124's mode 4, a scrolling map of cells and 64 sprites |

From the description come the instructions of a pixel (`defisa mode4`), the registers of a line and the search for the
line's sprites (`DEFINE-LAYER-ROWS`, `src/lib/layerrows.lisp`). The processor's code (`mode4-step`) and the graph that a
graphics chip runs come from the same instructions.

## Tests

In `tests/sys/sms/tests.cmake`: `sms_picture` and `sms_graph`.
