<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/uxnscreen: what Varvara's Screen draws

What a control byte of the Screen device's pixel and sprite ports draws, as instructions (package `:isa.uxnscreen`). The
machine is `src/sys/varvara`: the ports, the layers in its memory and the loops over the dots are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_UXNSCREEN`) |
| `package.lisp` | `:isa.uxnscreen` package and exports |
| `screen.lisp` | `defisa setup` (a rectangle, a sprite's place and rows, the auto moves) and `defisa paint` (a dot) |

The control byte is the instruction's word: its bits choose the instruction (a fill or one pixel, which layer) and are its
fields (colour, flips, blend). The blend is worked out: value 0 takes the blend / 4, the others turn through the colours 1
to 3; the blends divisible by 5 let value 0 through ([UXN11]'s table).

## Tests

`varvara_screen` (`tests/sys/varvara/tests.cmake`): random DEOs against the same drawn by hand (`tests/isa/uxnscreen`).
`tools/ci/picture-sweep.py varvara --base REV --plant` plants faults in the description.
