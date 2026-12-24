<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/tms9918a: Texas Instruments TMS9918A

The picture of the TMS9918A video display processor (package `:isa.tms9918a`): the chip of MSX1, the ColecoVision, the
SG-1000 and the TI-99/4A. Its ports, its registers and its status are `src/dev/video/tms9918`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_TMS9918A`) |
| `package.lisp` | `:isa.tms9918a` package and exports |
| `pixel.lisp` | `(deflayers picture ...)`: the backgrounds that the mode bits choose, and the 32 sprites |

`deflayers` (`src/core/layers.lisp`) makes the instructions of a line's program from it: one for each background, four for the
sprites of a line, one for the colour. The processor's code and the graph that a graphics chip runs come from the same bodies.
The search for a line's sprites comes from it too, with its two events: a fifth sprite on a line, and two that meet
(`define-layer-rows` in `src/dev/video/tms9918/tms9918.lisp`).

## Not described

- The border.
- Two sprites that meet left or right of the screen: only their visible dots count (#4180).
- The sprite's number in the status register while no line has a fifth one: the old one stays (#4180).

## Tests

In `tests/isa/tms9918a/tests.cmake`:

- `tms9918a_pixel`, `lower_tms9918a_pixel`: every pixel, and the status register after each line, against another text of the same
  rules (`before.lisp`), on random registers and memories that change between the lines.
- `tms9918a_picture`: the hashes of six of those pictures. `tms9918a_graph`, `lower_tms9918a_graph`: the graph against the processor.
- `tms9918a_rules`: colour 0, the mode bits together, the fifth sprite, one by one.

`tools/ci/picture-sweep.py coleco --file tests/isa/tms9918a/picture.lisp --plant` plants faults in the description.
