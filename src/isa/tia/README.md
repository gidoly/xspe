<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/tia: the picture of the TIA

The picture of the Television Interface Adaptor (package `:isa.tia`), described as layers over a beam (`DEFLAYERS`,
`src/core/layers.lisp`). The machine is `src/sys/a2600`; the chip's registers, its counters and its writes in flight are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_TIA`) |
| `package.lisp` | `:isa.tia` package and exports |
| `pixel.lisp` | `(deflayers picture ...)`: the playfield, the players, the missiles and the ball, their order, their colours, and which two meet |

The chip has no memory of a picture, and its registers are written while a line is drawn. So the description has a `:beam`:

- At each dot the machine gives what its counters say: is player 0 here, is the ball here, is the beam dark.
- The registers are read once for each span of dots between two writes that change them.

From the description come the instructions of a pixel (`defisa picture`), the spans of a line, and the fifteen pairs of the
collision registers (`define-layer-rows` in `src/sys/a2600/tia.lisp`). The processor's code (`picture-step`) and the graph that a
graphics chip runs come from the same instructions.

## Not described

- The five objects' counters, their motion and their copies: they are the chip's clocked part, in `src/sys/a2600/tia.lisp`.
- A line with more than 32 spans: the last one takes what is left over, and it is said once. The drawn part of a line lasts 53
  cycles, and no instruction writes more than three times in seven, so a line has no more than 26.

## Tests

In `tests/sys/a2600/tests.cmake`: `a2600_picture`, `a2600_graph`, `lower_a2600_graph`, and the picture's part of `a2600_dev`.
`tools/ci/picture-sweep.py a2600 --plant` plants faults in the description.
