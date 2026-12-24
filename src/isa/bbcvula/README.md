<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/bbcvula: the BBC Micro's picture

The 640 x 256 picture of the BBC Micro's CRTC and Video ULA (package `:isa.bbcvula`), as instructions. The machine is
`src/sys/bbcmicro`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_BBCVULA`) |
| `package.lisp` | `:isa.bbcvula` package and exports |
| `pixel.lisp` | `defisa screen`: four steps by the class of the mode (modes 0, 1, 2, 4, and 5 with the rest) |

## Tests

In `tests/isa/bbcvula/tests.cmake`: `bbcvula_pixel` and `lower_bbcvula_pixel`, the instructions and their graph against
the text that drew the picture before, on random states of every class, with each instruction left out in turn missed.
The machine's picture on random states is `tests/sys/bbcmicro/picture.lisp`.
