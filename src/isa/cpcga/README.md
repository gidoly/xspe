<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/cpcga: the CPC's picture

The Gate Array's 640 x 200 picture (package `:isa.cpcga`), as instructions. The machine is `src/sys/cpc`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_CPCGA`) |
| `package.lisp` | `:isa.cpcga` package and exports |
| `pixel.lisp` | `defisa screen`: five steps, the pen's by the mode; the 32 hardware colours |

## Tests

In `tests/isa/cpcga/tests.cmake`: `cpcga_pixel` and `lower_cpcga_pixel`, the instructions and their graph against the
text that drew the picture before, on random states of every mode, with each instruction left out in turn missed. The
machine's picture on random states is `tests/sys/cpc/picture.lisp`.
