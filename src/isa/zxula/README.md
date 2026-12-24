<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/zxula: the picture of the ZX Spectrum's ULA

The picture of the ZX Spectrum's ULA (package `:isa.zxula`), as instructions. The machine is `src/sys/zxspec`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_ZXULA`) |
| `package.lisp` | `:isa.zxula` package and exports |
| `pixel.lisp` | `defisa screen`: four instructions, the program of a picture |

A pixel is a function of its place, the 16 KiB from 4000h, the border's colour and the flash's phase. The processor's
code (`screen-step`) and the graph that a graphics chip runs come from the same bodies.

## Tests

In `tests/isa/zxula/tests.cmake`:

- `zxula_pixel`, `lower_zxula_pixel`: the instructions and their graph against the text that drew the picture before,
  on random memories, borders and frame counts; each instruction left out in turn is missed.
