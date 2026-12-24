<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/apple2video: the Apple II's picture

The Apple II's 280 x 192 picture (package `:isa.apple2video`), as instructions. The machine is `src/sys/apple2`.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_APPLE2VIDEO`) |
| `package.lisp` | `:isa.apple2video` package and exports |
| `pixel.lisp` | `defisa screen`: three instructions a line, by its kind (text, lo-res, hi-res); glyphs and colours |

A pixel is a function of its place, the line's kind, the page, the flash's phase and the memory. The processor's code
(`screen-step`) and the graph that a graphics chip runs come from the same bodies.

## Tests

In `tests/isa/apple2video/tests.cmake`:

- `apple2video_pixel`, `lower_apple2video_pixel`: the instructions and their graph against the text that drew the
  picture before, on random memories, the three kinds, both pages and flash phases; the kind of every line under every
  switch; each instruction left out in turn is missed.
