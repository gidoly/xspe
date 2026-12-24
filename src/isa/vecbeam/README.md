<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/vecbeam: a vector screen's beam

The beam of a vector screen as instructions (package `:isa.vecbeam`). The machine is `src/sys/vectrex`: its DACs and signals
and the memory of its phosphor are there.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_VECBEAM`) |
| `package.lisp` | `:isa.vecbeam` package and exports |
| `beam.lisp` | `defisa beam`: the integrators' step by ZERO, RAMP and BLANK, a segment's set-up, its walk, its dots |

The walk is Bresenham's and each dot follows from the one before, so it is run one step after another, 640 at most.

## Tests

`vectrex_beam` (`tests/sys/vectrex/tests.cmake`): random segments and steps against the same drawn by hand
(`tests/isa/vecbeam`). `tools/ci/picture-sweep.py vectrex --base REV --plant` plants faults in the description.
