<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/lib/texfmt: compressed texture block decoders

Block-compressed texture decoders in package `CORE` (defined with `DEFCODEC-FN`, `DEFCODEC-TABLE`, and `DEFCODEC-CONST` from [texfmt.lisp](../../core/texfmt.lisp)):

| File | Role |
|---|---|
| [bc.lisp](bc.lisp) | BC1 to BC7 and `E5B9G9R9` block decoders ([KHDF13](../../../docs/refs.md), [SCARLETNX](../../../docs/refs.md)) |
| [astc.lisp](astc.lisp) | ASTC LDR block decoder across all 14 2D footprints 4x4 to 12x12 ([KHDF13](../../../docs/refs.md), [ASTC](../../../docs/refs.md), [SCARLETNX](../../../docs/refs.md)) |
| [etc.lisp](etc.lisp) | ETC2 and EAC block decoders ([KHDF13](../../../docs/refs.md), [SCARLETNX](../../../docs/refs.md)) |
| [files.cmake](files.cmake) | Defines `XSPE_CORE_CODEC` (`bc.lisp`, `astc.lisp`, `etc.lisp`) |

Not loaded by `XSPE_CORE` itself; [src/present/files.cmake](../../present/files.cmake) loads `XSPE_CORE_CODEC` (or `bc.lisp` alone for software/compute-rasterized backends) so [sxcd.lisp](../../present/sxcd.lisp), [texdecg.lisp](../../present/texdecg.lisp) (compiled to SPIR-V at build time by [cmake/texdecspv.lisp](../../../cmake/texdecspv.lisp) and dispatched by [texup.lisp](../../present/texup.lisp)), and [swshade.lisp](../../present/swshade.lisp) can lower and sample them once from a single description.

Tests: `core_bc`, `core_bcn`, `core_astc`, `core_etc` (`tests/CMakeLists.txt`), `present_texdec`, `present_texdecgpu`, `present_texbc` (`tests/present/tests.cmake`), and `i915_grvtd` (`tests/isa/i915/tests.cmake`).
