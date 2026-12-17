<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/cuda/cost: DocumentSASS SM scheduling models

SASS scheduling cost models extracted from `[DOCUMENTSASS]` (`sm_*_latencies.txt`)
for NVIDIA SM architectures that do not yet have their own `src/isa/smXX/` directory
(SM86/87/88 lives in `src/isa/nvsass/cost/sm86.lisp`; SM89 lives in `src/isa/nvsass/cost/sm89.lisp`):

| File | Model | Architecture | Identical latency aliases |
|---|---|---|---|
| `sm75.lisp` | `sm75-sass` | Turing (SM75) | — |
| `sm80.lisp` | `sm80-sass` | Ampere GA100 (SM80) | — |
| `sm90.lisp` | `sm90-sass` | Hopper (SM90) | `sm_90a` |
| `sm100.lisp` | `sm100-sass` | Blackwell B100/B200 (SM100) | `sm_100a`, `sm_100f` |
| `sm103.lisp` | `sm103-sass` | Blackwell Ultra (SM103) | `sm_103a`, `sm_103f` |
| `sm110.lisp` | `sm110-sass` | Blackwell SM110 | `sm_110a`, `sm_110f` |
| `sm120.lisp` | `sm120-sass` | Blackwell GeForce (SM120) | `sm_120a`, `sm_120f`, `sm_121`, `sm_121a`, `sm_121f` |

Exposed to CMake as `XSPE_CUDA_SASS_COSTS` (not loaded into `XSPE_LISP` by default so
`*COST-GPU*` remains the selected SPIR-V/GPU model in `vk-cuda` builds).
