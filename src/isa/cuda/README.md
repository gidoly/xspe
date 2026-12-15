# src/isa/cuda: CUDA / PTX compound ISA

Package `ISA.CUDA`. Models NVIDIA CUDA's Parallel Thread Execution ISA (`[PTXISA]`,
version 9.5) and CUDA's compound graphics/compute role in `xspe`, following
`src/isa/spirv/`.

## Compound ISA combinations

CUDA is a compound ISA: it provides both a shader/compute ISA (PTX) and compute-emulated
ROPs (`rop.lisp`) on core's abstract graphics state (`src/core/gfx/gfx.lisp`). Supported
`XSPE_GPU` combinations:

| `XSPE_GPU` | `XSPE_GPU_ISAS` | Shaders | ROPs | Present |
|---|---|---|---|---|
| `vk-cuda` | `spirv vk cuda` | SPIR-V + CUDA | Hardware (Vulkan) | Vulkan |
| `cuda` | `cuda` | CUDA | Emulated (CUDA) | CUDA |
| `vk-cuda-rop` | `vk cuda` | CUDA | Emulated (CUDA) | Vulkan |

## Files

| File | Role |
|---|---|
| `package.lisp` | `ISA.CUDA` package and exports |
| `grammar.lisp` | PTX instructions, state spaces, comparisons and rounding modifiers (`[PTXISA]`) |
| `sem.lisp` | `defcuda`, value model, float environment (`*cuda-fenv*`), `cuda-sem-lambda`, `cuda-eval` |
| `int.lisp` | Integer arithmetic, bitwise, PTX clamping shifts, bitfields, comparisons, predicates, `selp`, conversions |
| `flt.lisp` | IEEE 754 float arithmetic, `.approx` math/transcendentals, rounding, ordered/unordered comparisons, conversions |
| `mem.lisp` | State-space loads/stores (`.global`, `.shared`, `.local`, `.const`, `.param`), atomics, barriers |
| `rop.lisp` | Compound ISA combination registry (`*cuda-combinations*`) and Emulated ROPs semantics (depth, stencil, logic-op, colour mask) |
| `cost.lisp` | `cuda-op-class`, `cuda-op-cost`, `cuda-op-cost-units` on `*cost-gpu*` |
| `emit.lisp` | Static-Lisp PTX text module builder (`cuda-module`, `cuda-emit-*`, `cuda-finish`) |

## Translators and SAT proofs

- `src/isel/cuda.lisp`: CUDA host layer (`:cuda-int`, `:cuda-scalar`, `cuda-float-host`)
- `src/isel/spvcuda.lisp`: SPIR-V -> CUDA matcher, SAT proofs (`prove-same`), and PTX translator
- `src/isel/cudaspv.lisp`: CUDA -> SPIR-V matcher, SAT proofs (`prove-same`), and SPIR-V translator

## Tests (`tests/isa/cuda`, `tests/isel`)

- `cuda_sem`: grammar, semantics, vector/scalar evaluation, compound combinations, emulated ROPs, cost, PTX emitter
- `isel_spvcuda`: SPIR-V -> CUDA tile matching, SAT proofs of integer plans, PTX translation output
- `isel_cudaspv`: CUDA -> SPIR-V tile matching, SAT proofs of integer plans, SPIR-V translation output
