# src/isa/dxil: DXIL (DirectX Intermediate Language) shader ISA

Package `ISA.DXIL`. Models Microsoft's DirectX Intermediate Language (`[DXILSPEC]`,
Shader Model 6.0+) and its LLVM 3.7 IR / bitcode primitives (`[LLVM37BC]`),
following `src/isa/spirv/` and `src/isa/cuda/`.

## Files

| File | Role |
|---|---|
| `package.lisp` | `ISA.DXIL` package and exports |
| `gen/ops.lisp` | LLVM 3.7 bitcode constants and DXIL `dx.op.*` opcode tables (`[DXILSPEC]`, `[LLVM37BC]`) |
| `sem.lisp` | `defdxil`, value model, float environment (`*dxil-fenv*`), `dxil-sem-lambda`, `dxil-eval` |
| `int.lisp` | Integer arithmetic, bitwise, LLVM shifts, `ubfe`/`ibfe`/`bfi`, `bfrev`/`countbits`/`firstbit*`, `icmp.*`, `select`, casts |
| `flt.lisp` | IEEE 754 float arithmetic, `fmad`/`fma`, math (`sqrt`/`rsqrt`/`exp`/`log`/`sin`/`cos`), roundings, `fcmp.*` (including `false`/`true`), quad derivatives (`derivx`/`derivy`), conversions |
| `mem.lisp` | Buffer loads/stores (`bufferload`, `bufferstore`), constant buffers (`cbufferloadlegacy`), stage I/O (`loadinput`, `storeoutput`), resource handles (`createhandle`), textures (`sample*`, `textureload`, `texturegather*`, `getdimensions`), `discard`, system values (`threadid`, `groupid`, `threadidingroup`, `flatthreadid`), atomics (`atomic.*`), barriers (`barrier`) |
| `cost.lisp` | `dxil-op-class`, `dxil-op-cost`, `dxil-op-cost-units` on `*cost-gpu*` |
| `emit.lisp` | Static-Lisp LLVM 3.7 bitcode + DXBC container emitter (`dxil-module`, `dxil-emit-*`, `dxil-finish`) |

## Translators and SAT proofs

- `src/isel/dxil.lisp`: DXIL host layer (`:dxil-scalar`, `:dxil-gpu`, `dxil-scalar-float-host`, `dxil-gpu-float-host`, `dxil-emit-plan`)
- `src/isel/spvdxil.lisp`: SPIR-V -> DXIL matcher, SAT proofs (`prove-same`), and DXBC/DXIL translator
- `src/isel/dxilspv.lisp`: DXIL -> SPIR-V matcher, SAT proofs (`prove-same`), and SPIR-V translator

## Tests (`tests/isa/dxil`, `tests/isel`)

- `dxil_sem`: opcode tables, semantics, scalar/vector evaluation, cost model
- `dxil_emit` / `dxil_emit_val`: static-Lisp bitcode + DXBC container emission, validated with `dxil.dll` / `dxc.exe`
- `isel_spvdxil` / `isel_spvdxil_val`: SPIR-V -> DXIL tile matching, SAT proofs of integer plans, validated DXBC/DXIL translation
- `isel_dxilspv` / `isel_dxilspv_val`: DXIL -> SPIR-V tile matching, SAT proofs of integer plans, validated SPIR-V translation
