<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# .NET CIL (`ISA.CIL`) — Guest and Host ISA

Single-source description of the **.NET Common Intermediate Language (CIL, ECMA-335 Partition III)** as both a guest ISA (`src/isa/cil/`) and a single-ISA stack host layer (`src/isel/cil.lisp`, package `:isel`).

## Models

- `ecma335` (`src/isa/cil/model/ecma335.lisp`): ECMA-335 6th Edition baseline
- `net8` (`src/isa/cil/model/net8.lisp`): .NET 8 CLR profile (default `XSPE_CIL_MODELS`)

## Files

| File | Role |
|---|---|
| `files.cmake` | Multi-model CMake setup (`xspe_isa_models(cil ... net8)`) |
| `package.lisp` | `:isa.cil` package exports |
| `model.lisp`, `model/*.lisp` | `define-model-family cil`, `defcilmodel` (`:width 48 :endian :little :state cil`) |
| `optab.lisp` | 147 core ECMA-335 1-byte and `0xFE`-prefixed 2-byte opcodes with operands and stack effects |
| `state.lisp` | 64-bit evaluation stack/local/arg slot file (`65536` slots, `:role :gpr`), `ap`/`lp`/`sp`/`fp`, little-endian memory, exceptions |
| `defcil.lisp` | `defcil` / `defcil-n` macros generating per-model `definsn` rows from `optab.lisp` |
| `stack.lisp` | Constants (`ldc.i4*`, `ldc.i8`, `ldc.r4`, `ldc.r8`, `ldnull`), locals/args (`ldarg*`, `starg*`, `ldloc*`, `stloc*`), `dup`, `pop`, `nop`, `break` |
| `arith.lisp` | Integer arithmetic, `.ovf`/`.ovf.un`, bitwise, shifts, conversions (`conv.*`), comparisons (`ceq`, `cgt*`, `clt*`) |
| `flow.lisp` | `.s` and 32-bit branches relative to next instruction, `switch`, `call`, `ret` |
| `object.lisp` | `ldind.*`, `stind.*`, `newarr`, `ldlen`, `ldelem.*`, `stelem.*`, `newobj`, `ldfld`, `stfld`, `ldsfld`, `stsfld`, `throw` |
| `exec.lisp` | 48-bit little-endian fetch, variable instruction length, per-model decoder/executor/`cil-step`/`cil-run` |
| `asm.lisp` | Lisp-form CIL assembler with label resolution and `cil-seed-method` helper |
| `src/isel/cil.lisp` | Host ISA stack tiles (`cil-tiles`, `cil-moves`, `cil-host`, `cil-guest-result`) normalized from `DEFCIL` semantics |

## Gaps & Choices

- Every evaluation stack slot is `64` bits (`u64`) so `int32`, `int64`, `native int`, `float32`, `float64`, and references each occupy 1 slot as ECMA-335 specifies.
- Branch offsets (`ShortInlineBrTarget`, `InlineBrTarget`, `switch`) count from the next instruction (`:rel-base :npc`).
- No garbage collector or PE/CLI metadata loader: `tok` operands in `call`, `newobj`, `ldfld`, `stfld`, `ldsfld`, `stsfld`, and `newarr` point directly to guest records (`+mth-*`, `+fld-*`).
- Floating-point arithmetic beyond `ldc.r4`/`ldc.r8`/`ldind.r4`/`ldind.r8`/`stind.r4`/`stind.r8`, boxing/unboxing, generics, and structured SEH catch/finally dispatch are omitted.
