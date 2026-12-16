<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Erlang BEAM VM (`ISA.BEAM`) — Guest and Host ISA

Single-source description of the **Erlang/OTP BEAM register virtual machine** (`:isa.beam`, models `otp24` and `otp27`, default `XSPE_BEAM_MODELS=otp27`) and its host layer ([src/isel/beam.lisp](../../isel/beam.lisp), package `:isel`), grounded in upstream Erlang/OTP `lib/compiler/src/genop.tab` (`[ERLANG-OTP]`).

## Files

| File | Role |
|---|---|
| `files.cmake` | Multi-model CMake setup (`xspe_isa_models(beam ... otp27)`) |
| `package.lisp` | `:isa.beam` package exports |
| `model.lisp`, `model/*.lisp` | `define-model-family beam`, `defbeammodel` (`:width 64 :endian :little :state beam`) |
| `optab.lisp` | Core opcodes preserving upstream `genop.tab` numbering (`1..193`) plus unpacked `get_y`/`put_y` (`200..201`) |
| `state.lisp` | 256 x 64-bit `X` registers (`:role :gpr`), 32 x 64-bit `F` FP registers (`:role :fpr`), 4096-slot stack (`e`), `cp`, ERTS tagged term macros, heap pointers |
| `defbeam.lisp` | `defbeam` macro emitting per-model `definsn` rows |
| `alu.lisp` | Tagged integer arithmetic/bitwise (`m_plus`..`int_bnot`), `move`, `put_literal`, `swap`, `init`, `get_y`/`put_y`, and IEEE 754 `f*` ops |
| `flow.lisp` | `label`, `func_info`, `call`/`call_last`/`call_only`/`return`, `allocate`/`deallocate`/`trim`, `jump`, guard/type tests, error traps |
| `term.lisp` | Heap cons cells (`put_list`, `get_list`, `get_hd`, `get_tl`) and tuples (`put_tuple2`, `get_tuple_element`, `set_tuple_element`) |
| `exec.lisp` | Per-model decoder, executor, `beam-step`, `beam-run` |
| `asm.lisp` | Lisp-form BEAM assembler with label/tagged-term resolution and `beam-seed-code` |
| `src/isel/beam.lisp` | Single-ISA register host layer extracting `:i64` (`X`) and `:fpr` (`F`) tiles from `defbeam` semantics |

## Choices & Refused

- **Unpacked 64-bit loaded instruction words:** BEAM's binary `.beam` file chunk format uses variable-byte compact-term encoding (`beam_asm`) which is unpacked by the BEAM loader into fixed-width register instructions (`[63:32 imm32] [31:24 rs2] [23:16 rs1] [15:8 rd] [7:0 opcode]`). This description models that loaded 64-bit form directly while preserving upstream `genop.tab` opcode numbers (`200`/`201` represent loader-specialized `Y`-slot `move` forms).
- **Refused / Omitted:** External `.beam` IFF chunk parser, multi-process scheduler/mailboxes (`send`, `loop_rec`), bignums, bit-syntax (`bs_*`), maps, and garbage collection (`:refused` on heap overflow).
