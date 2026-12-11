<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/mme2: the Turing to Ada 3D engine's macro unit

Package `ISA.MME2`. The Switch 2's GPU (GA10F, an Ampere) runs the 3D
engine's macros on the macro unit that NVIDIA's GPUs have from Turing on,
not on the Switch's (`src/isa/mme`): the Switch 2's driver uploads Turing
macros with methods 0x45 to 0x48 ([SCARLETNX] `docs/platforms/nx/ounce.md`,
"The GPU path"). The two units share no encoding. This is the unit as an
ISA of its own (Maty's answer to Q6 of the Switch 2's plan, suggestion
(a)), a guest of the Switch 2 (`XSPE_GUESTS a64 mme2 sm53`).
`src/isa/sm53` (`macro-mme2.lisp`, the model ga10f's `:macro`) gives it
its code, its parameters, the engine's registers and its data RAM,
through seven hooks.

| File | Contents |
|---|---|
| `package.lisp` | `ISA.MME2` |
| `defmme2.lisp` | the forms of `gen/enc.lisp` (the encoding, the order of the words, the enumerations) and `defmme2`, a `definsn` on the generated encoding |
| `gen/enc.lisp` | made by `tools/mme2gen` from Mesa's `mme_tu104.h` and `mme_tu104.c` ([MESAMME]) and committed: the 96 bits' fields, the three words' order in memory, the codes of the predicate modes, the registers, the ALU operations and the output sources, the data RAM's size |
| `state.lisp` | `defisa mme2` (96-bit instructions): R0 to R23, the carry, the two loads and the two ALU results, the method and its increment, the instruction pointer, the loop, the end; the hooks `mme2-fetch`, `mme2-param`, `mme2-send`, `mme2-state`, `mme2-dread`, `mme2-dwrite` and `mme2-barrier` |
| `insn.lisp` | the one instruction (`bundle`): the loads, the predicate, ALU 0 and ALU 1 (32 operations), output 0 and output 1, the end and the loop. Its header gives each rule and the HYPOTHESIS list |
| `exec.lisp` | the executor and the decoder, `mme2-insn-at` (three words of the code), `mme2-start`, `mme2-step`, `mme2-run` with a cut at `+mme2-steps+`, `mme2-pause` and `mme2-resume` (`UNVERIFIED`) |

## The machine

* **Instructions.** 96 bits in three 32-bit words, the high word first in
  memory (`defmme2words 2 1 0`). A macro starts at a word of the code RAM
  (`LOAD_MME_START_ADDRESS_RAM` counts words, as NVK's
  `nvk_push_draw_state_init` does, [NVKMME]); instruction N is its words
  3 N to 3 N + 2.
* **Parameters.** A source, an output or the predicate that names LOAD0
  or LOAD1 takes the call's next word, before the predicate.
* **Predicate.** Four letters for ALU 0, ALU 1, output 0 and output 1: U
  runs the part, T runs it when the register is 0, F when it is not 0.
* **Outputs.** A method source sets the method (12 bits) and its
  increment (4 bits); a data source sends a value and adds the increment.
  The method can pass 0xFFF (14 bits).
* **Branches.** Taken when the test equals the immediate's bit 15; the
  offset is the immediate's signed 13 bits, in instructions; -0x1000 is
  the exit. LOOP, JAL and end-next as `insn.lisp` says.
* **Cut.** A macro that runs `+mme2-steps+` (5000000, as `src/isa/mme`)
  instructions stops, counted (`*mme2-cut*`) and said once.

## Sources

* [MESAMME] Mesa's `src/nouveau/mme/` (MIT, Copyright 2022 Collabora
  Ltd.): `mme_tu104.h` and `mme_tu104.c` (the encoding, `tools/mme2gen`),
  `mme_tu104_sim.c` (the rules, written again here; facts only), and
  `tests/mme_tu104_sim_hw_test.cpp` (the inputs of the test cases).
* [NVKMME] NVK's `nvk_cmd_draw.c` (the upload of macros in words, the
  FIFO of 4 KiB).
* [SCARLETNX] `docs/platforms/nx/ounce.md`: the Switch 2 uploads and calls
  Turing macros on class 0xC797.

## Tests (`tests/isa/mme2`)

| Test | What |
|---|---|
| `mme2_sem` | 22 macros (the inputs of Mesa's hardware tests where one fits), each result worked out by hand; then the decoder, the bits' places, the words' order and the HYPOTHESIS rules (`asm.lisp` assembles the words) |
| `lower_mme2` | three of `mme2_sem`'s macros and a macro whose JAL goes to itself for ever, cut off after `+mme2-steps+` (lowered to C: too many steps for `--eval`) |
| `mme2_sim` | (XSPE_REGEN, XSPE_MESA_DIR) `mme2_sem`'s macros on Mesa's own simulator (`simref.c`), which must print the lines of `mme2_sem.out` before `kit:` |
| `mme2_regen` | (XSPE_REGEN, XSPE_MESA_DIR) `gen/enc.lisp` against a fresh run of `tools/mme2gen` |

`maxwell_macro2` (`tests/isa/sm53`) runs macros through the GA10F's 3D
engine: the upload, the calls, the data RAM's methods and the barrier.
