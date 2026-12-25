<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# isameas

A CPU cost model measured on a core. ucas's tables (`tools/costgen`) have the cores that someone transcribed. A
newer core (Zen 5 when this was written) has no rows there, and the cores of phones and consoles have few. isameas
measures the latency and the reciprocal throughput of each cost class of an ISA on a core. It then writes a model
with those figures, on the rows of a base model. It was `tools/x86meas`, for x86-64 only, until it measured more
than one ISA: the target `x86meas` is `isameas` now, and the cache variables `XSPE_X86MEAS_*` are
`XSPE_ISAMEAS_*`.

It lists no instruction by hand. The ISA's file gives, from the description, the forms of each class with their
operands, and their bytes from the description's encoder:

| ISA | File | Forms and classes | Bytes | Registers and kernel |
|---|---|---|---|---|
| x86-64 | `x86.lisp` | `x86-form-list`, `x86-form-class` (the ucas classes, `src/isa/x86/cost/xclass.lisp`) | `x86-emit`, `x86-emit-mem` | `sysv-x86-64` |
| A64 | `a64.lisp` | `isa-insn-list`, the class `a64-insn-cost` / `derive-insn-cost-class` prices the body at (`src/core/cost/derive.lisp`) | `isa-encode` | `aapcs64` |

`isameas.lisp` is the part that no ISA owns: which registers a chain reads and writes, the latency chain, the
throughput block, the kernel's frame and loop, and the model. The kernels' entry, loop end and exit come from the
ABI's facts (`src/core/abi.lisp`: the argument registers, the callee-saved ones, the fixed ones), written with the
description's own forms.

## Use

```sh
cmake -B build -DXSPE_ISAMEAS_NAME=znver5 -DXSPE_ISAMEAS_BASE=znver4 \
      "-DXSPE_ISAMEAS_DOC=AMD Zen 5: ..." -DXSPE_ISAMEAS_CPU=15
ninja -C build isameas        # writes src/isa/x86/cost/znver5.lisp
```

The target is in `CMakeLists.txt`, so a tree without tests (`XSPE_ENABLE_TESTING` off) has it too. It measures
the build's CPU host (`XSPE_HOST`) on a Linux host. It loads the build's files of that ISA and the base model's.
Then add the core's `-march` name to `cmake/costauto.cmake` and `tests/core/costauto.cmake`, and the model to
`docs/cost.md`. The test `cost_regen` leaves out a model that isameas (or x86meas) wrote.

## Steps

`isameas.cmake` runs them, for the target and for the tests `isameas_x86` (`tests/isa/x86/tests.cmake`) and
`isameas_a64` (`tests/isa/a64/tests.cmake`):

1. `ctil --set isameas=gen` writes `bench.c`: for each form, a latency chain and a throughput block of its
   bytes, as kernels, and the table of them (`isameas.h`).
2. The C compiler builds `bench.c` with `harness.c`.
3. `harness [--cpu N] [--iters N]` runs each form in a child process, on one thread, and prints
   `(class width "form" latency throughput)` in core cycles. A form that the core refuses is named, and the
   others go on. Three runs take less than one second.
4. `ctil --set isameas=model` writes the model: the median of each class and width, in place of the base
   model's figures.

The test `isameas_x86` gives `-DBASE=host`: the base model is the first of `HOST_BASES` whose features the
running CPU has (`cmake/hostcpu.c`), and gives the CPU's features to step 1, so that no kernel holds a form
that it lacks. A CPU with none of those models fails the test with "nothing measured". On x86-64 a form
with a 16-bit immediate under 0x66 is not measured: the length-changing prefix stalls Intel's predecoder.

`-DRUN=OFF` stops after step 1: the kernels of a core that the building machine is not (an A64 `bench.c` on an
x86-64 host). `-DMC=llvm-mc` then disassembles every kernel (`mccheck.cmake`, `-DMATTR=+all` for the
description's instructions after the base). The model's header names the base model's file: the input that
defines it. `-DCHECK=ON` stops on a figure
that is not plausible (the class `alu`'s latencies are the reference's 1 cycle) and loads the model written.

## The bench and its runners

`bench.c` and `isameas.h` are data only, the same on every system: they name no header of a system and call
nothing. A kernel is the code of a function `void k(long iterations, const void *constants)` of the ABI that
`isameas_abi` names, with its loop on a 64-byte boundary. What belongs to a system and a core is in a runner:
the executable memory, the timer, the pinning to a core and the isolation of a form that the core refuses.

- `harness.c` is the runner on a POSIX system (Linux, the BSDs): `mmap` and `mprotect`, a child process for
  each form (`SIGILL` named), `sched_setaffinity` for `--cpu`. Its timer is `rdtsc` on x86-64 and `CNTVCT_EL0`
  on A64 (more iterations there: the generic timer is slower than the core). Each figure is divided by the time
  of the reference (`isameas_ref`, the ISA's 1-cycle add in a chain), so the timer's unit does not count.
- Amberlith's cost probe links the same `bench.c` into its runner for phones, the Switch, the PS3 and PCs
  (`sigsetjmp` and `siglongjmp`, or the platform's fault handling). Its results go back through step 4
  (`tools/cost-manifest.lisp`).
- A host without POSIX (MS-DOS: no `fork`, no signals as on Unix) needs a runner of its own: a DPMI exception
  handler, or the forms the CPU lacks left out by CPUID; `rdtsc` or the PIT as the timer (the PIT on an i486).
  It is not written yet.

## Limits

- The uops, the ports and the core's widths (dispatch, ROB) stay the base model's. A timing does not give them.
- Classes that need memory, a branch target or a wait (`*x86-unmeasured*`, `*a64-unmeasured*`) stay the base
  model's.
- A form that reads and writes the flags gets no throughput: the flags would chain it.
- A form whose destination has another type than all its sources (`vmovd r32, xmm`) gets no latency.
- The constants are 1 (1.0 in a vector): a divide by 1 is a divider's fastest case.
- x86-64: the description's access of an operand is checked against the body. VCOMISD's first operand is `:w`,
  and the body writes only the flags. ROL r/m8, 1's operand is `:w`, and the body reads it (the SDM: `r, w`).
  These are gaps in the description. An ABI that keeps vector registers across a call (`win64`) is refused.
- A64: an instruction's class is its price's (`a64-insn-cost` / `derive-insn-cost-class` under the base model): the kind of the dearest
  operation of its body, the decoder's arithmetic on its fields not counted, and for a write of a SIMD and FP
  register the vector class `defcostkinds :a64` gives (`:valu`, `:vmul` ...). Its float kinds are the scalar
  classes: no A64 model has vector float rows.
- A64 has not run on a core yet: the test `isameas_a64` checks the kernels' words against llvm-mc, and
  `isameas_a64_run` runs them on an A64 Linux host.
