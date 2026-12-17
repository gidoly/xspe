# nvsass — Unified NVIDIA SASS Shader ISA

`src/isa/nvsass/` (`:isa.nvsass`) unifies NVIDIA's SASS shader architectures into a multi-model ISA family selected at build time via `XSPE_NVSASS_MODEL`, mirroring [`src/isa/nvmme/`](../nvmme/README.md).

## Models

- `sm53` (`model/sm53.lisp`, `sm53-*.lisp`, `gen/sm53-enc.lisp`): Maxwell 2nd-gen (Tegra X1 / GM20B) — 64-bit encodings with 3-instruction control words, semantics, warp/lane executor, assembler, and TIC/GMMU surface helpers (`sm53-surf.lisp`)
- `sm75` (`model/sm75.lisp`, `cost/sm75.lisp`): Turing (TU10x) — 128-bit instructions, uniform datapath, tensor MMA, DocumentSASS cost model `nvsass-sm75`
- `sm80` (`model/sm80.lisp`, `cost/sm80.lisp`): Ampere (GA100) — 128-bit instructions, TF32/BF16/FP64 MMA, DocumentSASS cost model `nvsass-sm80`
- `sm86`, `sm87` (`model/sm86.lisp`, `model/sm87.lisp`, `sm86-*.lisp`, `gen/sm86-enc.lisp`): Ampere (GA10x / GA10F / Orin) — full 128-bit instruction set, warp execution state, assembler, SPH v4 host interface, and DocumentSASS cost model `nvsass-sm86`
- `sm89` (`model/sm89.lisp`, `sm89-*.lisp`, `gen/sm89-enc.lisp`): Ada Lovelace (SM89) — full 128-bit instruction set, warp execution state, assembler, runtime encoder, and DocumentSASS cost model `nvsass-sm89`
- `sm90`, `sm90a` (`model/sm90.lisp`, `model/sm90a.lisp`, `cost/sm90.lisp`): Hopper (GH100) — WGMMA, TMA, DPX, DocumentSASS cost model `nvsass-sm90`
- `sm100`, `sm100a`, `sm100f`, `sm103`, `sm103a`, `sm103f`, `sm110`, `sm110a`, `sm110f`, `sm120`, `sm120a`, `sm120f`, `sm121`, `sm121a`, `sm121f` (`model/sm1*.lisp`, `cost/sm1*.lisp`): Blackwell family DocumentSASS models (`nvsass-sm100`, `nvsass-sm103`, `nvsass-sm110`, `nvsass-sm120`)

Per-model CMake file lists `XSPE_NVSASS_<MODEL>`, `XSPE_NVSASS_ALL_COSTS`, and `XSPE_NVSASS_ALL_SIDL` are generated from `model/*.lisp`, `cost/sm*.lisp`, and (when `-DXSPE_DOCUMENTSASS_DIR=<dir>` is provided) build-time `gen/nvsass/sidl-sm*.lisp`, and tested in [`tests/isa/nvsass/tests.cmake`](../../../tests/isa/nvsass/tests.cmake).

## Shared DocumentSASS Cost & SIDL Encoding Layers

`cost.lisp` provides a single shared scheduling and latency query API over all 9 `:isa.nvsass` DocumentSASS cost models (`nvsass-default-cost-model`, `nvsass-mnemonic-base`, `nvsass-op-sets-of`, `nvsass-op-class`, `nvsass-op-pipe`, `nvsass-insn-cost`, `nvsass-insn-cost-units`, `nvsass-pair-latency`, and `nvsass-pipeline-occupancy`).

`sidl.lisp` loads the generated DocumentSASS SIDL class encoding tables from `${CMAKE_BINARY_DIR}/gen/nvsass/sidl-sm{75,80,86,89,90,100,103,110,120}.lisp` at build time when configured with `-DXSPE_DOCUMENTSASS_DIR=<dir>` (via `tools/isagen/nvsass.lisp`, target `nvsass_sidl_gen`; nothing `nvdisasm`-derived is committed) and works cleanly with empty tables when absent. It exposes `nvsass-sidl-arch`, `nvsass-sidl-count`, `nvsass-sidl-by-class`, `nvsass-sidl-by-mnemonic`, `nvsass-sidl-decode`, `nvsass-sidl-field`, and `nvsass-sidl-extract`.

## Roadmap

1. **Scaffold & shared cost query layer** (done): package, model descriptors, `nvsass-model-*` compile-time dispatch helpers, and shared DocumentSASS queries.
2. **SM89 consolidation** (done): moved `src/isa/sm89/` into `src/isa/nvsass/` and retired `src/isa/sm89/`.
3. **SM86 consolidation** (done): moved `src/isa/sm86/` into `src/isa/nvsass/` and retired `src/isa/sm86/`.
4. **DocumentSASS SM75..SM121f expansion** (done): moved all DocumentSASS cost models from `src/isa/cuda/cost/` into `src/isa/nvsass/cost/` and added model descriptors for SM75..SM121f.
5. **SM53 consolidation** (done): moved `src/isa/sm53/` shader ISA and surface hooks into `src/isa/nvsass/` and retired `src/isa/sm53/`.
6. **SIDL encoding tables** (done): added build-time `tools/isagen/nvsass.lisp` generator (`-DXSPE_DOCUMENTSASS_DIR=<dir>`, zero committed `nvdisasm`-derived tables) and unified `sidl.lisp` decode/lookup queries.

## SM53 Shaders (Maxwell, GM20B)

Package `ISA.NVSASS` (consolidated from the retired `src/isa/sm53/` area). The Switch's GPU (GM20B) runs SM53 shaders: 64-bit instruction words, one warp of 32 lanes here. Each lane has its own pc and its own reconvergence stack; the warp step joins the lanes that diverged (`sm53-state.lisp`, `sm53-exec.lisp`). See [docs/a64-from-sail.md](../../../docs/a64-from-sail.md) for how the description is made.

| File | Contents |
|---|---|
| `sm53-state.lisp` | `defisa nvsass` (64-bit words for `sm53`), one warp: R0-R254 and RZ, P0-P6 and PT, CC and local memory a lane, the constant buffers and shared memory a warp, the operand macros of the R, C and I forms; where the warp width is used |
| `sm53-defsm.lisp` | `defsm53enc` (a generated encoding) and `defsm53` (semantics on it) |
| `gen/sm53-enc.lisp` | every form's encoding, from ScarletNX's Sail and `sm53.decode` (`tools/sailscaf`, `tools/sailscaf/sm53.names`, target `sm53-regen`) |
| `gen/sm53-stubs.lisp` | not loaded, committed: each form's Sail as a comment and a `(todo)` body, to copy into the semantics |
| `sm53-int.lisp` | IADD, IADD32I, IADD3, LOP, LOP32I, LOP3, MOV, MOV32I, SEL, ISETP, ISET, IMNMX, SHL, SHR, BFE, BFI, ISCADD, ISCADD32I, POPC, FLO, IMUL, IMUL32I, IMAD, IMAD32I, XMAD, LEA, LEA.HI, SHF, PRMT, ICMP, I2I, VADD, VABSDIFF, VSET, VSETP, VSHL, VSHR, VMAD, VMNMX, IDE; the forms a body refuses (`raise :not-described`) are said at each body, and the choices that rest on a hypothesis are marked |
| `sm53-pred.lisp` | PSET, PSETP, CSET, CSETP, P2R, R2P: the predicates and the condition code as values |
| `sm53-ldst.lisp` | LDG, STG, LDS, STS, LDL, STL, LDC |
| `sm53-fpu.lisp` | FADD, FADD32I, FMUL, FMUL32I, FFMA, FFMA32I, FMNMX, FSETP, FSET, FCMP, FCHK, F2F, F2I, I2F, MUFU, RRO and the doubles (DADD, DMUL, DFMA, DMNMX, DSET, DSETP) on the core's IEEE primitives (docs/float.md), with Maxwell's rules around them: the rounding field, FTZ, FMZ, .SAT, the canonical NaN, FMUL's scale; MUFU's functions as core's `fapprox` of their exact values with PTX's bounds ([PTXISA]) |
| `sm53-flow.lisp` | BRA, BRX, JMP, JMX, CAL, JCAL, PRET, RET, SSY, SYNC, PBK, BRK, PCNT, CONT, PEXIT, EXIT, KIL, BPT: one lane's control flow on its own copy of the reconvergence (CRS) stack, the condition code's test, the encodings with no guard |
| `sm53-io.lisp` | ALD, AST, IPA, OUT, S2R, PIXLD: the lane's attribute spaces (`ain`, `aout`, a word for each attribute address), its system registers (`sv`) and pixel values (`pix`); the vertex and patch forms, IPA's sc and offset modes and OUT refused |
| `sm53-tex.lisp` | TEXS, TLDS, TLD4S, TEX, TLD: the handle word `offset` of the bound handles (`th`), the coordinates from the registers, the sample, fetch or gather by the core's `shade-tex-*` (one component each), the components to the registers as each form puts them; the bindless forms, TLD4, TXQ, TMML, TXD, the surfaces, AOFFI, MS and the level clamps refused |
| `sm53-exec.lisp` | the executor, the decoder, one lane's step (the guard, the scheduling words skipped), one warp's step with the reconvergence (the live lanes at the lowest pc run), `sm53-warp-start`, `sm53-warp-run` |
| `sm53-asm.lisp` | the assembler of test programs from `gen/sm53-enc.lisp`: a word with the default guard and test, a program's layout with its scheduling words and labels, a word listed back |
| `sm53-surf.lisp` | the GPU engine's surface backing (`sm53-surf-load`, `sm53-surf-store`, `sm53-launch-surf-handle*`) over [`src/dev/gpu/nvgpu/`](../../dev/gpu/nvgpu/README.md) GMMU/TIC memory (decoupled from the standalone shader ISA `XSPE_NVSASS_SM53`, loaded via `XSPE_NVSASS_SM53_SURF`) |

Field names are the manual's where it has them (`rd`, `ra`, `rb`,
`cbuf-bank`, `cbuf-offset`, `imm`, `imm-sign`, `pred`, `pred-not`), else
the Sail's comment's word (`cc`, `x`, `avg`, `lut`), else the place (`b47`
one bit, `f48w2` two bits from 48). A field the Sail does not read but the
translator's C does is added by the names file (`+LDG 45:1 e`).

The fields the Sail does not read (the flow's targets, the condition
code's test, a constant buffer form's bit, the attribute instructions'
registers, IPA's sample mode and predicate, PIXLD's) are placed as Mesa's GM107
emitter and envytools place them ([MESAGM107], [ENVYGM107]; the test
[`tests/isa/nvsass/sm53_witness.c`](../../../tests/isa/nvsass/sm53_witness.c) with `XSPE_REGEN`).

Sources ([SCARLETNX], [EDEN], docs/refs.md): ScarletNX `src/nx/gpu/shader/sail/*.sail`, `sm53.decode` (its
encodings are Eden's `maxwell.inc`, GPL-2.0-or-later), and the translator
functions the Sail calls (`emit_int.c`, `registers.c`, `emit_memory.c`).
The Sail describes ScarletNX's translator, not the hardware: where they
can differ, a body says so (IADD's carry in of 2).

### The normalized vocabulary (SM53)

The description uses docs/norm.md's forms: `defregs` (`gpr` with RZ as
its zero register, `pr` the predicates as one register, P0-P6 its bits 0-6
and PT bit 7, always 1, and `cc` as a flags register with the fields
`zf sf cf of`), `defexceptions` (`:illegal`), `defcontrol` (8-byte
instructions, a branch from the next one), `defmem` (little-endian,
64-bit addresses), and in the bodies `reg`, `set-reg`, `reg-field`,
`set-reg-fields`, `mem`, `set-mem`, `raise`, `bitrev`, `bit-field`.

Helpers with no core form yet, the candidates (a field of a run-time width, its insertion and an unsigned
64-bit integer converted in a run-time mode were helpers too: the core's `sext`, `dpb` and `int-to-f` take
them now, step 9's gap G12):

| Helper | Meaning | Where |
|---|---|---|
| `not32` | the 32-bit complement, `(wrap 32 (lognot x))` | `sm53-int.lisp` |
| `umin` | the smaller of two integers | `sm53-int.lisp` |
| `subword-get`, `subword-put` | the byte or halfword of a word that a byte address picks | `sm53-ldst.lisp` |
| `gpu-sat` | a float clamped to [+0, 1.0], a NaN +0 (GPU saturation), where the field asks for it | `sm53-fpu.lisp` |
| `fmod-f`, `fmod32` | an operand's absolute value, then its negation | `sm53-fpu.lisp` |

MUFU (COS, SIN, EX2, LG2, RCP, RSQ, SQRT, RCP64H, RSQ64H) is core's
`fapprox` of each function's exact value, with the bound PTX states for
the instruction NVIDIA's compiler makes of it ([PTXISA] 9.7.3), and exact
at the special values; a function code past 8 raises `:not-described`.
RRO is the identity on its operand (the Sail), and FCHK sets its predicate
(the Sail); both are marked as hypotheses. Not written: FSWZADD (it reads
the other lanes of a quad, step 9h) and the halves (HADD2 ..., gap G13).
The FP rules that rest on a hypothesis, not on a capture of the GM20B, are
marked in `sm53-fpu.lisp`: the canonical NaN `#x7FFFFFFF`, `.SAT` of `-0`, FMUL's scale
as a second rounding, FCMP's FTZ, the doubles' rounding field.

The ISA's own helpers (their meaning is Maxwell's): `int-add`,
`int-compare`, `combine`, `cc-logic`, `half3`, `size-words`,
`pred` and `set-pred` (a bit of PR, folded where the index is known),
`rm-of`, `daz32`, `ftz32`, `canon`, `fb-imm`, `fcompare`, `fcompare-f`, `negf`,
`negd`, `dword-a`, `dword-rc`, `mufu-trig`, `mufu-lg2`, `mufu-64h`,
`f2f-one`, `f2i-one`, `i2f-one`,
`pred-neg`, `cbuf`, `shared-word`, `local-word`, `b-reg`, `b-cbuf`,
`b-imm`, `ldg-address`, `shared-address`, `mul-word`, `imad-body`,
`xmad-half`, `xmad-body`, `lea-lo`, `lea-hi`, `shf-body`, `prmt-byte`, `i2i-sat`, `video-imm16`, `vm-select`, `video-operand`,
`vcompare`, `video-exec`.

### SM53 Tests (`tests/isa/nvsass`)

- `sm53_isa_standalone`: standalone load of `XSPE_NVSASS_SM53` with zero `:dev.gpu.nvgpu` dependency.
- `sm53_sem`, `sm53_lle`, `sm53_prog`, `sm53`, `sm53_fp`, `lower_sm53fp`, `sm53_flow`, `lower_sm53flow`, `sm53_asm`: SM53 instruction semantics, warp/lane execution, floating-point/control-flow lowering, and assembler tests.
- `sm53_witness` (`XSPE_REGEN`, `XSPE_MESA_DIR`, `XSPE_ENVYTOOLS_DIR`): cross-checks `gen/sm53-enc.lisp` against Mesa GM107 and envytools.
- `sm53_tex`: exercises `sm53-surf.lisp` texture/surface helpers over `:dev.gpu.nvgpu` (`XSPE_DEV_GPU_NVGPU_GM20B`).
