# Shader programs

## Index

* [The abstract programmable pipeline (`CORE`)](#the-abstract-programmable-pipeline-core)
* [The RSX's programs (`ISA.RSX`)](#the-rsxs-programs-isarsx)
* [Translation to SPIR-V](#translation-to-spir-v)
  * [Matched at build time (`rsxspv.lisp`)](#matched-at-build-time-rsxspvlisp)
  * [Written by hand (`rsxspvt.lisp`), and why](#written-by-hand-rsxspvtlisp-and-why)
  * [The stage interface](#the-stage-interface)
  * [Keys and caches](#keys-and-caches)
* [The PS Vita's programs (`ISA.USSE`, `ussespv*.lisp`)](#the-ps-vitas-programs-isausse-ussespvlisp)
* [The Switch's programs (`ISA.SM53`, `spvxl.lisp`)](#the-switchs-programs-isasm53-spvxllisp)
* [Tests](#tests)
* [Open](#open)

A GPU's programmable stages are described the way its fixed state is
([design.md](design.md)): one guest- and host-neutral vocabulary in the
core, the guest's programs as an ISA written in it, the host's shading
language realising it, and a pair front-end that matches the two at build
time and writes the translator that runs.

| Where | What |
|---|---|
| `src/core/shade.lisp` | the abstract programmable pipeline: stages, interfaces, 4-lane values, the shading machine |
| `src/isa/rsx/vp.lisp`, `fp.lisp` | the RSX's vertex and fragment programs: encodings, decoders, semantics, interpreters, assemblers |
| `src/isa/spirv/shade.lisp` | the pipeline in SPIR-V, at run time: registers, interface slots, uniform banks, samplers, control, a test harness |
| `src/isel/rsxspv.lisp` | the pair at build time: RSX operations covered by SPIR-V tiles, the generated emitters |
| `src/isel/rsxspvt.lisp` | the pair at run time: the translator (operands, writeback, precisions, control flow, the stage interface) |
| `src/isel/rsxvkpg.lisp` | modules per program and key, cached; constants uploaded per draw |

## The abstract programmable pipeline (`CORE`)

**Values.** A shading value is a vec4: four IEEE singles in a v128, component
x in lane 0 (the most significant, as `vec.lisp` numbers lanes). It is also
how `src/isa/spirv` models a `v4f32`, so a lane-wise operation is the same
`VMAP` on both sides. `FMAP` writes one, its body with the IEEE primitives
on the lanes' bits ([float.md](float.md)), the same primitives SPIR-V's
semantics use; `(fconst :f32 1.0)` is a constant's bits:

```lisp
(fmap (a b) (fmul :f32 :rne a b) x y)
;; => (vmap 32 (lambda (a b) (fmul :f32 :rne a b)) x y)
```

Swizzles (`VEC4-SWIZZLE`: component k of the result from bits 2k..2k+1 of
the selector), write masks (`VEC4-MERGE`: bit k is component k), dot
products (`VEC4-DOT`, summed in order, each step rounded), saturation,
floor, fraction and sign on bits, condition masks (`SHADE-COND-MASK`: the
lanes of a condition register that compare with 0 as lt/eq/gt ask), binary16
(`F16-BITS`, `BITS16-F32`), packing as GLSL.std.450 defines it [GLSL450],
sRGB [SRGB].

**Stages and interfaces.** A stage (`shade-stage`: vertex, fragment) reads
input slots and writes output slots, each carrying a `shade-slot`:
attribute, varying (with a `shade-interp`: smooth, flat, noperspective),
position, point size, clip distance, frag coord, front facing, colour
target, depth. It reads uniform banks and samples textures of a `shade-dim`
(1D, 2D, 3D, cube) with a `shade-lod` (implicit, bias, explicit, gradient)
and the flags projective and shadow compare. A translator records what a
program uses in a `SHADE-IFACE`; the host declares from it.

**The machine.** `SHADE` is one invocation's state for reference
interpreters: 64 temporaries, 16 inputs and outputs, 512 constants, 2
condition and 2 address registers, a program counter, a call stack, loop
and if stacks, the kill flag. Texture sampling and derivatives are hooks
(`SHADE-SAMPLE`, `SHADE-DERIVATIVE`) that a harness defines again.

Nothing in it names the RSX. A GameCube/Wii TEV stage (a fixed-function
combiner) is a short program of the same values: lane maps (`FMAP` of
`(a - b) * c + d` forms), clamps, the compare modes as `SHADE-COND-MASK`
selects, texture reads through `SHADE-SAMPLE`; its registers are
temporaries, its konst colours a uniform bank.

## The RSX's programs (`ISA.RSX`)

Facts from [RPCS3] (by file in [refs.md](refs.md)); what no source covers is
marked *(unverified)* in the files.

**Vertex programs** live in the RSX (544 slots of four words, uploaded with
`NV4097_SET_TRANSFORM_PROGRAM`), run from `SET_TRANSFORM_PROGRAM_START`. A
slot issues a vector and a scalar operation on shared sources, so the
128-bit word is two ISAs, `RSX-VPV` (vector opcode, D1 bits 22..26) and
`RSX-VPS` (scalar, D1 bits 27..31), each ignoring the other's opcode:

```lisp
(defvp vec vmad #x04 "Multiply and add, rounded twice"
  (vp-vec-write (fmap (a b c) (fadd :f32 :rne (fmul :f32 :rne a b) c) (vp-src 0) (vp-src 1) (vp-src 2))))
(defvp sca srcp #x02 "Reciprocal"
  (vp-sca-write (fmap (c) (fdiv :f32 :rne (fconst :f32 1.0) c) (vp-srcx 2))))
```

`VP-SRC` is a source (temporary, input, constant direct or through an
address register; swizzle, abs, negate), `VP-SRCX` its x in every lane (the
scalar slot's input), `VP-VEC-WRITE`/`VP-SCA-WRITE` the writeback (mask,
saturate, conditional lanes, temporary and/or output, else the condition
register). Branches and calls (BRA BRI BRB CAL CLI CLB RET) move the
machine's program counter. `VP-RUN` interprets a program.

**Fragment programs** live in guest memory; each 32-bit word is stored with
its 16-bit halves swapped (`FP-FETCH`), and an instruction reading a
constant is followed by the constant. `RSX-FP` has the 67 opcodes; the
writeback (`FP-WRITE-RESULT`) applies scale, the half-register store,
saturation and the precisions (f16, fixed12, fixed9) as RPCS3's hardware
notes describe, and conditions. R registers are 4 words; H registers are
packed halves of them (H2n in R n's x and y words), so mixing the two is
exact. IFE, LOOP/REP, BRK, RET and KIL are structured. `FP-RUN` interprets.

Not done: VP PSH/POP; FP CAL (not emitted by the Cg compiler, per RPCS3),
TEXBEM, TXPBEM, BEMLUM, TIMESWTEX. *(unverified)*: the order of a VP slot's
two operations (here vector first), EXP/LOG (as NV_vertex_program defines
them), the TXL/TXB level (source 1's x), the f16 truncation (RPCS3's model).

## Translation to SPIR-V

### Matched at build time (`rsxspv.lisp`)

Every RSX operation whose semantics is a result written from a lane map of
its sources is covered by SPIR-V tiles with the generic matcher
([isel.md](isel.md)): v4f32 operations (`OpFAdd` `OpFSub` `OpFMul` `OpFDiv`
`OpFNegate`, GLSL `FAbs` `Floor` `Sqrt` `InverseSqrt` `Exp2` `Log2` `Sin`
`Cos` `Pow`), comparisons to v4bool and `OpSelect`, instantiated from their
`DEFSPV` semantics and priced by the GPU cost model. The cheapest cover
becomes a branch of a generated emitter (`RSXSPV-PLAN-RSX-VPV` ...), C after
ctil.

Both sides are written with the same IEEE primitives, so a lane body
matches as it is (float constants are their bits). On the SPIR-V side,
under the environment the modules declare (NaNs and infinities preserved:
`SignedZeroInfNanPreserve` [FLOATCTL] where the device supports it), the
guards spelling IEEE behaviour out are the primitive's own behaviour
(`x / 0` is `fdiv`'s signed infinity, the square root of a negative number
`fsqrt`'s NaN), each an IEEE identity checked on samples (`isel_rsxspv`).
The RSX's own rules (MIN/MAX as `b < a ? b : a`, SGE as `b <= a`, the
precision clamps, RCC's range) are written around the primitives in
vp.lisp and fp.lisp; its transcendental functions use the local helpers
`fexp2` `flog2` `fsin` `fcos` `fpow` (src/core/shade.lisp).

**Pair policy.** The precision Vulkan allows an operation [VKSPEC] (division
2.5 ULP, transcendentals) is accepted for the RSX's, which is itself not
exact; the GPU tests compare within a tolerance. An undefined host result
never matches (`FMin` and `FMax` are undefined on a NaN, so they are covered
by a compare and a select; RSX `POW` is `2^(y log2 x)`, which is how the
RSX computes it).

Matched (51 of 112 operations; every covering verified against the RSX
semantics on 80 samples with zeros, infinities, NaNs and denormals):

| Slot | Operations |
|---|---|
| VP vector | MOV MUL ADD MAD MIN MAX SLT SGE SEQ SGT SLE SNE FLR FRC SSG SFL STR |
| VP scalar | MOV RCP RCC RSQ LG2 EX2 SIN COS |
| FP | MOV MUL ADD MAD MIN MAX SLT SGE SLE SGT SNE SEQ FRC FLR RCP RSQ EX2 LG2 LRP COS SIN POW DIV DIVSQ SFL STR |

The lane-wise steps around an operation are matched the same way. They
are a fragment source's modifiers (saturation, absolute value, precision,
negation) and a result's scale, half storage and precision. fp.lisp
writes them as lane functions (`DEFLANE`, src/core/shade.lisp), with IF
over comparisons and the bits through LOGAND. Their bodies are covered by
the float tiles together with the integer ones, the bitcasts between a
float lane and its bits, and GLSL `Trunc`. A parameter other than the
lane is the instruction's choice, a test on it is static, and the
generated emitter (`RSXSPV-LANE-<NAME>`) branches on it when the
instruction is translated. `isel_rsxspvlane` checks each cover against
its lane function on every choice and on special and random lanes.

The steps on whole vectors are matched with a vec4 kind. A source's
swizzle and modifiers (`VP-OPERAND-VALUE`, `FP-OPERAND-VALUE`) and a
result's masked, conditional write (`SHADE-WRITE-MERGE`, its condition the
lane function `SHADE-COND-LANE`) are vector functions (`DEFVEC`,
src/core/shade.lisp), and the interpreters call them. Their cover keeps a
vector a v4f32 id: VEC4-SWIZZLE is an `OpVectorShuffle` of the vector
with itself, VEC4-MERGE with a mask of choices an `OpVectorShuffle` of two
vectors, and a merge under the condition an `OpSelect` on the v4bool of
SHADE-COND-LANE (a :bool lane cover), merged under the mask. A VMAP's
lambda is covered as a lane. The selector and the mask are the
instruction's choices: the generated emitter (`RSXSPV-VEC-<NAME>`)
computes the literals from them. `isel_rsxspvvec` checks the shuffle and
the select against SPIR-V's own semantics on every selector and mask, and
each cover against its function on every choice. The register reads
themselves (a temporary, an input, a constant) stay the translator's.

### Written by hand (`rsxspvt.lisp`), and why

| What | Why |
|---|---|
| register reads (temporaries, inputs, constants, the half registers' packing), the choice of destination | where a value lives, not what it is |
| DP2/DP3/DP4/DPH/DP2A, DST, LIT/LIF, EXP/LOG, NRM, REFL, BEM | not lane maps (lanes read other lanes); written over `SPS-DOT` and composites |
| ARL | an integer result in the address registers |
| packing (PK*/UP*), DDX/DDY, texture samples | no SPIR-V semantics to match (images, derivatives, packing) |
| control flow | the VP's unstructured branches and calls become a dispatcher: a structured loop around a switch on the program counter, one case per basic block, an explicit return stack, a trip limit; straight-line code when there is no branch. The FP's IFE/LOOP/REP/BRK/RET/KIL are selections, loops, returns and kills in a body function |

### The stage interface

| | |
|---|---|
| vertex inputs | location i = RSX attribute i, a vec4 (the presenter's vertex input, `src/present/vertex.lisp`) |
| vertex outputs | o[0] Position; o[k] location k (k = 1..15), (0, 0, 0, 1) where the output mask leaves it out; point size o[6].x; clip distances o[5].yzw, o[6].yzw by `SET_USER_CLIP_PLANE_CONTROL` (LT keeps the negative side) |
| fragment inputs | WPOS FragCoord (y from the window height for a bottom-left origin); COL0 1, COL1 2 (the back colours 3 and 4 with two-sided lighting, by FrontFacing), clamped to [0, 1]; FOGC 5; TEX0..7 7..14; TEX8 15; TEX9 6; SSA ±1 from FrontFacing |
| fragment outputs | colour targets from R0 R2 R3 R4 (H0 H4 H6 H8 for 16-bit exports); FragDepth from R1.z with depth export; the alpha test as a discard |
| uniforms | set 1 binding 0: vertex constants c[0..511], parameters c[512] (point size, transform branch bits); set 1 binding 1: fragment parameters u[0] (alpha reference, window height), the program's constants from u[4]; dynamic offsets into the upload buffer, aligned to `minUniformBufferOffsetAlignment` |
| textures | set 0 binding u = fragment unit u, 16 + u = vertex unit u (pushed, or a set of the frame's pool without push descriptors: `src/isel/rsxvktx.lisp`); the kind and the shader's share of the format (BX2, signed, sRGB, unnormalised coordinates, alpha kill) come from the texture layer |

### Keys and caches

A module depends on the program and on an `RSX-SHADE-KEY`: the output mask,
clip planes, vertex texture kinds (vertex); shader control, texture
coordinate control, texture kinds and format work, two-sided lighting, flat
shading, the number of colour targets, the alpha test's function, the window
origin (fragment). `src/isel/rsxvkpg.lisp` keeps 64 modules per stage by
the hash of the program's code (fragment constants left out) and the key's.
Per draw it uploads the vertex constants and parameters and the fragment
program's constants (read from guest memory at their slots), and binds them.

## The PS Vita's programs (`ISA.USSE`, `ussespv*.lisp`)

The SGX543's USSE programs (src/isa/usse/README.md) are 64-bit words over
banks of 32-bit registers, read in a type per operand. Facts from
[SCARLETNX] and [VITA3K] (refs.md).

| Where | What |
|---|---|
| `src/isa/usse` | the state, the operand model, 54 encodings and their semantics, `usse-run`, the GXP format (`gxp-parse`, `gxp-run`) |
| `src/isel/ussespv.lisp` | the pair at build time: 27 of 56 operations covered by SPIR-V tiles (VMAD, VMAD2, the NMAD operations but the dot product and the derivatives, VCOMP, VMOV, VBW but its rotate, the integer multiply-adds); src/isa/usse/README.md says why each other one is not |
| `src/isel/ussespvt.lisp` | the translator at run time: the operands through the ISA's own decode, the guard, the blocks, the interface; what no tile covers, by hand, each with its reason |
| `src/isel/ussespvx.lisp` | `ussespv-program`: modules per program, stage and key, cached (32) |

Interface (the contract with the presenter's draws, `src/isel/gxmvk.lisp`):
attribute parameter i (its rank among the attributes) at location i (vec4
floats) into PA; the varyings at ScarletNX's locations (colour 0 1, colour
1 2, fog 3, texture coordinates 4-13); Position from O0-3 through the
viewport's z (`z' = zscale z + zoffset w`; or z as it is when the key's
`usk-depth-form` is 1, the viewport's depth range then the transform), or
from window coordinates when the viewport is off; the colour at location 0; each container's
uniform buffer (0-13, 14 the default) into SA from the draw's data block
(set 1 binding 2, a storage buffer: the buffers' word offsets, the
viewport's z, its state and the pass's size, then the words); textures in
set 0, a fragment program's unit u at binding u, a vertex program's at
16 + u.

Not done: SOP2M, SOP3, VLDST, the SMP gathers and queries in
SPIR-V (the interpreter has them); integer vertex attributes; the call and
return. A program that reads its pixel's colour (GXP flag 7) starts with it
in O0 in its output type, read as input attachment 0 (set 0 binding 20,
colour target 0 read in place: VK_KHR_dynamic_rendering_local_read,
`usk-local-read`); on a device without it it is refused
(why 33). A program with one of them gets no module, and the
module's `usm-why` says which (`ussespv-say-why` names it).

| Test | What |
|---|---|
| `usse_sem`, `usse_prog`, `lower_usse`, `usse_gxp` | the decoder, the encodings against Vita3K's patterns, each instruction on values, a program evaluated and lowered, a GXP program parsed and run |
| `isel_ussespv` | the plans, each against the USSE semantics on samples |
| `lower_ussespv`, `isel_ussespv_val` | the translator lowered to C, its modules through `spirv-val` |
| `isel_ussespv_gpu` | three programs on 64 invocations: the interpreter against the device |

## The Switch's programs (`ISA.SM53`, `spvxl.lisp`)

The translator is generated from SM53's description (`define-spv-translator`,
`src/isel/spvxl.lisp`); the build's instance is `MXSPV` in
`src/sys/nx/gpuvk.lisp` (step 9f). What a draw gives it:

| Part | Where |
|---|---|
| program group | the abstract state's `PROGRAM`, one element for each shade-stage: `IDENTITY` the program's GPU address (slot 1 or 5), `PREFIX` a program that runs first in the same stage (slot 0, NVN's VertexA) |
| interface | `AIN` and `AOUT` are register files of 256 words (`src/isa/sm53/state.lisp`); `MX-SPH-IFACE` (`src/isa/sm53/sph.lisp`) maps each word that the header names onto a `SHADE-IFACE` slot; a word with no slot is refused (reason 10) |
| vertex inputs | generic vector v (0x80 + 16 v) is the attribute at location v, as the state's vertex attribute v |
| vertex outputs | the position (0x70), the point size (0x6c), generic vector v as the varying at location v |
| fragment inputs | FragCoord (0x70-0x7c, 1/w at 0x7c); generic vector v as the varying at location v, flat, smooth or noperspective; a smooth word is the value times FragCoord.w |
| fragment outputs | registers at the end: four for each enabled colour target, then the sample mask, then the depth |
| dual vertex program | one module, two parts (`PARTS`): VertexA's end goes on to VertexB; the header is B's with the union of the maps (`MX-SPH-DUAL`, unverified) |
| constant banks | a storage buffer, set 1 binding 2 (the draw's data block, `host-vkp-bind-gcn`): entry 18 g + b (bind group g, bank b) at words 2 e (the bank's first word) and 2 e + 1 (its words); a word past them reads 0 |
| textures (step 9g) | TEXS, TLDS, TLD4S, TEX and TLD (`src/isa/sm53/tex.lisp`) read the handle word OFFSET of the file `TH` (`:io :handles`) and call the core's `SHADE-TEX-SAMPLE`, `-FETCH` and `-GATHER`, one component each; the tiles of `spv.lisp` write one image instruction for a block's four components. Each handle word the module reads is a unit of set 0: the fragment stage's units 0-15, the vertex stage's 16-19. At the draw, the handle is word OFFSET of the stage's constant bank that `SET_BINDLESS_TEXTURE` selects; its TIC and TSC entries give the texture and the sampler (`MX-DERIVE-TEXTURE`). A unit that is not made refuses the draw (reason 7), and an integer texture too (reason 8) |
| cache | `src/present/progs.lisp`: by address, prefix, stage and key; good while no write over its pages (the texture cache's buckets) and its bytes hash the same. An entry keeps its module's units (`PROGS-UNIT`: the handle word, the sample's flags and dimension) |

## Tests

| Test | What |
|---|---|
| `rsx_vp`, `rsx_fp` | decoders on every operation, listings of GTA SA's programs (`tests/isa/rsx/gta`), the interpreters (branches, loops, aliasing) |
| `isel_rsxspv` | the plans, each tile's normal form against the SPIR-V semantics, each covering against the RSX semantics |
| `isel_rsxspvlane` | the lane functions' covers: every choice covered, each against its lane function on special and random lanes, and against the precision functions they replaced |
| `isel_rsxspvvec` | the vector functions' covers: the shuffle and the select against SPIR-V's semantics on every selector and mask, each cover against its function on every choice and on special and random vectors |
| `isel_rsxspv_val` | 112 modules (every operation, control flow, precisions, texture kinds, state variants, GTA's programs) through `spirv-val` |
| `lower_rsxspv` | the translator lowered to C on GTA's programs |
| `isel_rsxspv_gpu` | 52 random and structured programs, the interpreters against the device (compute harness, `tests/isel/gpurun.c`) |
| `present_gpu`, `present_texgpu` | frames drawn with translated programs on the device |
| `lower_recurse`, `lower_condmod` | the ctil fixes the translator needed |
| `lower_sm53spv`, `isel_sm53spv_val` | SM53's translator: stage programs with their interfaces (`SM53IO`: ALD, AST, IPA, the colour from registers, a dual vertex program, an unmapped word; TEXS, TEX with two units, TLDS and TLD4S), through `spirv-val` |
| `present_mxdrawt`, `present_mxdraw` | the Switch's first draws: translated, cached, a dual vertex program, a branch refused, a textured draw (TEXS by a bound handle), a handle with no header refused |
| `sm53spv_corpus` | local only: the build's translator on a ScarletNX shader corpus (`XSPE_TEST_SM53_CORPUS`), counts |

## Open

Fixed-function fog in the fragment epilogue; `SET_TEX_COORD_CONTROL`'s 2D
mask and centroid; the pixel centre of `SET_SHADER_WINDOW`; point sprites;
denormals (the GT 1030 cannot preserve them); VP PSH/POP; FP TEXBEM and
friends.
