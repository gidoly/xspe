# src/isa/spirv: SPIR-V encodings and semantics

Package `ISA.SPIRV`. SPIR-V is the GPU host's shader ISA (`XSPE_GPU=vk`):
SPU code becomes SPIR-V compute work. SPIR-V is never emulated here. Its
description lets ctil find, for each SPU operation, the cheapest SPIR-V
operations with the same meaning ([docs/isel.md](../../../docs/isel.md)). The
same grammar also drives the run-time encoder that writes modules.

| File | Role |
|---|---|
| `gen/kinds.lisp`, `gen/insts.lisp`, `gen/glsl450.lisp` | Generated from SPIRV-Headers by `tools/spvgen`: every operand kind and enumerant, every instruction, GLSL.std.450 |
| `grammar.lisp` | Compile-time tables for the generated forms, plus `spv-opcode` and `spv-enum` |
| `sem.lisp` | `defspv`, the value model, instantiation, and the forms for open behaviour |
| `int.lisp` | Integer arithmetic, bits, comparisons, bools, select, integer conversions |
| `flt.lisp` | Float arithmetic, comparisons and conversions, under Vulkan's float environment |
| `comp.lisp` | Composite and vector operations, `OpBitcast` |
| `mem.lisp` | Pointers as byte offsets in their storage class, `OpVariable`, `OpAccessChain`, `OpLoad`, `OpStore`, the integer `OpAtomic*`, `OpControlBarrier` (one invocation's view) |
| `ext450.lisp` | GLSL.std.450: `FindUMsb`, `SAbs`, `FClamp`, `Fma`, rounding, ... |
| `emit.lisp` | The run-time module builder and encoder |
| `opt.lisp` | Post-emission SPIR-V word-stream pass (`spv-opt-values`) [SCARLETNX]: intra-block `Private`/`Function` store-to-load forwarding + 32-bit known-bits folding, `OpBitFieldInsert`, and integer `UMin`/`SMin`/`UMax`/`SMax` across emitted `spvxl` instruction boundaries (a joint where per-instruction `isel` cover cannot see inter-instruction `Private` stores/loads) |
| `cost/<vendor>/<family>/<chip>.lisp` (`nvidia/pascal/gp108`, `nvidia/pascal/gp107`, `nvidia/turing/sm75`, `nvidia/ampere/ga104`, `nvidia/ada/ad102`, `amd/gcn5/raven`, `amd/gcn5/renoir`, `amd/rdna2/vangogh`, `amd/rdna2/navi22`, `arm/valhall/g715`, `apple/apple10/m5`), `cost/generic.lisp` | The GT 1030, GTX 1050, RTX 3060 Ti, RTX 4090, two Vega 8 (Picasso, Barcelo), Steam Deck, RX 6700 XT, Mali-G715 and Apple M5 cost models, each named by its chip, and ucas's estimate for Turing (`sm75`), transliterated from ucas (its prelude; the RTX 4090 and Apple M5 fitted blocks) by `tools/costgen`, and the generic model, their median per class; the build loads `XSPE_COST_GPU` (default `auto`: the build GPU's, else `generic`) |
| `cost.lisp` | `spv-op-cost`: ucas's class of each operation (from its `spirv.c`) and price ([docs/cost.md](../../../docs/cost.md)) |

## Grammar (generated)

```lisp
(spv-kind "StorageClass" :value-enum
  ("UniformConstant" 0 :version "1.0") ...)
(spv-inst "OpIAdd" 128 "Arithmetic"
  (("IdResultType") ("IdResult") ("IdRef" "Operand 1") ("IdRef" "Operand 2")) :version "1.0")
(spv-ext-inst "GLSL.std.450" "FindUMsb" 75 (("IdRef" "Value")))
```

Each call registers its entry at compile time and expands to nothing at
run time. Names are the grammar's own and are looked up without case:
`(spv-opcode OpIAdd)` gives 128, `(spv-enum StorageClass StorageBuffer)`
gives 12, `(spv-enum ImageOperands Bias Lod)` gives 3, and
`(spv-enum Dim "1D")` gives 0. Aliases are accepted. Do not edit `gen/`.
Instead, configure with `-DXSPE_REGEN=ON` and build `spirv_gen`. The
`spirv_gen_fresh` test checks that the committed files match a fresh run.

## Values

Every SPIR-V value is its bit pattern, stored as an integer:

* An integer or float component of width w is an `(unsigned-byte w)`.
  Floats are IEEE bits.
* A bool is a `u1`, with 1 meaning true.
* A composite (vector, struct or array) is its constituents concatenated,
  with **constituent 0 most significant**: the core's big-endian lane view
  (docs/norm.md, topic 5). A `v4i32` is therefore a `v128` whose
  `(lane-be 32 v i)` is component i, and componentwise operations on it are
  core `vmap`s.

Signedness belongs to the operation, never to the type. So `(:int 32)`
covers both `OpTypeInt 32 0` and `OpTypeInt 32 1`.

Type designators: `(:int w)`, `(:float w)`, `(:bool)`, `(:vec n T)`,
`(:struct T...)` and `(:array n T)`. Shorthands are `i32`, `u8`, `f64`,
`bool`, `v4i32`, `v2f64` and `v3bool`.

## Semantics: `defspv`

```lisp
(defspv OpIAdd (a b)
  (:int (w) (wrap w (+ a b))))

(defspv OpShiftLeftLogical (base shift)
  "The result is undefined if Shift >= the bit width of Base's components."
  (:int (w) (if (>= shift w) (undefined w) (wrap w (ash base shift)))))

(defspv OpIAddCarry (a b)                      ; struct result: one form per member
  (:int (w) (spv-members (wrap w (+ a b)) (carry-out w a b))))

(defspv OpFAdd (a b) (:float (w) (fop w (a b) (fadd (ffmt w) :rne a b))))

(defspv (glsl FindUMsb) (value)
  (:int (w) :require (= w 32) (if (= value 0) (ones w) (- (1- w) (clz w value)))))
```

* The parameters name the grammar's operands after the result type and
  id, in order. A `*` operand is written `&rest`. `defspv` checks them
  against the grammar.
* **Componentwise clauses** `(:int ...)`, `(:float ...)` and `(:bool ...)`
  are chosen by the first operand's component class. Each one is a template
  over its parameters `(w rw n)`: the operand component width, the result
  component width and the component count. The body sees one component of
  each operand. A scalar operand next to vector ones (the Offset and Count
  of `OpBitField*`) is the same for every lane. `:require` states which
  types are valid.
* **`(:expand (rt ts lits) body...)`** is compile-time code. Given the
  result type, the operand types and the literal operands, it returns the
  form. Composites, `OpSelect` and `OpBitcast` use it.
* Float bodies are written with the kit's IEEE primitives on the
  components' bits ([docs/float.md](../../../docs/float.md): `fadd`,
  `fround-int`, `flt`, `fnan-p` ...); `(ffmt w)` in a template is the format
  keyword of width w (`:f32`). `(fop w (vars) expr options...)` is a float
  operation under the float environment (see below). Its options are
  `:result :bool`/`:int` (a 1/0 or an integer instead of float bits),
  `:rw`, `:ulp tenths`, `:inexact` and `:guard (test result)`.
  `(fnonfinite w x)` is an infinity or NaN made on purpose (undefined in the
  `:fast` environment).

Instantiation gives the canonical tree that the matcher sees:

```lisp
(spv-sem-lambda 'OpIAdd 'v4i32)
;; => (lambda (a b) (declare ...) (vmap 32 (lambda (a b) (wrap 32 (+ a b))) a b))
(spv-sem-lambda 'OpFAdd 'f32 :fenv '(:denorm :preserve :nan :preserve))
;; => (lambda (a b) (declare ...) (fadd :f32 :rne a b))
(spv-eval (OpVectorShuffle v4i32 :ops (v4i32 v2i32) :lits (5 0 4 3)) x y)
(define-spv-fn iadd-v4 (OpIAdd v4i32))
```

`:ops` gives the value operand types (the default is the result type for
each), `:lits` the literal operands, and `:fenv` the float environment.

### What SPIR-V leaves open

These stay as calls in the tree. The reference evaluator (ECL, `ctil
--eval`) picks one allowed outcome; the two undefined forms are core's
(docs/norm.md, topic 6) and record which in core's `*undefined*`.

| Form | Meaning | Reference |
|---|---|---|
| `(undefined w)` | any w-bit value ("the result is undefined") | 0, sets 1 |
| `(undefined-behavior)` | undefined behaviour ("behavior is undefined") | 0, sets 2 |
| `(spv-either x y)` | either value | x |
| `(spv-ulp w tenths x)` | within tenths/10 ULP of x | x |
| `(spv-inexact w x)` | precision inherited from other operations | x |

### The float environment

`:fenv` is `(:denorm D :nan N)`. Rounding is always to nearest even.

* `:denorm :any` is the Vulkan default: any denormal input or result may
  be flushed. `:flush` corresponds to `DenormFlushToZero` and `:preserve`
  to `DenormPreserve`.
* `:nan :fast` is the Vulkan default: an operation on or producing an
  infinity or NaN gives an undefined value, and the sign of zero is
  either. `:preserve` corresponds to `SignedZeroInfNanPreserve`.

Rounding is to nearest even (`:rne`). Exact operations (the primitive
itself) are `OpFAdd`, `OpFSub`, `OpFMul`, comparisons, conversions,
`FAbs`, `FMin`/`FMax`/`FClamp` and `NMin`/`NMax`/`NClamp` (GLSL's
definitions with the primitive's `<`, not IEEE minimum/maximum), `Floor`,
`Ceil`, `Trunc`, `RoundEven` (`fround-int`), and `Round` (either tie rule).
`OpFDiv` is within 2.5 ULP (x / 0 exact), `InverseSqrt` within 2 ULP:
`spv-ulp` around the primitive formula. `OpFRem`, `OpFMod`, `Fma`
(fused or not), `FMix`, `Fract` and `Sqrt` are inherited, and the
transcendental functions (`Exp2`, `Log2`, `Sin`, `Cos`, `Pow`) bounded by
[VKSPEC]: `spv-inexact` around the formula. A NaN result is the
primitives' default NaN (Vulkan leaves the payload open). The
transcendentals use `fexp2` `flog2` `fsin` `fcos` `fpow`, local helpers in
src/core/shade.lisp until float.lisp has IEEE 754-2019's recommended
operations.

## Encoder: `emit.lisp`

```lisp
(let ((m (make-spv-module)) (out (make-spv-words)))
  (spv-op m OpCapability 'Shader)
  (let* ((u32 (spv-op m OpTypeInt :new 32 0))
         (var (spv-op-in m :types OpVariable ptr :new 'StorageBuffer)))
    (spv-op m OpDecorate var 'Binding 0)               ; an enumerant and its parameter
    (spv-op m OpEntryPoint 'GLCompute main "main" gid)) ; a literal string
  (spv-finish m out #x00010300))                        ; -> the word count
```

`spv-op` encodes the instruction at expansion time from the grammar and
checks the number and kind of its operands. `'Name` is an enumerant, and
its parameters follow it. A literal string is turned into words.
`(:u64 x)` writes two words. `:new` allocates the result id and
`spv-op` returns it.

Each instruction goes to its section of the module layout: capabilities,
extensions, imports, memory model, entry points, execution modes, debug,
annotations, types/constants/globals, and code. Each section is a
fixed-size `(simple-array u32 (N))`, so instructions can be written in any
order. `spv-op-in` names the section explicitly. You must use it for
`OpVariable` and `OpUndef`. `spv-open` / `spv-put` / `spv-close` write an
instruction whose length is only known at run time. A full section sets
`spvm-overflow`, and `spv-finish` then returns 0.

## Tests (`tests/isa/spirv`)

| Test | What |
|---|---|
| `spirv_grammar` | opcodes, enumerants, aliases, operands |
| `spirv_sem` | sample values and canonical trees |
| `spirv_semall` | every componentwise semantics on many types and environments, with vector lanes checked against scalar instances |
| `spirv_module` | a compute module's words |
| `spirv_module_val` | the module ctil writes, compared byte for byte with `tests/golden/spirv_module_val.spv` (and ECL's under `XSPE_ECL_ORACLE`), then checked with `spirv-val --target-env vulkan1.1` |
| `spirv_gen_fresh` | `gen/` against a fresh `spvgen` run (`-DXSPE_REGEN=ON`) |

## TODO

* f16 components (an f16 to f32 rounding helper is needed) and
  `RoundingModeRTZ`.
* `OpDot`, matrix operations, `OpQuantizeToF16`, `OpSatConvert*`, the
  Kernel-only `OpIsFinite`/`OpOrdered`/..., packing, `Step`, and the other
  transcendentals.
* Image and control-flow semantics. The memory, atomic and barrier
  semantics are in `mem.lisp` (one invocation's view: the memory model
  between invocations, the scopes and the memory semantics are not
  described), and only for the packed layout of 32-bit scalars.
