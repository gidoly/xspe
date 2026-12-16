# Floating point: the IEEE primitives

## Index

* [Values and formats](#values-and-formats)
* [The primitives](#the-primitives)
  * [NaN results](#nan-results)
  * [Non-IEEE arithmetic](#non-ieee-arithmetic)
  * [DEC's formats](#decs-formats)
* [The reference implementation](#the-reference-implementation)
* [Lowering (ctil)](#lowering-ctil)
* [Exact cases for instruction selection](#exact-cases-for-instruction-selection)
* [Elementary functions](#elementary-functions)
* [The float model (grv)](#the-float-model-grv)
  * [x86-64 unsafe bounds (src/isel/grvx64.lisp)](#x86-64-unsafe-bounds-srciselgrvx64lisp)
  * [Gen 9 (src/isel/grvi915.lisp)](#gen-9-srciselgrvi915lisp)
* [Tests](#tests)
* [The ISAs](#the-isas)
* [Changes to the shared contract](#changes-to-the-shared-contract)

Every float semantics of the kit, whatever the ISA (x86 SSE/AVX, the
PowerPC FPU and VMX, the SPU, SPIR-V, the RSX programs and
`src/core/shade.lisp`, the R5900 FPU, VU0 macro and VU micro, and any later
one), is written with **one set of primitives**, `src/core/float.lisp`
(package `CORE`). Each primitive is an IEEE 754-2019 operation [IEEE754],
exactly. What an ISA does differently is written as an explicit rule around
the primitive in the ISA's own file, so that matching two ISAs (isel, the
prover) compares their rules, and the primitive means the same everywhere.

## Values and formats

* Operands and results are **bit patterns** (unsigned integers), never CL
  floats: a float register holds bits everywhere in the kit. An operand
  must fit its format's width (wrap a wider register first: `(wrap 32 x)`).
* `fmt` is a constant keyword: `:f16` (binary16), `:bf16` (bfloat16), `:f32`
  (binary32), `:f64` (binary64), and the 680x0's extended format
  `:ext68k` with `:ext68k/24` and `:ext68k/53`, and the x87's double
  extended format `:ext80` with `:ext80/p24` and `:ext80/p53` (below).
* A format is an encoding and a rounding (`*float-formats*`,
  `*float-format-rules*`). The encoding: the exponent and fraction widths,
  and whether the integer bit is stored. The rounding: the precision and
  the exponent range of a result. An interchange format rounds to its own.
  `:ext68k` (M68000PM 1.6.2) is 80 bits: sign, a 15-bit exponent, a stored
  integer bit and 63 fraction bits. Its exponent 0 is 2^-16383, not
  2^-16382: the integer bit may be 1 there, and a denormal is
  0.f * 2^-16383. An infinity's integer bit is 0. An unnormal operand (a
  stored integer bit of 0 above exponent 0) is read as its value; results
  are canonical. `:ext68k/24` and `:ext68k/53` have the same encoding, but
  round to binary32's or binary64's precision and exponent range (the
  680x0's rounding precision; Motorola's M68040 FPSP denormalizes at those
  thresholds). `:ext68k/sgl` rounds to single precision in the extended
  exponent range (FSGLMUL, FSGLDIV); `:ext68k/p53` to 53 bits there (a
  format whose values the extended format holds exactly). The VAX computes its formats with the DEC kit instead (below,
  "DEC's formats"). The Alpha's VAX G and D arithmetic also
  computes in `:ext68k/p53`, and its F arithmetic in `:ext68k/sgl`
  (`src/isa/alpha/vax.lisp`). `ffma` has no extended form: its exact product needs 2p
  bits.
  `:ext80` (the x87's, [SDM]) has the same 80 bits, but IEEE's exponents:
  exponent 0 is 2^-16382, as exponent 1, and holds the denormals (integer
  bit 0); a pseudo-denormal (exponent 0, integer bit 1) reads as its value;
  an infinity's integer bit is 1. `:ext80/p24` and `:ext80/p53` round to 24
  and 53 bits in the extended exponent range, as the x87's precision
  control does. The unnormals and pseudo-NaNs, which the x87 refuses as
  operands, are the ISA's rule (`src/isa/x86/x87.lisp`).
  `:ext144` is `:ext80`'s layout with a 128-bit significand (a sign, the
  15-bit exponent, a stored integer bit, 127 fraction bits): 144 bits, so
  its values and their exact intermediates are of ctil's 256-bit class. It
  is no ISA's register: an ISA computes in it what its manual gives only an
  accuracy for, then rounds once to its own format (below, "Elementary
  functions"). Every primitive but `ffma` takes it.
* `rm`, the rounding mode, is a keyword or an expression of the state giving
  its code:

  | Keyword | Code | Rounding |
  |---|---|---|
  | `:rne` | 0 | to nearest, ties to even (roundTiesToEven) |
  | `:rna` | 1 | to nearest, ties away from zero (roundTiesToAway) |
  | `:rtz` | 2 | toward zero |
  | `:rup` | 3 | toward +infinity |
  | `:rdn` | 4 | toward -infinity |

  An ISA maps its own encoding to the code explicitly (MXCSR.RC, FPSCR.RN,
  FCSR...). A constant mode is resolved when the primitive expands.

* On GPU hosts without hardware directed rounding (SPIR-V's `OpFAdd`/
  `OpFMul` and DXIL's scalar float ops), directed rounding (`:rdn`, `:rup`,
  `:rtz`) stays exact in the default `:exact` float model (`fdir-sum32` for
  single-precision `fadd`, or no plan for `fmul`, `fdiv`, `ffma`, and
  `fsub` outside exact identities). Only when the unsafe float model is
  active (`XSPE_FLOAT_MODEL=unsafe`, `*GRV-FLOAT-MODEL*` `:unsafe`) under
  the `:any-nan` policy does `FLOAT-RELAX` (`src/isel/host-gpu.lisp`) relax
  directed rounding on `fadd`, `fsub`, `fmul`, `fdiv`, and `ffma` to `:rne`.
  Every relaxed plan is marked visibly: `GPU-ROUNDING-RELAXED-P` identifies
  the lowered `:rne` substitution, `PROVE-WRITES` / `PROVE-REPORT` record
  `:assume :unsafe-rm->rne` alongside the proof status (matching `:assume`
  on finite-only proofs), and `spvxl`/`dxilxl` count relaxed instructions in
  their `RELAXED` counter.

## The primitives

| Form | Meaning |
|---|---|
| `(fadd fmt rm a b)`, `fsub`, `fmul`, `fdiv` | the correctly rounded result |
| `(fsqrt fmt rm a)` | the square root |
| `(ffma fmt rm a b c)` | `a*b+c` with one rounding (fusedMultiplyAdd) |
| `(ffma-scale fmt rm a b c n)` | `(a*b+c)*2^n` with one rounding: the exact sum scaled, then rounded (Hexagon's `sffma :scale`) |
| `(frem fmt a b)` | the IEEE remainder `a - n*b`, `n` the integer nearest `a/b`, ties to even (exact) |
| `(fround-int fmt rm a)` | roundToIntegral in `rm` (exact result) |
| `(fmin fmt a b)`, `(fmax fmt a b)` | IEEE 754-2019 minimum/maximum: a NaN if either operand is one, -0 < +0 |
| `(fminnum fmt a b)`, `(fmaxnum fmt a b)` | IEEE 754-2008 minNum/maxNum [IEEE754R08]: a quiet NaN gives the other operand, a signaling NaN a NaN; -0 < +0 |
| `(fcvt to-fmt from-fmt rm a)` | format conversion |
| `(fcvt-to-int fmt rm a lo hi)` | the integer `a` rounds to in `rm`, saturated to `[lo, hi]` (constants, \|lo\|, \|hi\| < 2^126); 0 for a NaN |
| `(int-to-f fmt rm i)` | the integer `i` (any width up to 128 bits, signed as its type) in `fmt` |
| `(feq fmt a b)`, `(flt fmt a b)`, `(fle fmt a b)`, `(funord fmt a b)` | the quiet comparisons: 1 or 0 |
| `(fcmp-signals fmt pred a b)` | 1 if the signaling form of `pred` (`:eq :lt :le :unord`) raises invalid on `a`, `b`: when either is a NaN |
| `(fneg fmt a)`, `(fabs fmt a)`, `(fcopysign fmt a b)` | sign-bit operations: exact, no exceptions, NaNs included |
| `(fnan-p fmt a)`, `(fsnan-p fmt a)`, `(finf-p fmt a)`, `(fzero-p fmt a)`, `(fsubnormal-p fmt a)` | classification: `t` or `nil` |
| `(fsign fmt a)` | the sign bit, 0 or 1 |
| `(fquiet fmt a)` | the NaN `a` with its quiet bit set (payload kept) |
| `(fdefault-nan fmt)` | the kit's canonical quiet NaN: sign 0, the quiet bit only |
| `(fdaz fmt a)`, `(fftz fmt r)` | non-IEEE: a subnormal input read as a zero of its sign (denormals are zero), a subnormal result written as one (flush to zero) |
| `(fround-parts fmt rm sign exp sig)` | the exact value `(-1)^sign * sig * 2^exp` rounded to `fmt`: what an ISA computes exactly its own way (a scale, a decimal conversion) rounds as the primitives do |
| `(fsig fmt a)`, `(funit-exp fmt a)` | a finite `a` is `(-1)^sign * (fsig fmt a) * 2^(funit-exp fmt a)` |
| `(fcanon fmt a)` | `a`, exact, with its integer bit set where the exponent allows (an unnormal normalized); `a` in the other formats |
| `(finfinity fmt sign)` | the infinity of the sign |
| `(fflags op args...)` | the IEEE exceptions `op` raises on `args`, its own argument list, as a mask: invalid 1, divide-by-zero 2, overflow 4, underflow 8, inexact 16 (`+fflag-invalid+` ... `+fflag-inexact+`) |

`fflags` takes the primitive's own arguments: `(fflags fadd :f64 rm a b)`,
`(fflags frem :f64 a b)`, `(fflags fcvt :f32 :f64 rm a)`,
`(fflags fcvt-to-int :f64 rm a lo hi)`. A trailing `:tiny :after` (the
default) or `:tiny :before` says when underflow detects tininess (IEEE
754-2019, 7.5: x86 after rounding, PowerPC before). Underflow is raised for
a tiny and inexact result (the default, non-trapping, handling). Which
primitives raise what:

* invalid: a signaling NaN operand (every arithmetic primitive, the
  conversions, the quiet comparisons, the minimum and maximum), and the
  invalid operations (inf - inf, 0 * inf, 0/0, inf/inf, the square root of a
  negative number, `frem` of an infinity or by zero, `fcvt-to-int` of a NaN,
  an infinity or a value that rounds outside `[lo, hi]`);
* divide-by-zero: `fdiv` of a finite nonzero number by zero;
* overflow and underflow: the rounded operations;
* inexact: a rounded result that differs from the exact one;
  `fround-int`'s flags are roundToIntegralExact's (inexact when the value
  changed); `fcvt-to-int` out of range raises invalid only.

`ffma` of infinity times zero plus a quiet NaN does not raise invalid (IEEE
754-2019, 7.2 c, leaves it to the implementation; x86 does not).

### NaN results

A primitive whose IEEE result is a NaN returns `(fdefault-nan fmt)`. What an
ISA really returns for NaN operands (x86: the first source quieted; PowerPC:
frA, frB, frC in order; the SPU and the EE have no NaNs at all) is written
by the ISA around the primitive:

```lisp
(if (or (fnan-p :f64 a) (fnan-p :f64 b)) (x86-nan-result :f64 a b) (fadd :f64 rm a b))
```

### Non-IEEE arithmetic

Flush to zero (`fdaz`, `fftz`), clamping (the EE's and the VUs' +-MAX instead
of infinities, the SPU's single precision without infinities or NaNs),
truncation instead of rounding, estimates (fres, frsqrte, the VU tables) are
explicit rules around the primitives or functions of the ISA, never a private
soft float. Arithmetic that cannot be written as primitive + rule (the R5900
adder's one-ulp difference, its multiplier) stays its own exact function,
said so in its file with its reference.

### DEC's formats

DEC's F, D, G and H floating formats (the VAX, the PDP-11's FP11, the
Alpha's VAX formats) are not IEEE: no infinities, NaNs or denormals, a
hidden bit for 0.1f, a dirty zero, a reserved operand, a word-swapped
layout. They are one kit of their own, `src/core/decflt.lisp`, beside
the primitives, not a private soft float in each ISA: it describes the
formats (`:dec-f :dec-d :dec-g :dec-h`: layout, zeros, reserved operand,
exponent range, rounding `:round` or `:chop`) and computes `with-dec-arith`
(:add :sub :mul :div) and `with-dec-convert` exactly on integers, rounded
once by `dec-result`, which gives a status (`+dec-ok+`, `+dec-overflow+`,
`+dec-underflow+`). H's 113-bit significands multiply in 64-bit limbs.
Each ISA states its own rules around it: the VAX's reserved operand
fault, its overflow and underflow faults or traps (`src/isa/vax/fpu.lisp`).

## The reference implementation

The primitives are macros. Each expands, its format and constant rounding
mode resolved, to a call of an exact reference function on integers
(`ieee-add`, `ieee-mul`, `ieee-fma`, ... in `float.lisp`), parametrised by
the format as one integer (`float-desc`: the widths, the integer bit, the
rounding precision and range), a constant that ctil specialises and folds. An operand is unpacked to (sign,
exponent, significand), the exact result is formed (or one with a sticky bit
below enough guard bits: the aligned sum keeps at most 128 bits, the
quotient p+7 bits, the root p+3), and `ieee-round` rounds it in any mode,
with subnormals, overflow to infinity or to the largest finite value, and
the flags with either tininess rule. The algorithms are those of the
PowerPC soft float this replaces (`src/isa/ppc/sfp.lisp`), generalised to
every format. ECL and `ctil --eval` run the reference, so they agree by
construction.

The reference functions come in two families (`defieee`): each as
written, for the formats of at most 128 bits, and its wide twin
(`ieee-add/w` ...), for `:ext144`, whose values and exact intermediates
(the aligned sum at most 256 bits, the quotient and the root a bit at a
time) are of ctil's 256-bit class. A primitive calls the family of its
format. A function ctil keeps generic, past its constant specialisations,
would otherwise give every format the 256-bit class of the one wide
format: so the C of a narrow format is the same as before `:ext144` (the
f32 and f64 program of `lower_fltdiff`, byte for byte but the line numbers
of its checks).

## Lowering (ctil)

ctil recognizes the primitives by name (CORE's macros) before they expand
(`tools/btil/src/lower.c`, `lw_ieee`). With a constant `:rne` and `:f32` or
`:f64`, `fadd` `fsub` `fmul` `fdiv` `fsqrt` `ffma` (C's `fmaf`/`fma`),
`fcvt` between f32 and f64 (f32 to f64 in any mode: it is exact), `int-to-f`
of an integer of at most 64 bits, and the quiet comparisons lower to the
inline functions of `ctilrt.h`: the C operation on the bits (`memcpy`), a
NaN result replaced by the default NaN. That is exact because the generated
C runs in the default rounding mode and is compiled without contraction:
`#pragma STDC FP_CONTRACT OFF` in `ctilrt.h` (clang), `-ffp-contract=off` on
every compile of generated C (the build's `add_compile_options`, and each
test script's own command line), and `FLT_EVAL_METHOD` 0 checked at compile
time. The x87 (a 32-bit x86 compiler without SSE2 math) and the 68881's
FPU (an m68k compiler with `__HAVE_68881__`; `CTIL_XPREC` for both) keep
results at another precision and range until a store. There, `ctilrt.h`
sets the precision control (the 68881's FPCR rounding precision) to 53
bits, stores each result at its type
(`rf32`, `rf64`; a single's second rounding is innocuous [FIGUEROA95]), and
makes a double product, quotient or fused multiply-add again in integers
where its result is tiny (two roundings at 53 bits and then at the
subnormal's width can differ) or, for `ffma`, always (the libm's `fma` is
not exact there). The CL float arithmetic of a description lowers through
the same functions (`rf32`, `rf64`, `dmul`, `ddiv`). Tests: `lower_x87`
and the `_i486` programs (tests/CMakeLists.txt).

`fadd` `fsub` `fmul` `ffma` `fdiv` `fsqrt` on `:f32` and `:f64`, and `fcvt`
from `:f64` to `:f32`, in the
other modes (a constant `:rtz`, `:rup` or `:rdn`, or a mode read from the
state), and their `fflags` in those modes and `:rne`, lower to `ctilrt.h`'s
`fdir` helpers, with the reference as the fallback the helper takes at run
time:

* the host's round to nearest even result `s` and the sign of the exact
  error `x - s` from an error-free transform: Fast2Sum for a sum, the fused
  multiply-add `fma(a, b, -s)` for a product, the remainders `a - s*b` and
  `a - s*s` (floats, so `fma` gives them exactly) for a quotient and a square
  root, and Boldo and Muller's ErrFma for a fused multiply-add
  [BoldoMuller11], which splits `x - s` into a sum whose inner part is exact;
  for a double as a single, the cast `s` and `x - s` itself, a double exactly
  (`s` is within half a unit of a single of `x`, and both are multiples of
  `x`'s unit in the last place);
* `s` moved one unit in the last place toward `x` where the mode rounds `x`
  to that neighbour: when `x > s` in `:rup`, `x < s` in `:rdn`, `|x| < |s|`
  in `:rtz`; and an exact zero sum made -0 in `:rdn` unless both operands
  are +0;
* the flags from the same parts: invalid from the operands of a NaN result,
  divide-by-zero for a finite nonzero number by zero, inexact from a nonzero
  error;
* the reference where the helper cannot be sure: a result at the largest
  finite value or past it (a directed mode may round past it), a product, a
  quotient or a root's operand under 2^(emin + p) (an error may fall below the
  subnormals, the result may be tiny; a tiny sum is exact and needs no bound),
  a quotient whose remainder may not be a float (a subnormal divisor, or the
  exponents of quotient and divisor summing under emin + p - 1), and for
  `ffma` a result under 2^(emin + p), a product or addend above
  2^(emax - 1), or ErrFma's intermediate sums under its Theorem 2's bounds;
  for the conversion a single at the smallest normal or under it.
  Inside those
  bounds nothing overflows or is tiny, so the flags do not depend on when
  tininess is detected; `:rna` and mode codes above 4 always take the
  reference.

The mode as a value is read once, at run time, by the helper. Everything else
(`:rna`, f16/bf16, the other `fflags`, `frem`, `fcvt-to-int`, ...) lowers
from the reference. No `fesetround` is
used: the reference is exact and keeps the generated code free of global float
state.

## Exact cases for instruction selection

`src/isel/fexact.lisp` holds the float identities a cover may use where IEEE
754 says a rounding cannot happen (docs/meta.md, "Floats: derivation": an
exact case is proved by the IEEE argument written with it, and checked on
samples). `double-facts` reads a binary64 bit pattern built of a sign, an
exponent and a fraction (the SPU's `spu-wide`, a macro for that) as its
trailing zero fraction bits and its exponent range:

* `fexact-product`: a product whose significands fit 53 bits together and
  whose exponents keep it normal and finite is exact, so `(fmul :f64 rm a b)`
  is `(fmul :f64 :rne a b)` in every mode (two widened singles: 24 bits each,
  exponents 896 to 1151);
* `fexact-sum`: away from overflow, `(fadd :f64 rm a b)` in `:rtz` or `:rup`
  is the nearest-even sum moved one unit toward the exact sum by the sign of
  TwoSum's error (P2's `fdir` rule as an expression of the core primitives,
  all in `:rne`); `:rdn` is left out for the -0 of x + -x.
* a fused multiply-add whose product is exact (`fexact-product`) is the sum
  of that product, rounded once: `(ffma :f64 rm a b c)` is
  `(fadd :f64 rm (fmul :f64 :rne a b) c)`;
* `fdir-sum32`: a sum of two singles in `:rtz`, `:rup` or `:rdn`, on their
  bits, from the nearest-even sum `s`: a NaN, or an infinite `s` from an
  infinite operand, is `s`; an overflow is the largest finite value or
  `s` by the mode; else Fast2Sum (the larger magnitude first) gives the
  exact error `e = (a + b) - s`, and `s` moves one unit toward zero (or
  toward the mode's infinity) when `e` points that way; an exact zero in
  `:rdn` is -0 unless both operands are +0. The IEEE argument is in the
  header of the function. A SPIR-V module has only nearest-even
  addition, so this is SM53's FADD.RZ, .RM and .RP on the scalar float
  tiles (`float-alternatives`); the prover spells such a sum the same way
  under `*prove-fdir32*`;
* a difference is the sum of the negated subtrahend (IEEE 754 defines it so):
  `(fsub :f64 rm a b)` is `(fadd :f64 rm a (fneg :f64 b))`;
* the sign-bit spellings (`fbits-alternatives`): `fsign` is bit 63, `fzero-p`
  is the 63 magnitude bits all zero, and `flt` of two patterns not negative
  and finite (a `(wrap 63 d)` of a `d` whose facts show it finite, or such a
  constant) is the order of the integers they are.

One rule is of another kind: it spells what reads an operation, not the
operation.

* a reader of single precision (`fexact-single-read`): the quotient of two
  24-bit values rounded toward zero and the one rounded to nearest even
  differ as doubles (in the last bit, for half the operands), but a bit field
  from bit 29 up, the sign, a zero test and an order against a 24-bit value
  read them alike, of the quotient, its magnitude or its negation. With
  integer significands A and B below 2^24, a/b is a 24-bit value m/2^23 or
  more than 2^-47 from it (`|A' - m B| / (2^23 B)`, an integer over less
  than 2^47), and a rounding to 53 bits moves it by less than 2^-52: both
  roundings stay on the same side of every 24-bit value. The quotient must
  be normal and finite by its operands' exponents; a zero operand gives the
  same zero, infinity or NaN in every mode. The SPU's frest is such a
  quotient (1 over a widened single) read by its narrowing only, so its
  plan divides once, to nearest even, with no step toward zero. The bits
  agree down to bit 23 by the same count; the rule asks for no more than a
  single holds.

The facts carry through a sign operation (`fneg`, `fabs`: the same
magnitude) and an exact product (significands of 53-za and 53-zb bits make
one of at most 106-za-zb, so za+zb-53 trailing zeros; the biased exponent is
ea+eb-1023, one more with a carry), so a widened single's product is known
finite and its narrowing's comparisons read as integer ones.

`isel_fexact` checks each on sampled operands in every mode against the
reference primitives, and that each condition is needed (the same rules on
plain doubles, or with the step the other way, differ), and the product's
facts against the products themselves. For the reader's rule it shows each
reader on 1/x and x/y, the conditions (an order against a 53-bit value,
operands of 53 bits, a quotient past the largest finite value: each a
difference when spelled by hand), and its bound: the rule moved to bit 22
is caught by one pair of singles, built so that the quotient lies less than
half a unit under a 30-bit value.

## Elementary functions

`src/core/fwide.lisp` computes sine, cosine, tangent and cotangent of a
reduced operand, the angle of a point (atan2), 2^x - 1 and the base-2
logarithms (log2 x, log2(1 + x)) on `:ext144`, to about 2^-120: each a
series in Horner's form over the operand reduced to where its terms fall
fast, its coefficients (1/n!, 1/(2k+1)) rounded at expansion from their
integers, pi and ln 2 from their digits [MPFR]. The last operation of a
value is rounded to odd [BOLDO08], so the ISA's one rounding to 64 bits or
fewer, in any mode, is that of the exact value but where the exact value is
within about 2^-120 of a boundary; a tail far below the value (the sine of a
small operand is the operand less a little) keeps its sign when underflow
loses it. The x87's FSIN ... FYL2XP1 are their users
(`src/isa/x86/x87.lisp`); the reduction of the operand, the special
operands and the flags are the ISA's.

## The float model (grv)

One build switch for every back end of grv (`src/isel/grv.lisp`: i915's
EU, the x86-64 CPU's, SPIR-V's), `XSPE_FLOAT_MODEL` (CMake, default
`exact`; `src/isel/files.cmake` loads `src/isel/fmodel<model>.lisp` right
after isel's package, which sets `*GRV-FLOAT-MODEL*`, read when the kit is
built):

* **exact**: every float kind of grv is its core meaning, bit for bit. A
  host whose native form differs (gen 9's MATH unit) gets an exact
  sequence of its forms, or no plan; `fmad` (two roundings) and `ffma`
  (one) stay two kinds. Tests compare each node with GRV-FOLD.
* **unsafe**: the kinds marked `:approx-ok` (the IEEE functions that are
  not primitives: `fdiv fsqrt frcp frsq fex2 flg2 fsin fcos fpow`) take
  the host's fastest native form, with no exactness asked (gen 9's MATH
  as it is, or `src/isel/grvx64.lisp`'s vectorized minimax polynomials on
  x86-64). FP contraction is free: grv's rules of `:model :unsafe` make a
  product feeding a sum or a difference one `fmad`
  (`(fadd (fmul a b) c)`, either order; `fsub`'s negated operand a sign
  flip), and a kind of `:contract` (`fmad`, `ffma`) is planned as itself
  or as its sibling, whichever the host's cost model prices lower, with no
  regard for the rounding difference. Tests report the largest error in
  ULPs instead of comparing with GRV-FOLD.

The primitives (add, sub, mul, ffma, the comparisons, the conversions, min
and max, floor, trunc, fract, binary16) are exact in both models. The rules
of a model are not proved (they are no equalities: `grvrules.lisp` checks
their kinds only); the rules of every build are proved by SAT, a nested
pattern's too (the kinds' bodies put in). On scalar GPU hosts (`host-gpu.lisp`,
`spv.lisp`, `dxil.lisp`), directed float rounding (`RM`, `RP`, `RZ`) is also
kept exact under `:exact` and relaxed to `:rne` only under `:unsafe` + `:any-nan`,
marked visibly with `:assume :unsafe-rm->rne`.

### x86-64 unsafe bounds (src/isel/grvx64.lisp)

Under `:exact`, `grvx64` keeps exact IEEE semantics and leaves `fex2`,
`flg2`, `fsin`, `fcos`, and `fpow` as call-outs to `grv-fold`. Under
`:unsafe`, all five transcendentals expand inline as vectorized range
reduction plus minimax polynomials across every x86-64 CPU level
(`:xmm-sse` 4-lane SSE2 at `x86-64-v1` and `x86-64-v2`, `:ymm` 8-lane
AVX2+FMA at `x86-64-v3` and `x86-64-v4`). Both the plan metadata
(`gx-unsafe-ulp`, `gx-unsafe-abs`, `gx-write-unsafe-assume`) and
`grvx64-compile` (`*grvx64-assume-ops*`, `*grvx64-assume-ulp*`,
`grvx64-write-assume`) expose each op's bound per FMA availability with
`:assume`:

| Kind | `x86-64-v1` / `x86-64-v2` (SSE2, non-FMA) | `x86-64-v3` / `x86-64-v4` (AVX2 + FMA) | Domain & notes |
|---|---|---|---|
| `fex2` | <= 2 ULP (`:unsafe-fex2<=2ulp-sse2`) | <= 2 ULP (`:unsafe-fex2<=2ulp-avx2-fma`) | `[-150, 128]`; exact at `+Inf`, `-Inf -> +0`, `NaN` |
| `flg2` | <= 3 ULP (`:unsafe-flg2<=3ulp-sse2`) | <= 3 ULP (`:unsafe-flg2<=3ulp-avx2-fma`) | positive normals and subnormals; exact at `<= 0`, `+Inf`, `NaN` |
| `fsin` | <= 4 ULP on `[-100, 100]`, abs <= `2^-22` on `[100, 10000]` (`:unsafe-fsin<=4ulp+abs<=2^-22-sse2`) | <= 4 ULP on `[-100, 100]`, abs <= `2^-22` on `[100, 10000]` (`:unsafe-fsin<=4ulp+abs<=2^-22-avx2-fma`) | 4-term Cody-Waite `pi/2` reduction; `\|x\| >= 100000` clamped to `[-1, 1]` |
| `fcos` | <= 4 ULP on `[-100, 100]`, abs <= `2^-22` on `[100, 10000]` (`:unsafe-fcos<=4ulp+abs<=2^-22-sse2`) | <= 4 ULP on `[-100, 100]`, abs <= `2^-22` on `[100, 10000]` (`:unsafe-fcos<=4ulp+abs<=2^-22-avx2-fma`) | 4-term Cody-Waite `pi/2` reduction; `\|x\| >= 100000` clamped to `[-1, 1]` |
| `fpow` | <= 43 ULP (`:unsafe-fpow<=43ulp-sse2`) | <= 3 ULP (`:unsafe-fpow<=3ulp-avx2-fma`) | Fast2Sum `log2(\|a\|)`; FMA (`vfmsub213ps`) keeps the `b * log2_hi(\|a\|)` product residual that non-FMA SSE2 drops (<= 2 ULP on special pairs) |
| `frcp`, `frsq`, `fdiv` | hardware `RCPPS` / `RSQRTPS` (`\|rel\| <= 1.5 * 2^-12`) | hardware `VRCPPS` / `VRSQRTPS` (`\|rel\| <= 1.5 * 2^-12`) | `fsqrt` stays exact `SQRTPS` / `VSQRTPS` (`A * RSQRTPS(A)` is NaN at 0) |

### Gen 9 (src/isel/grvi915.lisp)

The EU's float forms ([KBLPRM7]) are eusem.lisp's forms, each body the
kit's primitive: add, mul, mad (fused), sel.l / sel.ge (minNum, maxNum),
rndd, rndz, cmp, the conversions (mov) of F, HF, D and UD. A form whose
body equals a kind's meaning (its canonical form, or SAT) is its plan; MATH's
forms are `:approx` (their bodies the meanings they approximate) and plan a
kind only under unsafe. What the EU does differently is made exact around
the forms:

* a NaN result: the EU propagates a NaN operand's payload (quieted) where
  the kit returns its default NaN, so every float result is followed by
  `cmp.nz` of itself and a predicated `mov` of 7FC00000h (binary16:
  7E00h), two instructions;
* denormals: a float kernel starts with `or cr0.0 C80h` (F and HF denormals
  kept, IEEE min/max: an sNaN operand gives a NaN as minNum's); float to
  integer stays RTZ (bit 12 clear), the kit's `f2i`/`f2u`;
* kinds of no single exact form are expanded when the graph is made
  (src/isel/grvexp.lisp, the kinds the plans file lists): `fmad` as
  `fmul` then `fadd`, `fne` as two ordered compares, `ffract`, `fquant16`,
  `fmin2`/`fmax2` (a compare and a blend), `fdiv` and `frcp` by integer
  long division (four `udiv` steps for 26 quotient bits and a sticky bit,
  rounding to nearest even, subnormal and overflowing results, the special
  operands), the unorm8 packings;
* `fsqrt`, `frsq` and the transcendentals have no plan in an exact build:
  a graph of them is refused (the core's `fex2 flg2 fsin fcos` are the
  host libm's, not correctly rounded, so no EU sequence equals them).

Tests: isel_grvexp (each expansion folded against GRV-FOLD on special and
random operands), i915_grvf (every float kind on the EU guest, lanes of
loaded and of uniform operands), the target i915_grvfdev (the same on the
device).

## Tests

* `core_float` (`tests/core/float.lisp`): each primitive on values IEEE
  754-2019 fixes, including what the host cannot check (ties away, tininess
  before rounding, binary16 and bfloat16, minimum/maximum, minNum/maxNum,
  saturating conversions, flush to zero).
* `core_fltdiff` and `lower_fltdiff`: `tests/core/fltdiff.c`, compiled with
  strict IEEE semantics (`-ffp-model=strict`, or GCC's `-frounding-math
  -fsignaling-nans`), writes random f32/f64 cases (zeros, infinities, quiet
  and signaling NaNs, subnormals, near overflow and underflow, exact ties)
  for every rounding mode the host has (`fesetround`), with the host's
  result and flags (tininess after rounding, as x86 detects it);
  `tests/core/fltdiff.lisp` checks each primitive and its `fflags`,
  evaluated (the reference) and lowered (native C in round to nearest even,
  the `fdir` helpers for `fadd` `fsub` `fmul` `ffma` `fdiv` `fsqrt` in the
  other modes, the reference for the rest).
* `lower_fltdir` (`tests/core/fltdir.lisp`): the `fdir` helpers against the
  reference functions, called in the same lowered program, on operands drawn
  where the helpers' choices change (subnormals, around 2^(emin + p), near
  overflow, cancellations, alignments and ties; for the conversion to single
  a single's value, a tie between two singles and the doubles next to it,
  around the smallest and the largest singles), every mode as a constant and
  as a value, results and flags with both tininess rules.

* `core_x80diff` and `lower_x80diff`: `tests/core/x80diff.c` (an x86
  host) runs random `:ext80` cases through the host's own x87 FPU, every
  exception masked, in four modes and three precisions (FCW.PC): add, sub,
  mul, div, sqrt (rounded to the precision), round to integer, the
  conversions to and from f64 and f32, and from a 64-bit integer. Results
  and flags (tininess after rounding) must be equal; a NaN result is
  checked to be a NaN.

* `core_x144diff` and `lower_x144diff`: `tests/core/x144diff.c` writes
  random `:ext144` cases with GNU MPFR [MPFR] (denormals, pseudo-denormals,
  unnormals, near overflow and underflow, cancellations, past 2^64), in four
  modes: add, sub, mul, div, sqrt, rem, round to integer, the conversion
  from `:ext80` and to `:ext80`, `:ext80/p53` and `:ext80/p24`, from a
  64-bit integer and to a 32-bit one, the comparison; checked evaluated and
  lowered (the 256-bit class).

* `core_fwidediff` and `lower_fwidediff`: `tests/core/fwidediff.c` writes
  random operands of each elementary function of `fwide.lisp` in its domain
  with MPFR's value rounded to 128 bits; the largest distance of each
  function's results from it, in units of the 128th bit, is printed (1 to
  4: well inside the 2^-120 of the bound, 128 units, which no case may pass).

* `core_extdiff` and `lower_extdiff`: `tests/core/extdiff.c`, built with
  GNU MPFR [MPFR] where it is installed, writes random `:ext68k` cases
  (denormals, exponent 0 with the integer bit 1, unnormals, near overflow
  and underflow, cancellations) in four modes and four rounding
  precisions: add, sub, mul, div, sqrt, rem, round to integer, the
  conversions from and to f64/f32 and integers, the comparison. MPFR rounds
  each once to the precision in the format's exponent range
  (`mpfr_check_range`, `mpfr_subnormalize`); tininess is after rounding.
  `tests/core/extdiff.lisp` checks results and `fflags`, evaluated and
  lowered.

## The ISAs

* **x86** (`src/isa/x86/fp.lisp`, generated bodies in `src/isa/x86/gen`):
  SSE/AVX/FMA arithmetic, square roots, minimum/maximum, the fused
  multiply-adds, the conversions (with x86's "integer indefinite" around
  `fcvt-to-int`), the comparisons (CMPPS's 32 predicates, (U)COMISD) and
  ROUNDSD are the primitives under MXCSR's rules written out (rounding
  control, DAZ, FTZ, x86's NaN choice and QNaN indefinite, the exception
  flags and #XM); `x86_fpdiff` checks 91 forms against the building
  machine's CPU on random operands and random MXCSR settings (results and
  MXCSR equal). AVX-512F's scalar forms with embedded rounding
  (`gen/avx512.lisp`, one per rounding) take the mode they name in
  MXCSR.RC's place and record no flag (SAE); `x86_fpdiff_evex` checks 132 of
  them so where the CPU has AVX-512F.
* **cbc** (`src/isa/cbc/float.lisp`), the C bitcode that `tools/xcc` lowers
  C to: binary32 and binary64 arithmetic, square root, comparisons and
  conversions are the primitives rounded to nearest, with no flags, and two
  rules of its own written once: a NaN result is x86's (the first NaN source
  quieted, else the default NaN with its sign set: `cbc-nan`), and a
  conversion to an integer saturates and gives 0 for a NaN. A host whose
  FPU differs keeps these bits with a fix-up in its own pair, never in the
  bitcode; `cbc_float` checks each instruction's bits.

## Changes to the shared contract

The contract the agents converting the ISAs started from
(`ieee-spec.md`, 2026-12-01) is kept, with these changes:

* `fcvt-to-int` takes the saturation bounds: `(fcvt-to-int fmt rm a lo hi)`
  instead of returning an unbounded integer or the keywords `:nan` / `:inf`
  (keywords and unbounded integers have no runtime representation in the
  static subset, docs/lisp.md). A NaN gives 0. An ISA with another rule
  tests `fnan-p` and the range itself: x86's "integer indefinite" is
  `(fcvt-to-int f rm a (- min 1) (+ max 1))` and a test of the bounds, or
  `fflags`' invalid bit with the true bounds.
* `fflags` takes the primitive's own argument list after `op` (so `frem`,
  the comparisons and the minimum/maximum, which have no `rm`, have none
  there), and its tininess option is spelled `:tiny :before` / `:tiny
  :after` (default after).
* Added: `fminnum`, `fmaxnum` as names of their own (the contract named
  them in the `fmin` row), `:bf16`, the flag constants, `*float-formats*`,
  `*rounding-modes*`.
* The classification predicates (`-p`) return `t`/`nil`; `fsign` and the
  comparisons return 0/1.
