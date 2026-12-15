# Transcoding as a solver problem (plan)

A plan, nothing of it built yet. Its principle is the user's: *ideally we
should not hand-write decoders and encoders; let the solver make them out of
thin air, if needed.*

## Index

* [Where it stands](#where-it-stands)
* [Formats as data](#formats-as-data)
* [Decoders derived](#decoders-derived)
* [Encoders as searches the solver writes](#encoders-as-searches-the-solver-writes)
* [If needed](#if-needed)
* [Transcoding: decode then encode, fused](#transcoding-decode-then-encode-fused)
* [What exists to build on](#what-exists-to-build-on)
* [What is missing](#what-is-missing)
* [The first format: BC1](#the-first-format-bc1)

## Where it stands

Every texture codec of the kit is written by hand three times. Core's Lisp
decoders (src/core/codec/bc.lisp, codec/astc.lisp, codec/etc.lisp, texfmt.lisp) are the meaning. Then
there is a hand-written SPIR-V kernel (src/present/texdec.lisp), and a grv
graph that runs core's decoders as calls (src/present/texdecg.lisp, through
sxgrv.lisp's codec frames). The Vulkan and i915 paths are checked texel by
texel against core (present_texdecgpu.out, i915_grvtd). There is no encoder.

## Formats as data

A format becomes a declaration, not a program. That covers its block size,
its fields (bit ranges, possibly split, in the order the format reads them),
the arithmetic that turns fields into texels, and the tables. The
declarations follow the Khronos Data Format Specification 1.3.1 ([KHDF13]).
Its chapters on S3TC (BC1-3), RGTC (BC4-5), BPTC (BC6H, BC7), ASTC and the
shared exponent formats are already the kit's citation for core's codecs. Its
basic data format descriptor (channels, sample positions, bit offsets and
lengths, the transfer function) covers the uncompressed formats outright. For
block formats, the descriptor gives the samples, and the spec's prose gives
the per-block decode. The declaration language captures that decode as
equations over the fields: BC1's palette (c2 = (2 c0 + c1) / 3, rounded as the
spec says, or the 3-colour mode when c0 <= c1), BC4's 6- and 8-value ramps,
BPTC's modes as a table of (partition bits, endpoint precisions, p-bits,
index precisions).

Core's hand-written Lisp codecs then change role: they stop being the
implementation and become the oracles that the derived ones are proved or
tested against.

## Decoders derived

A decoder is a function from (block words, texel x, y) to a texel. Deriving
it from the declaration means expanding the equations into grv nodes:
fields become shifts and masks (fusions already price `and (shr ...)` on each
host), table lookups become selects or constant pools, and modes become γ
regions or selects. The result is a grv program, so every back end (i915
today, SPIR-V by grvspv.lisp, AVX2 by grvx64.lisp) gets the decoder with no
per-host code. Its acceptance test is the oracle's: equality with core's
codec on every texel. For BC1-5 this is proved by SAT: a block is 64 or 128
bits and a texel position 4 bits, the same size of question grvrules.lisp
already answers for its fusions. For BC7, BC6H and ASTC, SAT is impractical
(the partition tables, BISE), so the test is the present one: random and
structured blocks, texel by texel, on the guest and the device.

## Encoders as searches the solver writes

An encoder has no single answer: many blocks decode close to a set of texels.
It is a search: minimise an error over the format's parameter space (endpoints,
mode, partition, indices). The solver's part is to write that search from the
same declaration. That means enumerating the discrete choices (modes,
partitions, p-bits), solving the continuous ones in closed form where one
exists (least-squares endpoints for a fixed index assignment, the classic
cluster fit), and then rounding and refining. Each step is a grv
program built from the declaration. The objective is a cost model the user
picks per build (PSNR, or a perceptual one).
ucas-style synthesis supplies the inner pieces where a closed form is missing
(an index's nearest-ramp-entry test as integer arithmetic, a quantiser).
Correctness of an encoder is one property, proved: decode(encode(x)) is a
valid block of the format (well-formed, decodable by the derived decoder).
Its quality is measured, not proved.

## If needed

Nothing is generated that a build does not use. A build's kit names the
formats its machines meet (the guest's texture formats, the host's sampled
formats) and the pairs that must be converted (the source format not
sampled by the host, a target it is). Only those decoders, encoders and
transcoders are derived, at build time, like the per-host plans files
(cmake/grvi915.lisp). A build that never meets ASTC carries no ASTC code;
one whose GPU samples BC7 natively carries no BC7 decoder.

## Transcoding: decode then encode, fused

A transcoder is encode ∘ decode, written as one grv program. The decode
graph's texels feed the encode search directly, so grv's fusion and the
host's cost model decide what is materialised: the decoded texels in
registers, in scratch, or nowhere when the two structures line up. Direct
mappings are where the structures are shared. BC1 to BC7 mode 6 keeps
endpoints and re-quantises indices. BC4 is BC3's alpha block. A BC1 block is
a single-partition line, which ASTC holds as one endpoint pair. ASTC's
partitions name BC7's partition candidates. These rewrites come out of the
equations, not out of hand-written special cases: decode(encode(x)) with x
already a decoded block of a format sharing the structure simplifies, and the
e-graph finds the cheaper form.

ScarletNX's branch astc-bc7-direct (~/ScarletNX, read only: its
docs/layers/gpu/astc.md "Findings and what is left", commit 9714908f9) is the
reference design and its measurements set the cost model's terms. Going
straight from ASTC blocks to BC7 with no RGBA8 between is kept for memory,
not speed (the decode was 1% of the time). Invocations run at the pace of
the slowest, so the encoder is split into passes (easy blocks apart from
hard ones, work lists, indirect dispatches: 392 to 94 ms on a GT 1030).
Shared memory costs occupancy, so an ASTC block is decoded again by each
BC7 block over it. Hints from the source block's partitions cut the search
(94 to 67 ms for 0.14 dB). The solver prices the fused program, the split
into passes and the re-decode against materialising with the same cost
model, so these become decisions the build makes per host, not code.

## What exists to build on

* src/isel/prove.lisp: SAT equivalence of bit-vector programs (the fusions'
  and rules' proofs), with float primitives as free functions checked by
  running them.
* The e-graph (ctil's rules and fusion search) and grv's hash-consed RVSDG
  with γ/θ regions, its DEFGRV-RULE rewrites proved at build time, and
  per-host plans and fusions priced by each host's cost model.
* grv's float kinds, exact on gen 9 (docs/float.md, "Gen 9"), so encoders'
  least-squares steps can run on the GPU with known results.
* ucas-style synthesis (~/ucas: gates/find/fit, the GT 1030 model) for
  integer sequences that a closed form does not give.
* Core's codecs as oracles, and the texel-by-texel harnesses
  (tests/present/texdecgpu.lisp, tests/isa/i915/grvtdk.lisp).

## What is missing

* The description language: fields, equations, tables and modes as data,
  with a reader that checks a declaration against [KHDF13]'s examples.
* Decoder synthesis: declaration to grv graph, and the proof (BC1-5) or test
  (the rest) against core.
* The encoder search generator: discrete enumeration, closed-form fits,
  refinement, and the passes split by the cost model.
* A cost model for encoder quality (the metric) beside the existing
  instruction costs.
* Build-time selection of the needed pairs ("if needed").

## The first format: BC1

BC1 is the smallest complete case: 64-bit blocks, two RGB565 endpoints, 2-bit
indices, and two modes chosen by c0 > c1.

* **Decoder.** Declare BC1's fields and palette equations, derive the grv
  decoder, and *prove* it equal to `core::bc1-texel` for every block and
  every texel position by SAT (64 + 4 input bits; the palette's divisions by
  3 are the only non-trivial arithmetic, which prove.lisp already
  bit-blasts). It is accepted when the proof holds and i915_grvtd's and
  present_texdecgpu's BC1 lines stay 0-diff with the derived decoder in
  place of the call to core's.
* **Encoder.** Generate the search (endpoints by principal axis then
  least squares, indices by nearest palette entry, both modes tried). It is
  accepted when decode(encode(x)) is proved to be a well-formed BC1 block
  whose decode is the decoder's (SAT on one block), and when its PSNR on
  the kit's texture corpus is no worse than a reference encoder's (a
  documented threshold). Quality is measured; only well-formedness is
  proved.
* **Transcoder.** BC1 to BC7 (mode 6) as one fused program, compared with the
  decode-then-encode pair on the same blocks: the same output bytes, and its
  price under the GT 1030 and UHD 630 cost models.
