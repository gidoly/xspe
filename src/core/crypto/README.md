# src/core/crypto - cryptographic primitives and modes

Shared cryptographic tables, hashes, ciphers, and message authentication codes
used across guest ISAs, devices, loaders, and HLE services.

Two packages share this folder with zero symbol churn:

- **`CORE` (`XSPE_CORE`, loaded via `src/core/crypto/files.cmake`):** the
  FIPS-197 AES tables shared by both guest ISAs (`src/isa/x86/aes.lisp`,
  `src/isa/a64/crypto.lisp`, `src/isa/a32/crypto.lisp`) and `LIB`.
- **`LIB` (`XSPE_LIB`, loaded via `src/lib/files.cmake`):** guest-memory
  ciphers, MACs, and hashes (in the static subset of
  [docs/lisp.md](../../../docs/lisp.md)), plus compile-time SHA-1 for NID
  generation. Loaded from [src/lib](../../lib/README.md) in the exact load
  order after `src/lib/media.lisp` so `LIB` and its guest-memory primitives
  are already defined.

| File | Package | Contents |
|---|---|---|
| `aes.lisp` | `CORE` | AES ([FIPS197]) S-boxes (`*aes-sbox*`, `*aes-inv-sbox*`) and GF(2^8) multiplication tables (`*aes-mul2*`, `*aes-mul3*`, `*aes-mul9*`, `*aes-mul11*`, `*aes-mul13*`, `*aes-mul14*`) |
| `crc.lisp` | `CORE` | Carryless multiply (`clmul`), reflected CRC-32 (`crc32-le`), and what is made of a polynomial at compile time: the constants to fold by, the eight tables |
| `crcplan.lisp` | `CORE` | Arch-neutral semantic discovery of CLMUL and CRC-32 `DEFINSN`s and their prices (`crc-tiles`), for `gcmplan.lisp` |
| `gcmplan.lisp` | `CORE` | Arch-neutral stitched AES-GCM planner pairing AES round and CLMUL `DEFINSN`s via `portcost` and `uarch` (`aes-gcm-plan`, `aes-gcm-stitched-kernel`) |
| `plan.lisp` | `CORE` | Arch-neutral AES round-tile discovery and counter-mode loop planner (`aes-round-tiles`, `aes-counter-plan`) |
| `shastep.lisp` | `CORE` | the steps of SHA-256 and SHA-1 (`define-step`: four rounds, four schedule words, four big-endian words), each a function of words; the build finds the host's instructions for them (`src/core/step.lisp`, below) |
| `crcstep.lisp` | `CORE` | the steps of the CRCs and of GHASH: a CRC of eight bytes, the carry-less products of two pairs of words |
| `sha1.lisp` | `LIB` | SHA-1 (FIPS 180-4) at compile time (`sha1-bytes`, `sha1-hex`) for NID derivation |
| `aes-modes.lisp` | `LIB` | AES-128/256 ECB, CBC, CTR, and XTS-AES-128 ([IEEE1619], little- and big-endian tweaks) in place over guest memory |
| `crc-modes.lisp` | `LIB` | CRC-32, CRC-32C, and GHASH (NIST SP 800-38D) in the steps of `crcstep.lisp`, by eight tables and by Shoup's 4-bit table where the host has no instruction |
| `aes-gcm.lisp` | `LIB` | Stitched single-pass AES-128/256-GCM (NIST SP 800-38D) with AAD, arbitrary IV, constant-time tag verification, and software fallback |
| `mac.lisp` | `LIB` | runtime SHA-1 (`sha1-start`, `sha1-guest`, `sha1-finish`), HMAC-SHA1 ([RFC2104]), and AES-128-CMAC ([RFC4493]) over guest memory |
| `sha256.lisp` | `LIB` | runtime SHA-256 (FIPS 180-4): the compression of whole blocks (`sha256-init`, `sha256-blocks`) and whole-message hashing (`sha256-message`) |
| `sha1blocks.lisp` | `LIB` | runtime SHA-1: the compression of whole blocks (`sha1-init`, `sha1-blocks`) and whole-message hashing (`sha1-message`) |

## A kernel is one text

`sha256.lisp`, `sha1blocks.lisp` and `crc-modes.lisp` hold one text a kernel (`define-kernel`), for
every host. What a host may have an instruction for is a step with a name (`define-step`, in `shastep.lisp`,
`crcstep.lisp`): a function of words, written as the standard writes it, and one step in terms of another
where the hosts cut the work differently. The build host asks each step of its ISA's `DEFINSN`s, by what they do alone
(`src/core/stepplan.lisp`). What it finds, for x86 and for A64, stands in `tests/golden/core_steps.out`: SHA256RNDS2 and
SHA256MSG1 there, SHA256H with SHA256H2 and SHA256SU0 here. A step that no instruction does is its text, whose own steps
are asked in turn, so a new host needs no file here. No file names an instruction for a step.

A build for the CPU that it is made on takes what this CPU has. Every other one (for a level, `XSPE_CPU_MODEL=x86-64-v2`,
as the downloads are; for no CPU, `dynamic`; an Android kit made without its phone's features) has each kernel up to three
times and asks once, when it is first called: with all steps that can be asked for (`NAME/HOST`), with those that every CPU
of the build has (`NAME/FLOOR`), and its text (`NAME/TEXT`). It goes by features, never by a cost model's prices:
`core_steps` lists what the kernels run in some kits. The prices say only how much of one step goes side by side, below.
The text is also what runs where the C compiler cannot take an instruction (`tools/xcc`). `(NAME/WAY)` says which of the
three a call runs, for a caller that has a faster way than the text (`crc32c-kernel`).

**Side by side.** A step says 128 bits, and a kernel that does the same step on many blocks writes them as one call with more
words, `(clmul-low x0 x1 x2 x3 ... k0 k1 k2 k3 ...)`: the build does two or four of them in one 256-bit or 512-bit instruction
where the host has one that does per 128 bits what the narrow one does (`step-twin`, by samples; `:wide` in the plan), and
one after the other where it has not. How many streams a kernel keeps is a number of the host as well: `(with-step-side
(side STEP) FORM)` is the value of FORM with SIDE the number of STEPs that the host has under way at once, from its cost
model's latency and throughput times its widest vector (`step-side`; a host without prices has four). FORM makes the text for
that number, so a wider CPU gets no text of its own and no CPU's name stands in one. A loop that holds such words is a
`(loop do ... (when done (return)))`, and combines them by steps (`words-xor`), so that the C compiler keeps them in one
vector. `with-step-words` reads as wide in such a kernel, and 128 bits at once in one without `with-step-side`: SHA would
cut each wide read in four again.

To put another kernel in this form:

1. Write its text with plain words and `define-kernel`, first without any step: that is what a host without instructions
   runs, and what the test compares with.
2. Give a name to each part that some host does at once (`define-step`): the words that lie side by side in one register
   stand in one list, `(define-step name (32 (a b c d) (e f g h)) ...)`, and the body is a pure function of them. A list
   that begins with a number has words of that width, `(8 x0 ... x15)`; a width that no lane has says how large the words
   are, `(5 y0 ... y15)`. A step whose words all stand alone may be an instruction on general registers too. `(if-step
   name form other)` is for work that goes another way with the instruction, of one step or of a list of them: SHA-1's
   rounds take E by itself or summed, a CRC folds or reads tables. It stands in a step's or a kernel's text, never in a
   macro's template, where a Lisp may hide it.
3. Add the file with the steps to `XSPE_STEPS` (`src/files.cmake`), and look at what the build found:
   `<build>/gen/stepspl.lisp`, or `core_steps`, which prints it for x86 and A64 both, with planted faults.
4. Add the kernel to `core_steps` and to `lower_lib_steps`, with published vectors and random lengths and addresses.

What it does not do yet ([#4662](https://github.com/scarletnx/xspe/issues/4662)): A64 has no prices here; a kit built with `tools/xcc` runs the text; a kit for a level has one floor,
not a tier for each CPU above it; a plan is held to samples, not proved.

Tests: `lib_cipher` and `lower_lib_cipher` (`tests/lib/cipher.lisp`),
`hle_nid` (SHA-1), and `dev_tegra_se` (Tegra SE AES/SHA-256).
