# isagen

The generators of the committed gen files, in Lisp. Each generator is one file here: it reads a specification,
a manual or a project's tables, and writes one file of `src/` on its standard output. `ctil --eval` runs it as
full Common Lisp. ECL loads the same files as the oracle, and both must write the same bytes.

The gen files stay in git. A build reads them and never runs isagen. A generator that reads only the repository
(`costmean.lisp`) has its test in each build. The others read another project's files: only `-DXSPE_REGEN=ON`
gets those inputs (`cmake/deps.cmake`, pinned in `cpmfile.json`) and makes their targets and tests, or a cache
variable names a checkout (`XSPE_SCARLETNX_DIR`).

| File | What it is |
| --- | --- |
| `core/package.lisp`, `core/text.lisp` | The package, the settings, files, lines, tokens, C's integers, the output |
| `isagen.cmake` | `xspe_isagen(NAME SOURCE file OUT committed-file [TARGET group] SETTINGS name=value... [PDFTEXT name=manual.pdf...])`: the target `NAME-regen`, a group target of one generator's files, and the test `NAME_regen` (`NAME_regen_ecl` with the ECL oracle). A `PDFTEXT` is a manual as `pdftotext -layout` gives it |
| `run.cmake` | One run: the manuals' texts, ctil or ECL, then the compare with the committed file |
| `sources.cmake` | Each generator, its settings and the file it writes |
| `core/scan.lisp` | A cursor over a text: spaces, an expected character, a key, C's integers in place |
| `wasm.lisp` | WebAssembly Core 3.0 SpecTec binary and text grammars and the threads table to `src/isa/wasm/gen/opcodes.lisp` |
| `dex.lisp` | dexlib2 Opcode.java and the Android DEX 039 format diagrams to `src/isa/dex/gen/opcodes.lisp` |
| `rv64.lisp` | riscv-opcodes to `src/isa/rv64/gen/opcodes.lisp` |
| `vfpu.lisp` | PPSSPP's VFPU coefficients to `src/isa/mips/gen/vfputab.lisp` |
| `gbsm83.lisp` | gbdev's `Opcodes.json` to `src/isa/gbsm83/gen/opcodes.lisp` |
| `v810.lisp` | MAME's BSD-3-Clause `v810dasm.cpp` and `v810.cpp` to `src/isa/v810/gen/opcodes.lisp` |
| `gcdsp.lisp` | Duddie's GameCube DSP manual (LaTeX) to `src/isa/gcdsp/gen/opcodes.lisp` |
| `saturn.lisp` | HP's Saturn assembler manual `SASM.DOC` (chapters 6 and 9) to `src/isa/saturn/gen/opcodes.lisp` |
| `r700.lisp` | AMD's R700 ISA guide (PDF text) to `src/isa/r700/gen/enc.lisp` |
| `voodoo.lisp` | 3dfx's SST-1 and Voodoo2 specifications (PDF text) to `src/isa/voodoo/gen/` (`model`) |
| `spirv.lisp` | SPIRV-Headers' grammars to `src/isa/spirv/gen/` (`part`: kinds, insts, glsl450) |
| `vk.lisp` | The Vulkan registry to `src/isa/vk/gen/` (`part`: enums, types, structs, cmds, dynstate, formats) |
| `vklimits.cmake` | Vulkan-Profiles' minimum requirements to `src/isa/vk/gen/limits.lisp` (in CMake, not yet in Lisp) |
| `dx12.lisp` | DirectX-Headers to `src/isa/dx12/gen/` (`part`: enums, types, structs, cmds, formats, limits) |
| `hexagon.lisp` | QEMU's `target/hexagon` to `src/isa/hexagon/gen/` (`part`: insns, hvx, tables), with a C preprocessor |
| `hppa.lisp` | QEMU's `target/hppa/insns.decode` to `src/isa/hppa/gen/opcodes.lisp` |
| `loongarch.lisp` | QEMU's `target/loongarch/insns.decode` and `tcg/insn_trans` to `src/isa/loongarch/gen/opcodes.lisp` |
| `microblaze.lisp` | QEMU's `target/microblaze/insns.decode` to `src/isa/microblaze/gen/opcodes.lisp` |
| `rx.lisp` | QEMU's `target/rx/insns.decode` to `src/isa/rx/gen/opcodes.lisp` |
| `tricore.lisp` | QEMU's `target/tricore` (`tricore-opcodes.h`, `csfr.h.inc`) to `src/isa/tricore/gen/` (`part`: opcodes, csfr) |
| `opusgen.lisp` | RFC 6716's Appendix A source to `src/lib/opus/gen/` (`part`: silk, celt) |
| `costmean.lisp` | The committed GPU cost models to `src/isa/spirv/cost/generic/<name>.lisp`, their mean |
| `svcgen.lisp` | ScarletNX's `hos.svc` to `src/os/horizon/gen/svc.lisp` (with Eden's register allocation) |
| `psp.lisp` | pspsdk's `pspkerror.h` to `src/sys/psp/gen/sce.lisp` |
| The binutils generators | GNU binutils' opcode tables to each ISA's `gen/` (`targets`: each model's features): the list below |
| `mx.lisp` | NVIDIA's open-gpu-doc class headers and nvgpu's GMMU header to `src/isa/sm53/gen/` (`part`, `model`) |
| `nvsass.lisp` | DocumentSASS SIDL instruction tables (`sm_*_instructions.txt`) to `${CMAKE_BINARY_DIR}/gen/nvsass/sidl-sm*.lisp` at build time when `-DXSPE_DOCUMENTSASS_DIR=<dir>` is set (nothing committed) |
| `nvsass_cost.lisp` | DocumentSASS scheduling cost models (`sm_*_latencies.txt`) to `${CMAKE_BINARY_DIR}/gen/nvsass/cost-sm*.lisp` at build time when `-DXSPE_DOCUMENTSASS_DIR=<dir>` is set (nothing committed) |
| `mme2.lisp` | Mesa's description of the Turing macro unit to `src/isa/nvmme/gen/mme2-enc.lisp` |
| `adreno.lisp`, `mali.lisp`, `i915.lisp` | Mesa's freedreno, panfrost and Intel XML and tables to each ISA's `gen/` (`part`), each with its own XML reader |
| `agx.lisp` | The Asahi Mesa fork's XML to `src/isa/agx/gen/` (`part`: isa, cmds) |
| `vnidgen.lisp` | ScarletNX's Vita `.hook` specifications to `src/sys/vita/gen/nid.lisp`, each argument placed by AAPCS32 |
| `xkgen.lisp` | nxdk's `xboxkrnl.exe.def` to `src/sys/xbox/kernel/gen/exports.lisp` |
| `p3fngen.lisp` | RPCS3's module registrations and LV2 system call table (facts only) to `src/sys/ps3/gen/funcs.lisp` |
| `onidgen.lisp` | AnyPS5's library headers and KytyPS5's `LIB_FUNC` tables (facts only) to `src/os/orbis/gen/nids.lisp` |
| `agcdefs.lisp` | KytyPS5's `agcRegisterDefaults.inc` and Mesa's `gfx103.json` to `src/sys/ps5/hle/agcregs.lisp` |
| `t210gen.lisp` | The Tegra X1 TRM's register chapters (`XSPE_T210_TRM`, a PDF) to `src/dev/soc/tegra/gen/xusb.lisp` |
| `ctrfont.lisp` | Azahar's shared font header to the bytes of the 3DS's shared font RomFS, at build time (`cmake/ctr.cmake`) |

### The binutils generators

One a line, in alphabetical order (a new ISA adds its own line):

- `alpha.lisp`
- `arc.lisp`
- `avr.lisp`
- `bfin.lisp`
- `bpf.lisp` (also reads libpcap for classic BPF)
- `c6x.lisp`
- `cris.lisp`
- `csky.lisp`
- `epiphany.lisp`
- `ez80.lisp`
- `frv.lisp`
- `h8300.lisp`
- `ia64.lisp`
- `lm32.lisp`
- `m32r.lisp`
- `m68k.lisp`
- `mips.lisp`
- `mn10300.lisp`
- `msp430.lisp`
- `nds32.lisp`
- `nios2.lisp`
- `ns32k.lisp`
- `or1k.lisp`
- `pdp11.lisp`
- `ppc.lisp`
- `s390.lisp`
- `score.lisp`
- `sh.lisp`
- `sparc.lisp`
- `tile.lisp`
- `vax.lisp`

## Build-time files

Some generators write files that a build makes and never commits. They read the descriptions in `src/`, not an
input from outside.

| File | What it is |
| --- | --- |
| `mfmt.lisp` | The media formats' C parsers, `mfmt.h`, from `src/lib/mediafmt` (docs/media.md) |
| `mfx.lisp` | The i915 MFX back end's tables, `mfxcmd.h`, from `src/isa/i915` |
| `keypad.lisp` | The keyboard as a pad, `hidkeypad.h`, from `src/lib/hidkeys.lisp` (committed, `lib_hidkeypad` compares it) |
| `set1.lisp` | The PC's set-1 scan codes, `hidset1.h`, from `src/lib/hidpc.lisp` (committed, `lib_hidset1` compares it) |
| `mfxgen.cmake` | `xspe_mfxgen(DIR TARGET)`: the commands that make both headers |
| `buildgen.cmake` | One run of a build-time generator by `ctil --eval` |

## A generator

A generator reads its settings with `(need-setting "name")` (`--set name=value` for ctil). `xspe_isagen` writes
them to `<build>/isagen/sets/NAME.txt`, and `run.cmake` gives them to ctil in a response file and to ECL in a
file that it loads, because a value can be longer than one argument may be (a tree's file list). It
writes with `emit` and `emit-line`, and it refuses an input that it does not understand with `die`. The output
depends only on the input, so that a rerun gives identical bytes.

## Moving a generator here

Port one generator at a time, from `tools/<x>gen`. Its file here must write the committed gen file byte for byte,
from the same pinned input. Only the header line that names the generator changes. The same commit deletes the
old tool. Put a parser that two generators need (XML, JSON, CSV, PDF text, C headers, Sail) in `core/`.
