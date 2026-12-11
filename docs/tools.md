<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Tools

## Index

* [The transpilers](#the-transpilers)
* [Generators: an ISA from its specification](#generators-an-isa-from-its-specification)
* [Generators: a system's tables from another project](#generators-a-systems-tables-from-another-project)
* [Costs and measurements](#costs-and-measurements)
* [Fonts and codec tables](#fonts-and-codec-tables)
* [Around a run](#around-a-run)
* [The checks of the tree](#the-checks-of-the-tree)
* [The projects beside xspe](#the-projects-beside-xspe)

Every folder of `tools/`, what it makes, what it reads and where its
document is. A tool with no page of its own is described in the comment
at the top of its main source file, which gives its command line. A
generator's output is committed under its area's `gen/`; a build reads the
committed file, and only `-DXSPE_REGEN=ON` fetches the pinned source
(`cpmfile.json`) and runs the generator again, with a `_regen` test that
holds the committed file to it ([tests.md](tests.md)). The check of the
documentation holds this page to the folders of `tools/`
([tests.md](tests.md), "The documentation's check").

## The transpilers

| Tool | What it does | Document |
|---|---|---|
| `tools/ctil` | The Clisp TranspILer, C99: the reader, the evaluator that runs the build-time Lisp (macros, `src/isel`'s searches and proofs, its SAT solver), the lowering of the static subset to C99, and the resolutes (`resolute/`), the C that implements the host interfaces of a platform | [ctil.md](ctil.md), [lisp.md](lisp.md) |
| `tools/xcc` | C source to the C bitcode of `src/isa/cbc`, so that a test builds its program with no toolchain for the guest; built with `-DXSPE_BUILD_XCC=ON` | [tools/xcc/README.md](../tools/xcc/README.md), [src/isa/cbc/README.md](../src/isa/cbc/README.md) |
| `tools/cbcaot` | an image `xcc --native --exe` made, ahead of time: every block through the recompiler's cbc pair (`src/rec/aot.lisp`) into an ELF object, which links with its runtime (`libcbcaot_rt.a`) into a binary of its own; built with `-DXSPE_BUILD_XCC=ON`, on x86-64 with the unix resolute | [tools/xcc/README.md](../tools/xcc/README.md#ahead-of-time) |

## Generators: an ISA from its specification

Each reads a specification, a manual or a machine-readable table whose
licence allows it, and writes Lisp forms the ISA's own macros read
([isa.md](isa.md), "Generating from a specification";
[processors.md](processors.md) lists the sources not read yet).

| Tool | Reads | Writes | Document |
|---|---|---|---|
| `tools/t210gen` | the Tegra X1 TRM as `pdftotext -layout` gives it (not in git) | a block's reset values and writable bits from its register chapters: `src/dev/tegra/gen/xusb.lisp` (`xusb`: 22.16.7-22.16.15) | [src/dev/tegra/xusb.lisp](../src/dev/tegra/xusb.lisp) |
| `tools/sdmgen` | the Intel SDM, Volume 2, as `pdftotext -layout` gives it, with the overrides of `sdm/` and `sdm32/` | `src/isa/x86/gen` (64-bit mode), `src/isa/i386/gen` (`--mode 32`); each row it does not read goes to `unread.lisp` with why | [src/isa/x86/README.md](../src/isa/x86/README.md), [src/isa/i386/README.md](../src/isa/i386/README.md), [norm.md](norm.md) |
| `tools/sailscaf` | the Sail of an ISA (ScarletNX's for A64 and the Switch's GPUs, sail-arm's for AArch32) and a decode file | the encodings (`gen/enc.lisp`) and the stubs a person writes the semantics from (`gen/stubs.lisp`, not loaded) of `src/isa/a64`, `a32`, `sm53` and `sm86` | [a64-from-sail.md](a64-from-sail.md), [a32-from-sail.md](a32-from-sail.md) |
| `tools/rvgen` | riscv-opcodes | `src/isa/rv64/gen` | [isa.md](isa.md), [src/isa/rv64/README.md](../src/isa/rv64/README.md) |
| `tools/mipsgen` | GNU binutils' `opcodes/mips-opc.c` | `src/isa/mips/gen/opcodes.lisp` | [src/isa/mips/README.md](../src/isa/mips/README.md) |
| `tools/vfpugen` | PPSSPP's fitted tables of the VFPU's functions | `src/isa/mips/gen/vfputab.lisp` | [src/isa/mips/README.md](../src/isa/mips/README.md) |
| `tools/ppcgen` | GNU binutils' `opcodes/ppc-opc.c`: the Gekko's paired singles | `src/isa/ppc/gen/ps.lisp` | [src/isa/ppc/README.md](../src/isa/ppc/README.md) |
| `tools/m68kgen` | GNU binutils' `opcodes/m68k-opc.c` | `src/isa/m68k/gen` | [src/isa/m68k/README.md](../src/isa/m68k/README.md) |
| `tools/shgen` | GNU binutils' `opcodes/sh-opc.h` | `src/isa/sh/gen` | [src/isa/sh/README.md](../src/isa/sh/README.md) |
| `tools/pdp11gen` | GNU binutils' `opcodes/pdp11-opc.c` | `src/isa/pdp11/gen` | [src/isa/pdp11/README.md](../src/isa/pdp11/README.md) |
| `tools/vaxgen` | GNU binutils' `include/opcode/vax.h` | `src/isa/vax/gen` | [src/isa/vax/README.md](../src/isa/vax/README.md) |
| `tools/alphagen` | GNU binutils' `opcodes/alpha-opc.c` | `src/isa/alpha/gen` | [src/isa/alpha/README.md](../src/isa/alpha/README.md) |
| `tools/ia64gen` | GNU binutils' `opcodes/ia64-opc-*.c` and `bfd/cpu-ia64-opc.c` | `src/isa/ia64/gen` | [src/isa/ia64/README.md](../src/isa/ia64/README.md) |
| `tools/hexgen` | QEMU's `target/hexagon` (`imported/*.def`, `*.idef`, `tag_rev_info.c.inc`, `attribs_def.h.inc`) | `src/isa/hexagon/gen` | [src/isa/hexagon/README.md](../src/isa/hexagon/README.md) |
| `tools/gbsm83gen` | gbdev's gb-opcodes (`Opcodes.json`) | `src/isa/gbsm83/gen` | [src/isa/gbsm83/README.md](../src/isa/gbsm83/README.md) |
| `tools/gcdspgen` | the LaTeX source of the GameCube DSP's user's manual, for its facts | `src/isa/gcdsp/gen` | [src/isa/gcdsp/README.md](../src/isa/gcdsp/README.md) |
| `tools/spvgen` | SPIRV-Headers' JSON grammar | `src/isa/spirv/gen` | [src/isa/spirv/README.md](../src/isa/spirv/README.md) |
| `tools/vkgen` | the Vulkan registry, `vk.xml` | `src/isa/vk/gen` | [src/isa/vk/README.md](../src/isa/vk/README.md), [texfmt.md](texfmt.md) |
| `tools/dx12gen` | Microsoft's DirectX-Headers IDLs | `src/isa/dx12/gen` | [src/isa/dx12/README.md](../src/isa/dx12/README.md) |
| `tools/mtlgen` | Apple's Metal framework headers | `src/isa/mtl/gen` | [src/isa/mtl/README.md](../src/isa/mtl/README.md) |
| `tools/gcngen` | AMD's ISA reference guides, as `pdftotext -layout` gives them, and the machine-readable RDNA specification | `src/isa/gcn/gen`, `src/isa/rdna/gen` | [src/isa/gcn/README.md](../src/isa/gcn/README.md), [src/isa/rdna/README.md](../src/isa/rdna/README.md) |
| `tools/r7gen` | AMD's R700-family ISA guide | `src/isa/r700/gen` | [src/isa/r700/README.md](../src/isa/r700/README.md) |
| `tools/adrenogen` | Mesa's freedreno XML: the register database and the shader ISA ir3 | `src/isa/adreno/gen` | [src/isa/adreno/README.md](../src/isa/adreno/README.md) |
| `tools/i915gen` | Mesa's genxml and its EU encodings (`src/intel/genxml`, `src/intel/compiler/gen`) | `src/isa/i915/gen` | [src/isa/i915/README.md](../src/isa/i915/README.md) |
| `tools/maligen` | Mesa's panfrost genxml and Arm's Valhall ISA XML (`src/panfrost/genxml`, `src/panfrost/compiler/kraid`) | `src/isa/mali/gen` | [src/isa/mali/README.md](../src/isa/mali/README.md) |
| `tools/mxgen` | NVIDIA's open-gpu-doc class headers | `src/isa/sm53/gen` (the class methods, the formats, the GMMU, the compute launch descriptor) | [src/isa/sm53/README.md](../src/isa/sm53/README.md) |
| `tools/mme2gen` | Mesa's description of the Turing macro unit | `src/isa/mme2/gen` | [src/isa/mme2/README.md](../src/isa/mme2/README.md) |
| `tools/vdgen` | 3dfx's specifications of the Voodoo Graphics and the Voodoo2 | `src/isa/voodoo/gen` | [src/isa/voodoo/README.md](../src/isa/voodoo/README.md) |
| `tools/xmlr` | | the small XML reader the generators share; not a program | |

## Generators: a system's tables from another project

A table made from another project's sources is committed as the ISAs'
generated files are ([design.md](design.md), "Tables of another
project").

| Tool | Reads | Writes | Document |
|---|---|---|---|
| `tools/svcgen` | ScarletNX's `hos.svc` | the Switch's SVCs, `src/sys/horizon/gen/svc.lisp` | [src/sys/horizon/kernel/README.md](../src/sys/horizon/kernel/README.md) |
| `tools/ipclist` | the Lisp files of src/sys/horizon (no Lisp run) | Horizon's IPC interfaces and commands as JSON, or their raw sizes (`--sizes`, the test `horizon_ipclist`) | [src/sys/horizon/ipc/README.md](../src/sys/horizon/ipc/README.md) |
| `tools/vnidgen` | the `.hook` specifications of ScarletNX's Vita driver | the Vita's functions by NID, `src/sys/vita/gen/nid.lisp` | [src/sys/vita/README.md](../src/sys/vita/README.md) |
| `tools/pspgen` | pspsdk's `pspkerror.h`, for its facts | the PSP's kernel error codes, `src/sys/psp/gen/sce.lisp` | [refs.md](refs.md) |
| `tools/xkgen` | nxdk's `xboxkrnl.exe.def` | the Xbox kernel's exports by ordinal, `src/sys/xbox/kernel/gen/exports.lisp` | [src/sys/xbox/README.md](../src/sys/xbox/README.md) |
| `tools/agcdefs` | KytyPS5's `agcRegisterDefaults.inc` (its values, as data) and Mesa's `gfx103.json` (the registers' names by address) | libSceAgc's register-default tables, `src/sys/ps5/hle/agcregs.lisp` | [refs.md](refs.md) ([KYTYPS5], [MESAREGS]); its usage in `tools/agcdefs/agcdefs.py` |
| `tools/onidgen` | AnyPS5's `core/libs/prx` headers and KytyPS5's `LIB_NAME`/`LIB_FUNC` tables (names, NIDs, library names only) | the Orbis libraries' functions by NID, `src/sys/orbis/gen/nids.lisp` (no build loads it: the universe the HLE is counted against) | [refs.md](refs.md) ([ANYPS5], [KYTYPS5]); `cmake/orbis.cmake` |
| `tools/p3fngen` | RPCS3's module registrations and LV2 system call table (names and numbers only) | the PS3's PRX functions by module and LV2's named system calls, `src/sys/ps3/gen/funcs.lisp` (no build loads it: the universe the HLE is counted against) | [refs.md](refs.md) ([RPCS3]); `cmake/ps3.cmake` |
| `tools/winspec` | Wine's `.spec` files | Windows DLL export stubs, one Lisp file a DLL under `src/sys/win32/dll` | `cmake/win32.cmake`; `tools/winspec/winspec.py` |
| `tools/xgdkgen` | Blackwall's console DLL export headers (one-time import, not pinned) | `src/sys/xsx/gen/exports.lisp` | [refs.md](refs.md); `tools/xgdkgen/xgdkgen.py` |
| `tools/hidgen` | `src/lib/hidkeys.lisp` and `src/lib/hidpc.lisp` (through `ctil --eval`) | committed C lookup tables for the HID back ends (`hidkeypad.h`, `hidset1.h`) | [hid.md](hid.md) |
| `tools/mediagen` | `src/lib/mediafmt` and `src/isa/i915` (through `ctil --eval` at build time) | build-time C parsers (`mfmt.h`) and i915 MFX command tables (`mfxcmd.h`), never committed | [media.md](media.md) |

## Costs and measurements

| Tool | What it does | Document |
|---|---|---|
| `tools/costgen` | ucas's cost models as xspe's Lisp cost tables: the x86-64 microarchitectures (compiled together with ucas's `src/x86data.c`) into `src/isa/x86/cost`, the GPU models into `src/isa/spirv/cost`, the generic models into `src/core/cost` | [cost.md](cost.md) |
| `tools/costmean` | derives the generic GPU cost model of each API family from the committed GPU cost models under `src/isa/spirv/cost` (`--check` verifies them) | [cost.md](cost.md), [build-models.md](build-models.md) |
| `tools/vkcost` | the GPU and CPU price of Vulkan commands on one machine, measured on the card, for the Vulkan rows of a GPU cost model; a standalone program, nothing of xspe linked in; the runs kept are under `tools/vkcost/results` | [tools/vkcost/README.md](../tools/vkcost/README.md), [tools/vkcost/results/README.md](../tools/vkcost/results/README.md), [cost.md](cost.md) |
| `tools/placecal` | measures, on the machine it runs on, the constants by which `src/rec/place.lisp` chooses the CPU or the GPU for an SPU program: the CPU's units for a GPU unit, a dispatch's fixed cost, a local store window's round trip | [rec.md](rec.md), "Where a program runs" |

## Fonts and codec tables

| Tool | What it does | Document |
|---|---|---|
| `tools/plfont` | the stand-ins of Horizon's shared fonts as a C file of byte arrays, made at build time from the font files the configure step finds, which never go into git (`cmake/plfont.cmake`) | [run.md](run.md), "The Switch's shared fonts" |
| `tools/ctrfont` | the 3DS's shared font stand-in as a file, from the pinned package the configure step fetches (`cmake/ctr.cmake`) | [design.md](design.md), "Dependencies"; [refs.md](refs.md) |
| `tools/opusgen` | the Opus decoder's tables, `src/lib/opus/gen`, read from the source of RFC 6716's Appendix A | [src/lib/opus/README.md](../src/lib/opus/README.md) |

## Around a run

| Tool | What it does | Document |
|---|---|---|
| `tools/android` | `apk.sh`: packages a non-rooted Android `NativeActivity` kit library (`lib<kit>.so`) into a signed APK with `aapt2` and `apksigner` | [android.md](android.md), "App" |
| `tools/dist` | `dist.sh` and its CMake/make helpers: packages release archives of the `xmb` GUI (`tools/gui`) together with `xcc` and the source tree for each platform | `tools/dist/dist.sh`, [tools/gui/README.md](../tools/gui/README.md) |
| `tools/dosload` | `XSPE.COM`, the loader that runs a 32-bit xspe program on MS-DOS (a build with `XSPE_PLATFORM=dos`), and the scripts that run and time one on an emulated PC | [tools/dosload/README.md](../tools/dosload/README.md), [run.md](run.md), "MS-DOS" |
| `tools/wlprobe` | configure-time probe of the running Wayland compositor and dma-buf devices (`XSPE_WINDOW_MODEL=native`), printing `:needs` facts for `wayland_raw` | [window.md](window.md), [build-models.md](build-models.md) |
| `tools/x11probe` | configure-time probe of the target X server (`XSPE_WINDOW_MODEL=native`), writing `x11facts.h` for the X11 window back ends | [window.md](window.md), [build-models.md](build-models.md) |
| `tools/emummc` | a synthetic emuMMC for the Switch's `lle` mode, from a folder of a firmware's files and a keys file | [run.md](run.md), "A synthetic emuMMC" |
| `tools/acpi` | `acpidis`, `acpiasm` and `acpichk`: ACPI tables printed as ASL or as their Lisp form, made from that form or from ASL (as `iasl -oa` makes them), and checked (checksums, lengths, pointers); a machine's table set and its loader script | [tools/acpi/README.md](../tools/acpi/README.md), [src/lib/acpi/README.md](../src/lib/acpi/README.md) |
| `tools/fdt` | `xdtc`, `xfdtdump`, `xfdtget` and `xfdtput`: devicetree source and blobs compiled, decompiled, dumped, read and written as dtc 1.7.1's tools do, lowered from `src/lib/fdt`; built with `-DXSPE_BUILD_FDT=ON`, on unix | [tools/fdt/README.md](../tools/fdt/README.md) |
| `tools/gui` | the kit builder: a window (plain X11 in Motif's style, or the VGA on MS-DOS) or a command line that runs the tree's own CMake files with a reader of its own and builds `kit.<console>.<model>.<mode>` with the system's `cc`, no CMake; its tabs also show a console's parts and board, its Lisp files, and the host code a kit makes of guest assembly (Compiler Explorer) | [tools/gui/README.md](../tools/gui/README.md) |
| `tools/x86use` | `unread-forms-used.py BINARY` names each x86 form an x86-64 program's code uses that `src/isa/x86` leaves unread, from its disassembly (objdump's, in Intel syntax): the form, how often, its first address and why it is unread, so that the forms a guest program needs next are known before it runs; its test beside it | [unread-forms-used.py](../tools/x86use/unread-forms-used.py) |

## The checks of the tree

| Tool | What it does | Document |
|---|---|---|
| `tools/ci` | `check-docs.py` holds the documentation to the checkout (`--docs-only` for links, indexes, front page, processors and tools); `check-sys.py` enforces keeping host GPU/CPU backend specifics out of `src/sys/`; `todo-sync.py` cross-checks `docs/todo.md`, `docs/todo/*.md` and `docs/todo/archive.md` links against GitHub or Forgejo (`git.scarletnx.dev`) issues, wired into `.github/workflows/ci-sync.yml` (fast PR/push check); `suite-set.py` chooses the tests a change needs in continuous integration; `affected-tests.py` names the tests of a configured tree that a commit range reaches; each has its own test beside it | [tests.md](tests.md), "The documentation's check", "The sys/ boundary check", "Continuous integration" and "The tests a change reaches"; [todo.md](todo.md) |

## The projects beside xspe

xspe uses three projects of the same organisation. Each has its own
repository and its own documents; this is what xspe takes from each and
where xspe's side of it is written.

| Project | What it is | What xspe takes from it | xspe's side |
|---|---|---|---|
| ucas (`scarletnx/ucas`) | a computer algebra system for programmers, with cost models of CPUs and GPUs that it measures | the cost models of the host ISAs, through `tools/costgen`; the preprocessor and the parser of `tools/xcc` | [cost.md](cost.md), [tools/xcc/README.md](../tools/xcc/README.md), [refs.md](refs.md) |
| Amberlith (`scarletnx/amberlith`) | a test suite for consoles and their emulators, one engine built for each machine, whose every case works out the answer it expects | one pinned release, run on each machine that has a build of it, its report compared with a golden file | [tests.md](tests.md), "Discs: Amberlith"; [processors.md](processors.md), "What Amberlith already runs on" |
| ScarletNX (`scarletnx/ScarletNX`) | a static recompiler for the Switch with a translation layer of its system | its Sail of A64 and of the Switch's GPUs (`tools/sailscaf`), and its tables of the Switch's SVCs, IPC interfaces and hooks, and of the Vita's functions | [a64-from-sail.md](a64-from-sail.md), [a32-from-sail.md](a32-from-sail.md), [design.md](design.md), "Tables of another project" |
