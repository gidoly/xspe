# Design

## Index

* [Decisions](#decisions)
* [Guests, hosts and machines](#guests-hosts-and-machines)
* [Build switches](#build-switches)
* [Guest addresses on a 32-bit host](#guest-addresses-on-a-32-bit-host)
  * [The PS3 on a 32-bit host](#the-ps3-on-a-32-bit-host)
* [Layout](#layout)

xspe is a kit for emulators ([why.md](why.md) says what it is for, and
[machines.md](machines.md) lists its machines). An emulator is not written
in C. It is written as a **machine behaviour
description** in Common Lisp: for the PS3, the Cell PPU and SPUs, the MFC,
the RSX, LV2, the HLE firmware libraries and their hooks, the instruction
match logic, and all observable behaviour. **ctil**, a transpiler written in
C99 that runs only at build time, lowers that description statically to
efficient C99. The emulator binary contains no Lisp runtime.

```
src/**/*.lisp --ctil (C99, build time)--> build/gen/*.c --cc--> emulator
                      |                       ^
                      +-- resolutes ----------+   tools/ctil/resolute/<name>
```

For a CPU guest, that static analysis goes further than lowering: from the
guest's and the host's descriptions, ctil and `src/isel` **generate a
recompiler** from the guest ISA to the host ISA, with translation rules
synthesised and proved at build time and an RVSDG per guest region at run
time. The build never looks at a game; the generated recompiler analyses
executables when they load. See [meta.md](meta.md).

## Decisions

| Topic | Decision |
|---|---|
| Dialect | A strict subset of ANSI Common Lisp. Every file also loads in a real CL (ECL), the reference implementation, which the tests consult only on request (`XSPE_ECL_ORACLE`, [tests.md](tests.md)). |
| Compile time | ctil has its own evaluator. Macros, `eval-when` and helper functions run at transpile time with full Lisp. |
| Run time | Static Lisp only: fixed-width integers, floats, structs, typed arrays. No conses, no GC, no tagged values. |
| Emission | C99. |
| AOT | One generic emulator. At first launch its recompiler translates guest code into an on-disk cache of host code. |
| Host helpers | x86-64 and SPIR-V are modelled extensively in Lisp, with encodings and semantics in the same vocabulary as the guest ISAs. ctil uses them to find the most efficient guest-to-host translation by itself, without hand-written selectors, and proves each translation by SAT. See [isel.md](isel.md) and [meta.md](meta.md). On the PS3, PPU (PowerPC) code goes to x86-64; SPU code goes to SPIR-V. |
| x86-64 source | Scraped from the Intel SDM (Vol. 2) and transliterated to Lisp at build time. The generated Lisp is committed. |
| Costs | One cost model per host ISA, chosen at build time (`XSPE_COST_CPU`, `XSPE_COST_GPU`; `auto`: the building CPU's and GPU's, else the generic models, the median of what ucas measured), generated from ucas and committed. See [cost.md](cost.md). |
| GPU | RSX through Vulkan. SPU programs also become SPIR-V compute work. |
| Audio | One abstract audio state (`src/core/audio.lisp`, [audio.md](audio.md)), as the graphics state is one: voices, buses, effects and streams that machines write, and the output stage, each rule exact (integer arithmetic, its rounding named) so two hosts give the same frames. The host chooses the output's rate, ring and period (`KIT_AUDIO_RATE`); the mixer writes the host's ring in place (`src/lib/audout.lisp`), with no copy of ours to a file or to SDL 3. Hosts: the reference on the CPU, SDL 3's streams (`KIT_AUDIO_MIX=os`); a Sound Blaster 16 fits the interface (designed). A sound chip the machine reads back (the PS SPU) renders in step with the machine, on the reference. |
| Firmware | Entirely HLE. No PUP is needed. |
| Platform | The Lisp calls only abstract host interfaces (`defhost`). A resolute (a C99 directory in `tools/ctil/resolute/`) implements them. [ctil.md](ctil.md), "Resolutes", lists them: `unix` (FreeBSD and Linux), `win32`, `dos`, `vulkan`, `metal`, `dx12`, `sdl3` and the others. Every C name the generated code shares with them starts with a configurable prefix (`ctil --prefix`, `XSPE_PREFIX`, default `kit`). |
| Build-specific | A build is made for the system that builds it: Vulkan limits from that GPU (`XSPE_VK_LIMITS=device`, or the spec's minimums with `spec`), `-march=native -mtune=native` for every C target (`XSPE_NATIVE_CFLAGS`), cost models chosen at build time. Each is a constant of the generated code, so builds made elsewhere (CI) are of limited use. See below. |
| Dependencies | Pinned in `cpmfile.json`, fetched through `cmake/cpmutil` only when generators run (`-DXSPE_REGEN=ON`). The one run-time dependency is the kit's media layer: FFmpeg's decoders for the large codecs (MP3, ATRAC3, ATRAC3plus, JPEG, and the PS Vita's ATRAC9, AAC and H.264; LGPL-2.1+), built from the pinned source at configure time behind the `defhost`s of `src/lib/media.lisp` (`-DXSPE_MEDIA_HOST=none` leaves them out; docs/media.md). The fonts an HLE serves in place of a console's own, the 3DS's shared font stand-in (`cmake/ctr.cmake`), the PS1 BIOS's Kanji font (`cmake/ps1.cmake`), the PS3's (`cmake/ps3.cmake`) and the Switch's shared fonts (`cmake/plfont.cmake`), are fetched at configure time into the package cache too, never committed (`xspe_cpm_file`, `cmake/cpmfile.cmake`); a build that cannot have one configures with a warning, and the machine refuses that font by name (or gives it size 0 in `pl:u`). The Opus decoder's conformance inputs, [RFC6716]'s text and [OPUSVEC]'s vectors, come the same way with `-DXSPE_OPUS_VECTORS=ON` (`cmake/opus.cmake`), only for its tests. A format a few hundred lines of Lisp decode, such as PNG over `src/lib/inflate.lisp`, stays in Lisp. The kit builder (`tools/gui`) links the system's libX11 for its window and nothing else (its MS-DOS build, `make dos`, needs DJGPP and draws on the VGA itself): neither the kit nor the CMake build needs them. |
| Tables of another project | A table made from another project's sources is committed, under its area's `gen/`, as the ISAs' `gen/` files are: the Switch's SVCs (`src/sys/horizon/gen/svc.lisp`, `tools/svcgen` from ScarletNX's `hos.svc`), its GPU's class tables (`src/isa/sm53/gen/methods.lisp`, `tools/mxgen` from NVIDIA's open-gpu-doc class headers, MIT, fetched as the pinned cpmfile package `open-gpu-doc` with `-DXSPE_REGEN=ON`; the target `maxwell_gen` and the test `maxwell_regen`), the Vita's NID table (`src/sys/vita/gen/nid.lisp`, `tools/vnidgen` from its Vita driver's `.hook` specs), the Orbis libraries' functions by NID (`src/sys/orbis/gen/nids.lisp`, `tools/onidgen` from AnyPS5's and KytyPS5's library tables, no build loads it; `XSPE_ANYPS5_DIR` and `XSPE_KYTY_DIR`, the target `orbis_nid_gen` and the test `orbis_nid_regen`, `cmake/orbis.cmake`), the PS3's functions by module and LV2's system calls (`src/sys/ps3/gen/funcs.lisp`, `tools/p3fngen` from RPCS3's module tables, no build loads it; `XSPE_RPCS3_DIR`, `ps3_funcs_gen`, `ps3_funcs_regen`, `cmake/ps3.cmake`), and the Opus decoder's tables (`src/lib/opus/gen/silktab.lisp`, `tools/opusgen` from the Appendix A source of [RFC6716], which `-DXSPE_OPUS_VECTORS=ON` extracts: the target `opus_gen` and the test `opus_gen_regen`). A build reads the committed files and needs no checkout of the other project; they are made again only on request, with `-DXSPE_REGEN=ON` and the checkout (`XSPE_SCARLETNX_DIR`): the targets `horizon_svc_gen`, `vita_nid_gen` rewrite them and the tests `horizon_svc_regen`, `vita_nid_regen` check them (`cmake/horizon.cmake`, `cmake/vita.cmake`); docs/refs.md names the commit they were last made from. The Switch's and the 3DS's IPC interfaces and the Switch's nn hooks are not such tables: they are declared in Lisp, first taken from ScarletNX's `.swipc` and `.hook` files ("Declarations are data for outside tools"). What depends on the build machine (the Vulkan limits, the host CPU, the isel plans searched for it) is not such a table: it stays in `<build>/gen/` (the maintainer's choice, 2026-12-04, replacing generation at build time). |
| Declarations are data for outside tools | A declaration that other tools read (the IPC interfaces and commands: `defipc-interface`, `defipc-alias`, `defipc-type`, `defipc-command`, src/sys/horizon/ipc/README.md; the 3DS's `defctr-interface`, `defctr-command`, `defctr-raw-command`, src/sys/ctr/README.md; the nn hooks' `defhook`, src/sys/horizon/nn/README.md; the Orbis and Vita HLE's `defhle`, `defhle-todo`, `defvhle`, `defvhle-nid`, `defvhle-todo`, src/core/hook.lisp) is a top-level form whose identifying data are literal atoms after its name, then a keyword plist, then the body: no name or prototype computed by a macro, a loop or a reader conditional, a family of similar commands written out one form each. A tool reads them with an s-expression reader and no Lisp (`tools/ipclist`); the test `horizon_ipclist` keeps the two views the same. |
| Relaxations | The recompiler assumes what a platform's rules make impossible (code read and execute only, read-only data immutable, leaf frames private, vtables intrusive, exceptions cold), each a fact for the solver and never a rule for one instruction sequence; every one is listed, with where it holds and what breaks it, in [relaxations.md](relaxations.md). |
| Licence | GPL-3.0-or-later. RPCS3 (GPL-2.0-only) is a behaviour and facts reference only. No code is translated from it. |
| Hooking is shared | The HLE platforms declare a hooked function in one grammar, core's (`src/core/hook.lisp`): after the literal data that name it, the prototype as a keyword plist (`:ret`, `:args` with formal types: `:bool`, `:u8`..`:i64`, `:usize`, `:isize`, `:addr`, `:f32`, `:f64`, and `:void`; `:variadic`, `:layouts` of structs, `:family`, `:effects`, `:via`), then the body. The tables of the declarations are core's (`*hook-decls*` and the others); each platform names its ABI, and core lays out each argument's place in it (`hook-layout`: `:aapcs64` for the Switch and the Ounce, `:sysv64` for the PS4 and the PS5, `:aapcs32` for the Vita); the platform reads a place from its CPU's state. A hook is installed `:import` (the guest's import: an NID thunk, a stub a lookup gives; the guest's code untouched) or `:patch` (a trap at the function's entry), as its platform supports (the Switch both, the default `:any`; the Orbis libraries and the Vita `:import`); `:none` declares and installs nothing; an unsupported way is refused at transpile time. A hook's effect is pessimistic unless it says otherwise (`:effects :any`: any guest memory and state). The Switch's nn hooks (`defhook`), the Orbis libraries' (`defhle`) and the Vita's (`defvhle`) use it; the Orbis and Vita prototypes were written into their forms by a script from AnyPS5's and KytyPS5's C++ signatures and from the Vita NID table (docs/refs.md, [ANYPS5-SIGS], [KYTYPS5], [SCARLETNX]). `tools/ipclist --hle` collects them; the tests `orbis_hookdecl` and `vita_hookdecl` read every declaration file with ctil, no kit, and compare. |
| HLE, MLE and LLE | A machine's high-level emulation is a layer that can be detached. The three modes have different aims (the maintainer's definitions). **lle** is full system emulation: the hardware modelled from `src/dev` and the machine's bus, running the system's own firmware and boot chain, and, where the system needs it, cycle accurate (the Switch runs Hekate, Atmosphère's fusee and, with its CCPLEX, Exosphère and Horizon's kernel on its T210; a boot ROM the machine does not describe is not run: its payload starts as the ROM leaves one, the `boot-direct` switch). **mle** is intermediate emulation, a traditional emulator, and it must support homebrew: the CPU runs the program, the system's kernel and services are answered by xspe (`XSPE_MACHINE_SERVICE_AREAS`; the Switch's Horizon kernel and SwIPC services), no hardware modelled. **hle** is hooking, as UltraHLE did, whose only aim is commercial games: known functions of a game (those of its SDK) replaced by xspe's own (`XSPE_MACHINE_HLE_AREAS`) on mle's services, and the transpiler may skip guarantees that skew timing or cost speed while what the guest sees stays correct (e.g. float flags no game reads: the PPU's FPSCR flags and the SPU's, single and double precision; cycle-accurate compounds on a constrained host; a flag an instruction exists to give stays, as A64's FPSR.QC of a saturation and FRINTX's Inexact); what only homebrew needs is not an hle goal. Only the Switch is split so yet; the other machines' `XSPE_MACHINE_HLE_AREAS` still hold their systems' services (BIOS, kernels, libraries), mle's by these definitions, and move later. Devices are named by their hardware codenames and derive from a generic family in `src/dev` (`dev` the baseline register file; `gpio`, `fb`, `sdhci`, the `i2c` bus and its chips, the `spi` bus and its chips, `serial` a byte stream both ways with modem lines, `bt` an H4 Bluetooth controller), since devices vary widely: Tegra's blocks are `src/dev/tegra`. The PS1 and PS2 are hle only for now; the PS3 has hle and mle (mle runs the firmware's own libraries from a dump's `/dev_flash`, LV2's kernel answered by xspe and the libraries that need the host kept xspe's: `src/sys/ps3/lv2/README.md`); the Switch has all three modes; the PS4 and the Vita have hle and lle (in lle the Vita loads its game and runs it with every system import unresolved); no machine may make its loader, CPU, memory map or GPU depend on its HLE layer. See "Build switches". |
| Guest addresses on a 32-bit host | The user's decision, for the i386 host: a 64-bit guest with no translation of its own maps to the flat 4 GiB as **{4:28}**, `host = (guest >> 60) << 28 \| (guest & #x0FFFFFFF)`: 16 regions of 256 MiB; bits 59:28 are dropped and alias, checked only in a build with the switch `mem-alias-check` (a Debug build), at no cost in a release build. A machine may give its own map instead (core's `defmem-host-map`). The map is a build-time choice (`XSPE_HOST_MAP`: `flat`, `r4o28`, `xor:<hex>`), and it is semantics (core's `host-ea`, in every `mem`, `set-mem` and `cas-mem`), so tiles emit it and proofs cover it. The user's further hint: prefer an XOR transform (`guest XOR k`, one instruction, its own inverse, no table) where a machine's regions allow it, and let the cost model choose when more than one map is correct. A `flat` build (every host but i386, the default) expands exactly as before. See "Guest addresses on a 32-bit host" below. |
| Game content | Never in the tree. No code, data or assets of a game or a console's firmware are committed: executables, shader or microcode programs, textures, audio, disc sectors, BIOS images, nor listings or dumps of them, in sources, tests or golden files. A test that needs a game reads it from a user-supplied path at test time and is skipped when it is absent; what may be committed is what we computed about it: frame or state hashes, counts, pad scripts. See [tests.md](tests.md), "Game content". |

## Guests, hosts and machines

The PS3 is one guest system among many ([machines.md](machines.md)). The
kit is organised by what things are, not by the PS3:

* **ISAs, not guests or hosts.** Every instruction set has one description,
  derived from its specification, in `src/isa/<isa>`: the PowerPC (`ppc`),
  the SPU, the RSX (a GPU's command set is an ISA too), x86-64, SPIR-V and
  Vulkan. Guest and host are **roles a build gives an ISA**, not properties
  of it: the same description is decoded, interpreted or recompiled as a
  guest, and gives isel tiles, an emitter and costs as a host. x86 may well
  become a guest (on an ARM host). That is why x86, SPIR-V and Vulkan are
  modelled rigorously from their specifications even where a build uses
  only part of them. How to add one, in either role, is
  [isa.md](isa.md); `src/isa/rv64` is its worked example.
* **CPU models.** What an ISA's specification leaves to the implementation
  is a CPU model chosen at build time, as a cost model is: the PowerPC's
  `XSPE_PPC_MODEL` (`cell` for the PS3; `src/isa/ppc/model/cell.lisp`),
  the host's `XSPE_COST_CPU`. A family with several models in one build
  makes each model its own ISA on one state (the 680x0's `XSPE_M68K_MODELS`:
  the 68000 to the 68060, the CPU32, the SCC68070). The families on the
  shared facility (`cmake/models.cmake`, `src/core/model.lisp`) list a
  build's models in `XSPE_<FAMILY>_MODELS`, each name checked against the
  family's `model/` and its description expanded once per model, with an
  executor and a step for each: MIPS's (`r3000a r5900` for the PS2, `vr4300
  rsp` for the N64), the PDP-11's, the Alpha's, SuperH's, the JVM's
  editions, the 6502 family's (`rp2a03` for the NES), the 680x0's,
  AArch32's (`a9` for the PS Vita, `arm7tdmi` for the GBA;
  `src/isa/a32/model/`). The list's order is the load order and
  decides the names: where the model files name one ISA (AArch32's `a32`,
  `t32`, `t16`), the first model listed keeps those names and each later one
  takes `<isa>-<model>`, so a machine of two lists first the model the other
  areas name (the recompiler, the tests). AArch32's `XSPE_A32_MODEL`, its one
  model's key before the list, is still read: as the list's first.
* **Machines.** `src/sys/<machine>` is a machine: the guest ISAs it needs,
  its firmware (HLE) and its loader. `src/lib` has the formats any machine
  may use (ELF, ISO 9660, AES, inflate, SHA-1); `src/dev` the devices
  machines share, each described once and instantiated by each machine
  (`src/dev/rcnt`, the root counters of the PS1 and of the PS2's IOP; `src/dev/ohci`, a USB host
  controller, the PS2's IOP's; `src/dev/ehci`, a USB 2.0 one; `src/dev/xhci`, an xHCI one; `src/dev/ata`, an ATA channel with its disk, ATAPI drive and bus master DMA; `src/dev/pci`, a PCI function's interrupts (MSI, MSI-X, INTx) and the messages they send; `src/dev/nvme`, an NVM Express controller with its namespace; `src/dev/blk`, the block medium over a host image that the SD card, the ATA devices and the NVMe namespace read; `src/dev/psg`, the sound channels of the Game Boy and the GBA). The PS3 is the first; the
  PS1 (`-DXSPE_MACHINE=ps1`, src/sys/ps1/README.md) the second: its
  `machine.cmake` routes the R3000A's memory accesses through its memory
  map (the `mips-bus` switch) and runs its guests interpreted (`interp`),
  see "Build switches" below.
* **Pairs.** A guest/host pair that the translators cover has its own
  front-end, named for the pair (`src/isel/ppcx86.lisp`,
  `src/isel/spuspv.lisp`, `src/rec/ppcx86.lisp`); the matcher and the
  recompiler's core name no ISA.
* **A build** selects the machine (`XSPE_MACHINE`, default `ps3`), the CPU
  host (`XSPE_HOST`, default `x86`) and the GPU host (`XSPE_GPU`, default
  `vk`; `voodoo` a 3dfx Voodoo, its operations planned with the CPU host:
  src/isa/voodoo/README.md); `src/files.cmake` assembles the file list
  from them.
* **Zero cost.** No abstraction may cost speed. ctil joins the guest and
  host descriptions into one program, and every abstraction is resolved at
  build time, by specialisation, constant folding and macro expansion:
  there is no run-time dispatch on the guest, the machine or the CPU model,
  and no generic indirection left in the emitted C.
* **The building system.** What the building machine fixes is fixed by the
  build: the Vulkan limits, features and extensions of its GPU (or the
  spec's minimums, `-DXSPE_VK_LIMITS=spec`; `vk-limit`, `vk-feature`,
  `vk-extension` in `src/isa/vk/limits.lisp`, and `<build>/gen/vklimits.h`
  for C), its CPU's instruction set (`-march=native -mtune=native`,
  `XSPE_NATIVE_CFLAGS`, for ctil, the resolutes and every C compiled from
  generated code; `XSPE_CC` is the compiler as scripts get it), and the cost
  models (`XSPE_COST_CPU`, `XSPE_COST_GPU`). None of them is queried at run
  time. A build therefore runs best, or only, on the system that made it;
  CI builds are of limited use.
* **Neutral names.** Packages are `CORE`, `LIB`, `ISA.PPC`, `ISA.SPU`, ...,
  `SYS.PS3.LV2`, `SYS.PS3.LOADER`, `PRESENT`, `ISEL`, `REC`; ctil and its
  resolutes are machine-neutral, with a configurable C prefix.

## Build switches

What a build turns on or off is decided at build time, by one mechanism
(`cmake/switch.cmake`), and is a constant of the generated code: there is no
run-time dispatch on it.

* **A switch** is declared once, in `cmake/switch.cmake`, with
  `xspe_switch(<name> VAR <variable> DOC <text> [DEFAULT ..] [HLE ..] [MLE ..] [LLE ..])`.
  Its value is, first match wins: the user's `-D<variable>=ON|OFF`; the
  machine's `set(<variable> ON|OFF)` in its `machine.cmake`; the mode's preset;
  its default (off).
* **The mode** is `XSPE_MODE`, `hle`, `mle` or `lle` (the Decisions table): a preset
  of switch defaults. A machine lists the modes it supports in
  `XSPE_MACHINE_MODES`, its default first (`hle` when it lists none); asking
  for another fails at configure time. A machine names its main CPU's model
  in `XSPE_MACHINE_CPU` (the PS3's `cell`, the PS2's `r5900`): the build
  model's `:cpu`, which a window's title says between the machine and the
  mode (`ps3-cell-hle`; docs/run.md). The areas in `XSPE_MACHINE_HLE_AREAS`
  (the PS1's `sys/ps1/bios`, the PS3's `sys/ps3/lv2`) are in the build only
  with the `hle` switch on; those in `XSPE_MACHINE_DEVICE_AREAS` only with the
  `devices` switch on (the shared `dev/*` areas right after the machine's
  base, its own with its areas).
* **For CMake**, each switch's variable is `ON` or `OFF` after the machine's
  `machine.cmake`; areas test it (`src/isa/mips/files.cmake` loads `bus.lisp`
  under `XSPE_MIPS_BUS`).
* **For the Lisp**, the build is a model (docs/norm.md, topic 9): configure
  writes `<build>/gen/build.lisp`, loaded right after core,

  ```lisp
  (defmodel build :family build :role :build :machine :ps1 :mode :hle
    :features (:hle :interp :mips-bus))
  ```

  whose features are the switches that are on, read at transpile time with
  `(build-case (:hle ...) (t ...))`, `(build-has :interp)` and
  `(build-value :mode default)` (`src/core/model.lisp`), with no ISA in scope.
  A test that loads core and one area has no build model: every switch is
  off. The `<isa>-bus` switches put the machine's memory map under the ISA
  ([bus.md](bus.md)).

| Switch | Variable | Set by | What it does |
|---|---|---|---|
| `hle` | `XSPE_HLE` | the mode (hle on, mle and lle off) | the machine's hooks of a game's functions (`XSPE_MACHINE_HLE_AREAS`) are in the build, and guarantees that only cost may be relaxed |
| `services` | `XSPE_SERVICES` | the mode (hle and mle on, lle off) | the system's kernel and services answered by xspe (`XSPE_MACHINE_SERVICE_AREAS`, the Switch's `sys/horizon/kernel`) are in the build |
| `devices` | `XSPE_DEVICES` | the mode (lle on, hle and mle off) | the machine's hardware devices are modelled: its `XSPE_MACHINE_DEVICE_AREAS` (`src/dev/*` and the machine's bus, the Switch's `sys/nx/soc`) are in the build |
| `boot-direct` | `XSPE_BOOT_DIRECT` | the machine (the Switch's lle on) | with devices, the run starts where a boot ROM the machine does not describe leaves its payload (its place, the devices at reset): the Switch places a payload in IRAM as RCM does (`src/sys/nx/soc/boot.lisp`) |
| `interp` | `XSPE_MACHINE_INTERP` | the machine's recompiler: off where a guest of its `XSPE_MACHINE_REC` has a register map onto the CPU host (`src/rec/<guest><host>m.lisp` for the machine's CPU, `cmake/recpairs.cmake`: the PS3, the Vita, the 3DS, the N64, the PS1, the PSP, the PS2, the Switch and the Switch 2 on x86-64), on elsewhere; the user's `-DXSPE_MACHINE_INTERP=ON` leaves the recompiler out, and `OFF` for a machine with none is refused, with the reason | the guests run in their interpreters only: no isel pair or recompiler onto the CPU host is needed, and none is loaded. A run's first line says which runs the CPU (docs/run.md, "Mode, time and guest threads"); `--interp` interprets one run of a build with the recompiler |
| `cbc-native` | `XSPE_CBC_NATIVE` | the build (off; refused by `XSPE_MACHINE=cbc`) | the C bitcode's memory is the host's own, 64-bit addresses from 0 (the wide space at base 0): the native memory mode of an ahead-of-time image (`src/isa/cbc/state.lisp`, `xcc --native`) |
| `mips-bus` | `XSPE_MIPS_BUS` | the machine (PS1, PS2) | the MIPS models' loads, stores and fetches go through the machine's memory map (`src/isa/mips/bus.lisp`, core's `defbus`, `src/core/bus.lisp`) |
| `hexagon-bus` | `XSPE_HEXAGON_BUS` | the machine (the aDSP, the cDSP) | Hexagon's loads, stores and fetches go through the machine's memory map (`src/isa/hexagon/bus.lisp`; the map declared once with core's `defbusmap`, `src/core/bus.lisp`) |
| `a32-bus` | `XSPE_A32_BUS` | the machine (Nintendo DS) | AArch32's loads, stores and fetches go through the machine's memory map (`src/isa/a32/bus.lisp`) |
| `m68k-bus` | `XSPE_M68K_BUS` | the machine (Mega Drive) | the 680x0's reads, writes, fetches and interrupt acknowledges go through the machine's memory map (`src/isa/m68k/bus.lisp`) |
| `ppc-bus` | `XSPE_PPC_BUS` | the machine (GameCube) | the PowerPC's loads, stores and fetches go through the machine's memory map, its address translation included (`src/isa/ppc/bus.lisp`) |
| `i386-bus` | `XSPE_I386_BUS` | the machine (Xbox, Q35) | IA-32's loads, stores and fetches go through the machine's memory map (`src/isa/i386/bus.lisp`) |
| `threads-host` | `XSPE_THREADS_HOST` | the machine (PS3, Switch, N64) | the kit carries both schedulers of the thread machinery (`src/sched`): a run puts the guest threads on host threads in parallel, one machine lock for the HLE, or with `--deterministic` runs them in turn on one host thread, the deterministic scheduler; off, the kit has the deterministic scheduler alone. The old `XSPE_THREADS=host` or `sched` (a tree's cache, or given) is read as `ON` or `OFF`, with a note once (`cmake/threads.cmake`) |
| `a64-cas` | `XSPE_A64_CAS` | `threads-host` | A64's store-exclusives (STXR, STXP and their ordered forms) are host compare-and-swaps on the wide space (`src/isa/a64/ldst.lisp`, core's `cas-mem`), and its LSE atomics (CAS, CASP, LDADD .. LDUMIN, SWP and their ordered forms) host atomics (`src/isa/a64/lse.lisp`, core's `rmw-mem`), each in the stripe of its line (`line-locked`), so that guest threads on host threads keep their atomics. Without it, an LSE atomic is the plain read and write |
| `ppc-cas` | `XSPE_PPC_CAS` | `threads-host` | the PowerPC's `stwcx.` and `stdcx.` are host compare-and-swaps (`src/isa/ppc/ldst.lisp`) |
| `weak-locks` | `XSPE_WEAK_LOCKS` | the mode (hle on where `threads-host` is, mle and lle off); `ON` in mle or lle, or without `threads-host`, is refused | HLE contention weakening: the uncontended path of an HLE hook (the PS3's `sys_lwmutex_lock`) runs without the machine lock, as its function on the console does not enter the kernel; ctil proves each such path touches nothing the lock guards (`src/core/lock.lisp`, docs/ctil.md "Weak sections"). In mle and lle the guest's own code runs that path, and what reaches xspe is the kernel or the hardware, under the lock. `--deterministic` has no lock and runs the same code in turn |
| `mem-alias-check` | `XSPE_MEM_ALIAS_CHECK` | a Debug build (`CMAKE_BUILD_TYPE=Debug`) | a guest address whose bits 59:28 the {4:28} host map drops calls `host-mem-alias`, which stops the program (`src/core/mem.lisp`, `host-ea`); off, no check is emitted |
| `spu-cas` | `XSPE_SPU_CAS` | `threads-host` | the SPU's getllar, putllc and putlluc take the stripe of their 128-byte line (core's `line-locked`), as the A64's and the PowerPC's store-exclusives do under their switches; a plain store of another thread can still fall between a putllc's compare and its copy |
| `shm-alias` | `XSPE_SHM_ALIAS` | the mode (hle on except Windows, mle, lle and Windows off); `ON` on Windows is refused | Horizon's MapSharedMemory makes the mapping a second view of the shared memory's pages, and UnmapSharedMemory takes it away (core's `host-wmem-alias`, `src/core/mem.lisp`); off, Map copies the bytes in and Unmap copies them back, as ScarletNX does (the maintainer's answer A2) |
| `gpu-thread` | `XSPE_GPU_THREAD` | the mode (hle on, mle and lle off) | the Switch's GPU channels run on a GPU thread of their own: unit 0 of the thread machinery, a host thread in the host mode (`src/sys/horizon/service/nvdrv.lisp`); off, they run on the calling thread at a submission, a CPU syncpoint increment and the services tick (the maintainer's answer C1) |
| `nv-short-wait` | `XSPE_NV_SHORT_WAIT` | the mode (hle on, mle and lle off) | nvdrv's SYNCPT_WAIT, SYNCPT_WAITEX and EVENT_WAIT with a timeout, for a value not reached, are answered Timeout at once, counted; off, the IPC request parks in the kernel (its `request-park`) until the value or the timeout comes, and is answered then (the maintainer's answer C2) |
| `pt-sparse` | `XSPE_PT_SPARSE` | the mode (hle on, mle and lle off) | each page table of `src/core/pt.lisp` (the Switch GPU's GMMU, `src/isa/sm53/mmu.lisp`) takes the sparse form: an index by u32 of the small page on a fixed arena, the target and a run hint in one word, no permission checks and no faults but a recoverable format's; off, the fine form: the machine's own entry words, each level walked, each permission checked. `XSPE_PT_FORMS` (`gmmu=fine;i486=sparse`) gives one table the other form; a name no `defpt` declares stops the transpiler (the maintainer's answers to C3, Q1 to Q8) |
| `mme-alu-zero` | `XSPE_MME_ALU_ZERO` | the mode (hle on, mle and lle off) | an MME ALU operation that does not exist (4 to 7, 13 to 31) gives the result 0 with its result operation, as ScarletNX does (`src/isa/mme/insn.lisp`); off, the word is no instruction: skipped and counted (the maintainer's answer D3) |

Configure prints the outcome (`-- Build switches: machine ps1, mode hle, on:
:hle :interp :mips-bus`), and `build.lisp`'s header says where each value
came from. A new switch is one `xspe_switch` line and a row here.

## Guest addresses on a 32-bit host

A 64-bit host reserves the guest's flat 4 GiB (or a wide space) in its own
address space. A 32-bit host (`XSPE_HOST=i386`) cannot: its whole address
space is 4 GiB, and its program, libraries and stack are in it. So the
flat memory's offset of a guest address is a build-time choice, the build
model's `:host-map` (`XSPE_HOST_MAP`, `cmake/switch.cmake`), and core's
`host-ea` (`src/core/mem.lisp`) computes it inside `mem`, `set-mem` and
`cas-mem`:

| Map | Offset | Cost (i386) | Aliasing |
|---|---|---|---|
| `flat` (default but on i386) | `guest mod 2^32` | none | a 64-bit guest's bits 63:32 (as before) |
| `r4o28` (default on i386) | `(guest >> 60) << 28 \| (guest & #x0FFFFFFF)` | shift, mask, or: about 4 | bits 59:28; `mem-alias-check` stops on it |
| `xor:<k>` | `(guest XOR k) mod 2^32` | one XOR, folded into the address when k is a displacement | none in 32 bits: a bijection |
| a machine's (`defmem-host-map`) | the machine's macro | the machine's | the machine's |

{4:28} is the generic map, for a 64-bit guest whose machine gives none.
XOR relocates but never compresses: it is a bijection, so which addresses
alias after bits are dropped does not depend on k. It moves a guest's
regions away from the host's own (its program, libraries, stack) at the
price of one instruction. A machine with 32-bit effective addresses (the
PS3's PPU) aliases all of its addresses under {4:28} (all are region 0) and
needs its own map: the options are in `docs/handoffs/i386.md` (local) and
the i386 round's report. Tests: `x86_hostmap_{flat,r4o28,xor,alias,hook}`.

### The PS3 on a 32-bit host

The PS3's PPU and SPUs (their DMA) address 32 bits, and the PS3 uses ten
of the sixteen 256 MiB regions:

| Region | What is there | Who chose the place |
|---|---|---|
| 0 | the program and its PRXs | the console (the ELF's segments) |
| 1, 2 | the program's data; the HLE's thunks (`#x2DF00000`) and objects (`#x2E000000`) | the console; the HLE |
| 3 | user memory (`#x30000000`, 213 MiB) | the HLE, as LV2 |
| 4 | LV2's RSX context (driver info, reports) | as LV2 |
| 5 | the first mmapper area (`#x50000000`) | as LV2 |
| 6, 7 | the loader's staging area (`src/lib/util.lisp`) | the kit |
| C | RSX local memory (`#xC0000000`) | the console |
| D | the stacks (`#xD0000000`) | as LV2 |

The regions do not fit a 1 or 2 GiB window, and no map that compresses
them is cheaper than none. So the PS3 keeps the `flat` map (its
addresses are its offsets: `XSPE_MACHINE_I386_MAP`), and its memory is
the `regions` layout (`XSPE_HOST_MEM=regions`, mask `#x30FF`: regions 0
to 7, C and D), each region at its own place in the host's space: guest
address = host address, so an access has no displacement (the
recompilers take the base at run time, `host-mem-base`: 0 here).

On DOS the loader owns the MMU (`tools/dosload/README.md`), so it lays
the linear space out for this. It keeps its own places in regions 8 to
B and F: the physical low 4 MiB a second time at `#x80000000` (it runs
there; linear 0 to 4 MiB is the program's, and is the identity again
only while the CPU switches to and from real mode for DOS and the
BIOS), the program's ELF from `#x80400000`, the console's log at
`#x90000000`, the stack in A, the code cache at `#xB0000000`,
`X_MAPPHYS` and the page tables from `#xF0000000`. Regions 0 to 7 and C
to E can be guest memory (`tools/ctil/resolute/dos/dos.h`). So on DOS
the staging area is 512 MiB as on unix, and the mmapper gives no area
in a region that is not memory in the build (the build model's
`:mem-regions`, `src/sys/ps3/lv2/mmapper.lisp`): one area of 256 MiB,
region 5. A stray guest access where the loader has nothing (region E,
most of 8 to B and F) faults, and the loader's report names the address
(reason 7). One to the loader's log or its low 4 MiB faults too: those
pages are supervisor-only. The cost that is left: a stray guest access
to the program's own ELF (`#x80400000`), its stack (`#xA0000000`, 4 MiB)
or its code cache (`#xB0000000`, 128 MiB) reaches them rather than
faulting, as it would in a unix process.

The DOS baseline is a Pentium II (86Box has no Pentium III), FreeDOS, and
a 3dfx Voodoo2 (`docs/run.md`). On the Voodoo
(`src/sys/ps3/presentvd.lisp`) a flip shows its display buffer as a
picture: the frames the CPU writes show, the RSX's draws are counted and
not yet drawn. Other DOS presets (an i486, SSE) build and are not tested.

## Layout

```
src/core          the shared vocabulary: types, bits, floats, vectors, memory, ISAs, gfx, audio, costs, host
src/lib           file formats any machine may use: ELF, ISO 9660, AES, inflate, SHA-1, guest structs; the audio
                  state's output (audout.lisp)
src/isa/ppc       PowerPC (64-bit + VMX) and its CPU models (model/cell.lisp)
src/isa/spu       the SPU and MFC
src/isa/rsx       the RSX (GPU): methods on the abstract graphics state, the FIFO
src/isa/x86       x86-64: encodings and semantics (gen/ from the SDM), cost models
src/isa/spirv     SPIR-V: encodings and semantics (gen/ from the grammar), cost models
src/isa/rv64      RISC-V RV64: the skeleton of a new ISA in both roles (gen/ from riscv-opcodes; isa.md)
src/isa/cbc       the C bitcode: what tools/xcc lowers C to (a guest so far)
src/isa/mips      MIPS: the PS1's R3000A and the PS2's R5900 as models of one description (gen/ from binutils)
src/isa/m68k      the Motorola 680x0: the 68000 to the 68060, the CPU32 and the SCC68070 as models of one
                  description (gen/ from binutils, tools/m68kgen); a guest ISA, no machine yet
src/isa/m6502     the MOS 6502 family (6502, 6510, 2A03, 65C02s ...) as models of one description, every bus
                  cycle explicit, in both roles (isel pair name m65)
src/isa/sh        Hitachi SuperH: the SH-1, SH-2 (the Saturn's), SH-3 and SH-4 (the Dreamcast's) as models of
                  one description (gen/ from binutils, tools/shgen); the CPU only, no machine yet
src/isa/pdp11     DEC PDP-11: the LSI-11, 11/34, 11/45, 11/70 and J-11 as models of one description
                  (gen/ from binutils, tools/pdp11gen); a guest ISA, the CPU and MMU only, no machine yet
src/isa/alpha     DEC Alpha AXP: the EV4 to the EV68 as models of one description (gen/ from binutils,
                  tools/alphagen), IEEE and VAX floating point, CALL_PAL into a machine's PAL hook; no machine yet
src/isa/ia64      Intel Itanium (IA-64): the Itanium to the 9500 as models, application level (gen/ from
                  binutils, tools/ia64gen), the register stack and RSE, rotation, the ALAT, the 82-bit FP; no machine yet
src/isa/hexagon   Qualcomm Hexagon: V5 to V85 as models of one description (gen/ from QEMU's tables,
                  tools/hexgen), packets, duplexes, .new, hardware loops; scalar user level, HVX refused; no machine yet
src/isa/xtensa    Cadence Tensilica Xtensa: one configuration a build as a model (de233, kc705be, lx106), the
                  core and its options, the register window, XEA2 exceptions and interrupts; a guest, no machine yet
src/isa/vax       the DEC VAX: the VAX-11/780, MicroVAX II, VAX 8600 and NVAX as models of one description
                  (gen/ from binutils, tools/vaxgen); a guest ISA, the CPU only, no machine yet
src/isa/jvm       the Java Virtual Machine: the editions of the specification (JDK 1.0.2 to SE 21) as models of
                  one description, its stack effects in the opcode table; a guest, its runtime in src/sys/jvm
src/isa/subleq    SUBLEQ, the one-instruction computer: 8- to 64-bit cells, the Mazonka-Kolodin and
                  esolangs.org I/O, SUBNEG, as models of one description; a guest, and a host (src/isel/sq.lisp)
src/isa/avm1      ActionScript 1/2 (AVM1): SWF 3..8+ ActionRecord bytecode, tagged stack, registers, heap objects
src/isa/avm2      ActionScript 3 (AVM2): ABC v46.16 bytecode, tagged frame/scope stacks, multiname boundary
src/isa/psxgpu    the PS1's GPU: GP0/GP1 commands on the abstract graphics state and VRAM, its reference rasterizer
src/isa/gs        the PS2's GS: its registers as an ISA, local memory layouts, GIF packets, a reference rasterizer
src/isa/rdp       the N64's RDP: its commands as an ISA, TMEM, the rasteriser and pixel pipeline drawing into RDRAM
src/isa/ndsgx     the DS's 3D engine: geometry commands as an ISA, polygon RAM, polygons on the abstract graphics
                  state and its reference rasterizer, the seven texture formats
src/isa/nds2d     the DS's 2D engines A and B: backgrounds, objects, windows, effects, display modes, master
                  brightness, a line at a time
src/isa/gcn       AMD GCN (gfx7, the PS4's GPU): formats and opcodes (gen/ from AMD's guide, tools/gcngen)
src/isa/usse      the PS Vita's GPU shaders (the SGX543's USSE): the operand model, the encodings and
                  semantics, the interpreter, GXP programs (gxp.lisp)
src/isa/pica      the 3DS's GPU (the DMP PICA200): its shader units' ISA (vertex and geometry shaders), the
                  command processor's register lists as GPU state
src/isa/nv2a      the Xbox's GPU (the NVIDIA NV2A): MMIO, the PFIFO pusher, the Kelvin methods as the abstract
                  graphics state, the vertex program (MAC and ILU slots), the register combiners
src/isa/vu        the PS2's vector units in micro mode (upper and lower ISAs) and the VIF
src/isa/rdna      AMD RDNA (gfx10, gfx11): the PS5 GPU's shaders, the ROCm host, and the raw AMD host (XSPE_GPU=amdgpu:
                  Linux's amdgpu driver, PM4 and RDNA of our own, no Mesa, libdrm or ROCm)
src/isa/adreno    Qualcomm Adreno (a6xx-a8xx): the register database, PM4 packets and ir3, from Mesa's XML
src/isa/i915      Intel GPUs (gen 4 to Xe3P): genxml's commands and MMIO registers, the EU encodings, from Mesa
src/isa/sm89      NVIDIA Ada Lovelace (SM89) shaders: 128-bit host<->guest ISA, scheduling control-code bits,
                  and DocumentSASS scheduling cost models (src/isa/sm89/cost, src/isa/sm86/cost, src/isa/cuda/cost)
src/isa/vk        Vulkan as an ISA: commands, structs, the abstract graphics
                  state the RSX is matched against (gen/ from vk.xml)
src/isa/mtl       Metal 4 as an ISA: SDK enums, structs, descriptors, protocol
                  selectors, family models, and build-time limits (gen/ from Metal SDK and [MTLFST])
src/isa/dx12      Direct3D 12 as an ISA: D3D12/DXGI constants, enums, bitmasks, structs, COM
                  commands, feature-level models (fl12_0..fl12_2), C layouts, and DXGI formats
                  (gen/ from pinned MIT DirectX-Headers [DXHEADERS], tools/dx12gen)
src/isa/dxbc      DirectX Bytecode (DXBC, Shader Model 5.0 / 5.1): token-stream
                  encodings, core-vocabulary int/float/memory semantics, GPU cost
                  model, SHDR/SHEX decoder, and DXBC container emitter ([DXBCSPEC])
src/isa/dxil      DirectX Intermediate Language (DXIL, SM 6.0+): core-vocabulary
                  int/float/memory semantics, GPU cost model, and LLVM 3.7 bitcode
                  + DXBC container emitter ([DXILSPEC], [LLVM37BC])
src/sys/ps3       the PlayStation 3: machine.cmake (its ISAs and areas), its glue,
                  main.lisp (the binary's entry, docs/run.md)
src/sched         the thread machinery the OS HLE areas (LV2, Horizon's kernel) share: the thread table, the clock, waits,
                  the run loop, deterministic or on host threads (each run picks: --deterministic)
src/sys/ps3/lv2   its HLE firmware: LV2 syscalls, the scheduler's policy, the sce libraries, by NID
src/sys/ps3/loader  its loader: SELF/NPDRM, keys, PARAM.SFO, the disc, boot
src/sys/ps1       the PlayStation: memory map, clock and interrupts, timers, DMA, CD-ROM, SIO
                  (pads, memory cards), SPU, MDEC, its picture through Vulkan; main.lisp
src/sys/ps1/bios  its BIOS, high-level emulated: the A/B/C tables, kernel, events, threads, boot
src/sys/ps2       the PlayStation 2: the EE's bus and devices (DMAC, INTC, timers, GIF, VIF), the EE
                  kernel and the IOP's modules as HLE, the loader, main.lisp (docs/run.md, "The PS2")
src/sys/horizon   Horizon, the Switch's OS: its loader; kernel/, its kernel's threads and sync (HLE)
src/sys/orbis     the Orbis OS family (PS4, PS5): SELF/ELF and PRX loading, NIDs, the kernel HLE they share
src/sys/ps4       the PlayStation 4: params.lisp (its constants for sys/orbis), its libraries, main.lisp
src/sys/gbads     what the Game Boy Advance and the DS share (their XSPE_MACHINE_BASE): the board's clock,
                  events and interrupts, the CPU's run loop, the BIOS calls both have, the run functions
src/sys/vita      the PlayStation Vita: the memory map, the SELF and SCE ELF loader (relocations, imports
                  bound to the shipped modules, the HLE or unknown thunks), the run loop and its
                  thunks, the module_start chain, the display; main.lisp
src/sys/vita/hle  its HLE by NID: threads and their objects, memory blocks, time, files, the display,
                  the pad, the application's utilities
src/sys/ps5       the PlayStation 5, a stub: x86-64 as a guest, what differs from the PS4 on the
                  shared Orbis loader and kernel; main.lisp
src/sys/jvm       the Java Virtual Machine as a machine: one class file loaded and linked around the
                  instructions of src/isa/jvm, resolution, the run loop; main.lisp
src/sys/jvm/hle   its HLE: the few classes and natives of the Java SE library (System.out.println)
src/sys/flash     Flash Player: SWF loader (FWS/CWS), ABC v46.16 linker, AVM1 and AVM2 runtime; main.lisp
src/sys/subleq    SUBLEQ as a machine: number files loaded from cell 0, the console, --input; main.lisp
src/sys/flash/hle its HLE: core ActionScript builtins (trace, Math)
src/sys/gc        the Nintendo GameCube: the Gekko's memory map behind its BATs, PI, VI, EXI, SI, the DSP's
                  interface and ARAM, AI, DI, the DOL boot, the XFB's picture; main.lisp
src/sys/nes       the NES: the 2A03 (m6502's rp2a03) on its bus, twelve master clocks a cycle moving the 2C02's
                  dots (registers, VBlank and the NMI, the picture dot by dot) and the APU's frame counter;
                  NROM; main.lisp
src/sys/gb        the Nintendo Game Boy: the GBSM83's bus, an M-cycle of every device per access (timer, serial,
                  OAM DMA, PPU, APU over src/dev/psg, the cartridge's MBC and clock); main.lisp
src/sys/<other>   25 skeletons (3DO to Q35): a README each, future planning work, and a
                  machine.cmake that stops a build; docs/machines.md lists them
src/dev/rcnt      root counters described once, a bank the PS1 and the PS2's IOP each make (their
                  XSPE_MACHINE_BASE); the clocks, events and lines stay the machine's
src/dev/spu       the voices of the PlayStation sound chips described once (ADPCM, interpolation, ADSR,
                  pitch, noise, the reverb's network), a bank of 24 the PS1's SPU makes and each core of the PS2's SPU2; the
                  registers, the RAM and the mix stay the chip's. Its files are XSPE_DEV_SPU: XSPE_SPU
                  is the Cell's SPU (src/isa/spu)
src/dev/psg       the Game Boy's four sound channels described once (squares, sweep, wave, noise, lengths,
                  envelopes, the frame sequencer's step), behind NR10-NR52 by number: the Game Boy's APU
                  and the GBA's sound make them; the addresses, the clock and the mix stay the machine's
src/dev/ohci      an OpenHCI USB host controller on the baseline device (src/dev/dev), no device on its
                  ports yet; the PS2 maps one for its IOP (its XSPE_MACHINE_BASE), and gives it its
                  memory, its clock in bit times and its interrupt line
src/dev/ehci      an EHCI USB 2.0 host controller on the baseline device, no device on its ports yet;
                  no machine maps one yet, and its tests load it themselves
src/dev/xhci      an xHCI USB host controller on the baseline device (registers, ports, command and
                  event rings, interrupter), no device on its ports yet; mapped by no machine yet, as
                  src/dev/ehci
src/dev/blk       a block medium over a host image, raw or Android sparse, under a write overlay in the
                  wide space: every device over an image takes its blocks from it (src/dev/sdcard,
                  src/dev/ata, src/dev/nvme)
src/dev/ata       an ATA channel on the baseline device: its task file, an ATA disk over an image
                  file, an ATAPI DVD-ROM drive over an ISO, the PCI IDE bus master DMA; mapped by no
                  machine yet (the Xbox's IDE and the PS2's DEV9 disk would), as src/dev/ehci
src/dev/ahci      an AHCI SATA host bus adapter on the baseline device, as ICH9's at PCI 00:1F.2: its
                  registers, six ports, command lists, received FISes, PRDTs, interrupts (INTA# or MSI
                  through src/dev/pci); each port's device an ATA disk or an ATAPI drive of src/dev/ata
src/dev/vga       a standard VGA with the Bochs VBE, as QEMU's PCI 1234:1111: its registers, the window
                  A0000h-BFFFFh (planar, odd/even, chain 4), the DISPI registers, its memory in the
                  flat space (the linear frame buffer BAR), the MMIO BAR, the option ROM given at run
                  time; its picture pixel by pixel (text, 16 and 256 colours, VBE 8-32 bits) for a
                  machine's DEFINE-PICTURE-SHOW
src/dev/ps2       an i8042 keyboard controller with a PS/2 keyboard and mouse (ports 60h, 64h; IRQ 1
                  and 12): commands, queues, set 1 and set 2 keys, IntelliMouse packets; the host's
                  keys (src/lib's host-key-event, HID usages) as its codes, its pointer as the mouse
src/dev/pci       a PCI function's type 0 configuration header (IDs, CMD, STS, BARs, the expansion ROM),
                  and its interrupts, described once for every PCI device: a device keeps a
                  PCI-IRQ in its struct and hands it its MSI and MSI-X capability words, its MSI-X
                  table and PBA (BAR offsets of its choosing), its CMD (BME, Interrupt Disable) and
                  power state. It signals by levels (its interrupt status, a bit a vector: INTA# from
                  bit 0 when MSI and MSI-X are off, a message for each bit that rises when either is
                  on) or by pulses (one event of a vector: a message with MSI or MSI-X on). MSI wins
                  over MSI-X; masked vectors, bus mastering off and D3hot hold a message as a pending
                  bit until they end. A message sent joins one queue for every function, with its
                  requester ID, address and data, which the machine drains and routes to its
                  interrupt controller (PCI-MSG-*); INTA# is the device's baseline line 0
src/dev/nvme      an NVM Express controller on the baseline device: its PCI Express configuration
                  space, registers, admin and I/O queues, PRP lists, MSI-X and INTx interrupts through
                  src/dev/pci, the Admin command set, one namespace over src/dev/blk with Read, Write,
                  Flush and Write Zeroes; mapped by no machine yet, as src/dev/ehci
src/present       the presenter: the abstract graphics state as Vulkan commands, shown
src/isel          instruction selection: the generic matcher, pair front-ends; sq.lisp and
                  cbcsq.lisp: the C bitcode lowered to SUBLEQ cells, each instruction's
                  semantics compiled to [MK2011]'s sequences
src/rec           the recompiler (x86-64 host): the core, pair glue
src/run           around a machine in the emulator binary: the command line, settings,
                  pacing to real time; the machine's entry is src/sys/<machine>/main.lisp; the
                  shorthands (QEMU's --hda..--hdz, --cdrom, --bios, --vgabios ...): one catalog,
                  each machine declaring the ones it takes and what each becomes there, the
                  others refused by name (docs/run.md, "Shorthands")
tools/ctil        the transpiler (C99): src/, lisp/prelude.lisp, resolute/
tools/xcc          the C compiler to the C bitcode (C99), built with -DXSPE_BUILD_XCC=ON
tools/gui         the kit builder: an X11 window (or MS-DOS's VGA screen), or a command line, that
                  builds a kit with cc and no CMake, running the build's own CMake files in its own
                  reader (tools/gui/README.md)
tools/*gen        the generators of committed Lisp (sdmgen, spvgen, vkgen, mtlgen, dx12gen, rvgen, costgen)
tests             ctest, mirroring src/ (tests/isa/ppc, tests/sys/ps3/lv2, tests/sys/ps1, ...)
cmake             cpmutil, the dependency glue, the build's Vulkan and Metal limits
                  (vklimits, vkdevice, mtllimits, mtldevice),
                  the build's switches (switch.cmake), kit.cmake (the emulator binary)
docs              this documentation
```

File names are kept to 8 characters where possible.
