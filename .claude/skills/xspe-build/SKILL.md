---
name: xspe-build
description: "Configure and build xspe: the machines, the build switches and modes, the Vulkan limits and the cost models. It also covers the Switch build and the traps of a build that belongs to its machine. Use it when you configure, build or change a CMake file or a machine.cmake. Use it also when a build result looks wrong."
---

# Build xspe

A build has two steps. ctil (`tools/ctil/`, C99) lowers the Lisp description to C at build time. The C compiler
then compiles that C with the resolutes into the binary `build/kit.ps3.cell.hle`. The name of the binary is
`<prefix>.<console>.<model>.<mode>`: the C prefix (`XSPE_PREFIX`, default `kit`), `XSPE_MACHINE`, the main CPU model
(`XSPE_MACHINE_CPU`) and `XSPE_MODE` (`docs/run.md`, "The binary's name"). The CMake target is always `kit`.

## Commands

```sh
cmake -S . -B build -G Ninja                    # configure: the PS3, x86-64 host, Vulkan GPU host
cmake --build build                             # ctil, the tools, kit, and what the tests need
cmake --build build --target kit                # only the binary
cmake -S . -B build-ps1 -G Ninja -DXSPE_MACHINE=ps1
cmake -S . -B build-nx -G Ninja -DXSPE_MACHINE=nx
```

- Do one build at a time on a machine. A build loads all the cores, and the time tests become noise.
- The lower of the binary takes about 40 s, and the C compile about 20 s (`docs/run.md`). A change to any Lisp
  file of the build lowers the whole binary again.
- Keep one build folder for each machine (`build`, `build-ps1`, `build-ps2`, `build-nx`). `.gitignore` knows these
  names. A second machine in the same folder replaces the cache values of the first.
- Without Vulkan headers and a Vulkan loader, CMake does not make the binary. Configure says it only in one status
  line: `no Vulkan headers or loader: the emulator binary is not built`.
- Without SDL 3, the binary has no window, no pad and no audio. `-DXSPE_WITH_SDL3=OFF` makes that choice on purpose.

## What a build selects

| Variable | Default | What |
| --- | --- | --- |
| `XSPE_MACHINE` | `ps3` | `src/sys/<machine>/machine.cmake`: `ps1`, `ps2`, `ps3`, `ps4`, `ps5`, `nx` |
| `XSPE_HOST` | `x86` | the CPU host ISA, `src/isa/<host>` |
| `XSPE_GPU` | `vk` | the GPU host: `vk` (Vulkan, SPIR-V), `mtl` (Metal 4, AIR), `dx12` (Direct3D 12, DXIL) or `voodoo` |
| `XSPE_WITH_METAL` | `ON` | enable `Metal.framework` and `QuartzCore.framework` on macOS and iOS (`OFF`: `nogpu_mtl.c`, runs with `--no-gpu`) |
| `XSPE_MTL_LIMITS` | `device` on Metal 4 Apple GPUs, else `spec` | where the Metal limits come from (`cmake/mtllimits.cmake`) |
| `XSPE_MTL_FAMILY` | `apple7` | minimum Apple GPU family (`apple7` through `apple11`) |
| `XSPE_MTL_GPU` | `0` | the Metal GPU index of a `device` build |
| `XSPE_VOODOO_HYBRID` | `ON` | with `XSPE_GPU=voodoo`: `ON` is HYBRID, the card and the CPU by cost. `OFF` is FULL: the card only, and the kit refuses and counts the rest |
| `XSPE_MODE` | the first of `XSPE_MACHINE_MODES` | `hle` or `lle`. The PS1, PS2 and PS3 have only `hle` |
| `XSPE_PPC_MODEL` | `cell` | the PowerPC model, `src/isa/ppc/model/<model>.lisp` |
| `XSPE_COST_CPU`, `XSPE_COST_GPU` | `auto` | the cost models (`docs/cost.md`, `cmake/costauto.cmake`) |
| `XSPE_VK_LIMITS` | `device` when `vulkaninfo` works, else `spec` | where the Vulkan limits come from (`cmake/vklimits.cmake`) |
| `XSPE_VK_GPU` | `0` | the GPU (index of `vulkaninfo`) of a `device` build |
| `XSPE_NATIVE_CFLAGS` | `-march=native -mtune=native` | the C flags of each C target |
| `XSPE_PREFIX` | `kit` | the C prefix and the prefix of the settings (`KIT_*`) |
| `XSPE_SCARLETNX_DIR` | empty | a ScarletNX checkout: with `XSPE_REGEN`, the input of the tables made from it (SVCs, NIDs, IPC, Sail). On `nx` and `ounce`, its `.cache/cpm` is also where the build finds the shared fonts when `XSPE_PL_FONT_DIR` is empty |
| `XSPE_PL_FONT_DIR` | empty | the folder of the stand-ins of the Switch's shared fonts (`cmake/plfont.cmake`); empty checks `<XSPE_SCARLETNX_DIR>/.cache/cpm` or fetches `cpmfile.json`'s pins into `CPM_SOURCE_CACHE`. Without the files, the configure gives a warning, and pl:u gives no fonts |
| `XSPE_MESA_DIR`, `XSPE_ENVYTOOLS_DIR` | empty | checkouts of Mesa and envytools: with `XSPE_REGEN`, the test `sm53_witness` checks the SM53 fields against them |
| `XSPE_REGEN` | `OFF` | fetch the inputs of the generators, and add the `_regen` tests and the regen targets |

Configure prints the result: `-- Build switches: machine ps1, mode hle, on: :hle :interp :mips-bus`. Read this
line after each configure. It tells you which switches the build really has.

## The build belongs to its machine

The Vulkan limits, the CPU flags and the cost models are constants of the generated code (`docs/design.md`,
"Build-specific"). Thus:

- Do not copy a binary to a machine with another CPU or GPU.
- A golden test does not use these values. The tests pin the limits to `spec` (`xspe_vk_test_limits` in
  `tests/CMakeLists.txt`). If a golden output changes with the GPU, the test reads the wrong limits. Fix the test.
- `-DXSPE_VK_LIMITS=spec` gives a build that each GPU that conforms to the specification can run. Use it to reproduce a report from another
  GPU.

## Switches and machines

A switch is one `xspe_switch(...)` line in `cmake/switch.cmake` and one row in `docs/design.md`, "Build switches".
The value comes from the first of these that gives one:

1. The `-D<variable>=ON|OFF` of the user.
2. The `set(<variable> ON|OFF)` of the machine in its `machine.cmake`.
3. The preset of the mode.
4. The default, which is off.

The Lisp reads the switches at transpile time with `build-case`, `build-has` and `build-value`
(`src/core/model.lisp`, from `<build>/gen/build.lisp`). Never read a switch at run time.

A new machine needs `src/sys/<machine>/machine.cmake` with `XSPE_GUESTS`, `XSPE_MACHINE_AREAS`,
`XSPE_MACHINE_HLE_AREAS`, `XSPE_MACHINE_MODES` and `XSPE_MACHINE_MAIN`. A machine that shares an OS area sets
`XSPE_MACHINE_BASE` (`sys/orbis`, `sys/horizon`). Its loader, CPU, memory map and GPU must not depend on its HLE
areas.

## Dependencies

- `cpmfile.json` pins each input with its version and hash. `cmake/cpmutil` fetches it only with `-DXSPE_REGEN=ON`.
- `CPM_SOURCE_CACHE` can point at a cache that you already have.
- Git keeps the tables that tools make from another project's sources (ScarletNX's SVCs, NIDs and IPC files). A build
  reads them. Only `-DXSPE_REGEN=ON` with `XSPE_SCARLETNX_DIR` makes them again (`cmake/horizon.cmake`, `cmake/vita.cmake`).
  What depends on the build machine (the Vulkan limits, the host CPU, the isel plans) stays in `<build>/gen/`.
- Do not add a dependency for a small decoder. Write it in Lisp. Put a large library behind a `defhost`, and record
  the decision in `docs/design.md`.

## Checks after a build

- `cmake --build build 2>&1 | grep -i -E 'warning|error' | head`. The C of a test compiles with
  `-Wall -Wextra -Werror`, so a warning in generated C fails a test.
- Look for the configure line `XSPE_HOST=... is incomplete: the emulator binary is not built`. Then the host lacks
  a cost model, an isel pair or a recompiler for a guest of the build (`XSPE_HOST_MISSING` in `src/files.cmake`).
- Run the tests of the area (`xspe-test`). A build is not a test.

## Metal builds on macOS and iOS

Select the Metal 4 host with `-DXSPE_GPU=mtl`. Configure with spec limits when you want device-independent golden output:

```sh
cmake -S . -B build-mtl -G Ninja -DXSPE_GPU=mtl -DXSPE_MTL_LIMITS=spec
cmake --build build-mtl
```

- `XSPE_GPU=mtl` maps `XSPE_GPU_ISAS` to `(air mtl)` and links the Objective-C resolute (`tools/ctil/resolute/metal/`).
- `tools/ctil/resolute/sdl3/` sets `SDL_WINDOW_METAL` and `CAMetalLayer` when `CTIL_SDL3_METAL` is active.
- `cmake/mtllimits.cmake` probes the local Apple GPU when `XSPE_MTL_LIMITS=device` and writes `<build>/gen/mtllimits.{lisp,h}` and `<build>/gen/mtlformats.lisp`.
- Read `xspe-metal` for `MTLGPUFamily` baselines (`apple7` through `apple11`) and TBDR rules.
