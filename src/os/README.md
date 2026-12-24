<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# OS and HLE layers (`src/os`)

`src/os/` holds **ISA-parametric operating-system, ABI, and HLE personalities** (`aix`, `android`, `brew`, `cafe`,
`darwin`, `dos`, `dragonfly`, `freebsd`, `horizon`, `hpux`, `hurd`, `linux`, `lv2`, `netbsd`, `openbsd`, `orbis`,
`portfolio`, `ps1`, `ps2`, `solaris`, `symbian`, `sysv`, `townsos`, `win32`, `x360krnl`, `xbox`, with what the Unix
systems share in [`unix`](unix/README.md) and the Mach kernels in [`mach`](mach/README.md), plus the instructional
template [`sample`](sample/README.md)) kept separate from physical hardware boards and SoCs under `src/sys/`.

## Separation of concerns

- **`src/os/<os>/`** models an operating system's executable loader, dynamic linker, kernel traps, IPC, and system
  libraries parametrised over guest ISA and machine state, without tying itself to one hardware board or host GPU/CPU
  backend.
- **`src/sys/<board>/` and `src/sys/<family>/<board>/`** model physical hardware boards and SoCs (CPUs, buses, MMIO,
  timers, display scan-out, and board wiring), composing declaratively with any OS layer in `src/os/<os>/`
  ([docs/machines.md](../../docs/machines.md#directory-layout-and-os-layers)).

## Layout and contract

`svcdef.lisp` is what the layers share: `defsvc-decl`, the form that declares a system's call once, for the kernel that
answers it and for a kit that makes it; `define-svc-table` gives each system a table of its own.

A kit that runs on a system takes its calls from the same declarations: `tools/horizon/hzgen.lisp` writes C from
`horizon/`'s SVCs, IPC commands, wire fields and constants ([docs/nx-host.md](../../docs/nx-host.md)). Its trap
functions (`tools/ostrap/trapc.lisp`) name no system.

Each OS layer lives in a single folder `src/os/<os>/` and follows these rules (checked by
`tools/ci/check-sys.py` and `tools/ci/check-docs.py`):

1. **`README.md` (required):** states the OS/ABI scope, supported guest ISAs, and composition interface.
2. **`files.cmake`:** appends the layer's Lisp files to `XSPE_LISP` (and may expose sub-area file lists when a board
   selects HLE vs MLE layers).
3. **No `machine.cmake`:** runnable boards belong in `src/sys/`, never in `src/os/`.
4. **No host-backend specifics:** no `XSPE_GPU`/`XSPE_HOST` CMake conditionals, no host-backend-named `.lisp` files,
   and no references to host graphics/compute API packages (`isa.vk`, `isa.spirv`, etc.).

## Composing from a machine

`cmake/machine.cmake` exports `XSPE_OS_DIR` (`${PROJECT_SOURCE_DIR}/src/os`) and the helper `xspe_os_dir(<out> <os>)`
for any 1-level or 2-level machine's `machine.cmake`:

```cmake
# Declarative load via src/files.cmake (loads src/os/<os>/files.cmake before sys/<machine>):
set(XSPE_MACHINE_OS horizon)

# Or resolve an OS layer directory explicitly in machine.cmake / files.cmake:
xspe_os_dir(xspe_horizon_dir horizon)
```

Machines that gate OS services on build mode (`XSPE_SERVICES` / `XSPE_HLE`) may also list `os/<os>` directly in
`XSPE_MACHINE_BASE`, `XSPE_MACHINE_SERVICE_AREAS`, or `XSPE_MACHINE_HLE_AREAS`.
