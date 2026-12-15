<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/gpu/sample` — Sample GPU Device

Instructional template showing how to model a reusable GPU device block under `src/dev/gpu/`.

## Modeling rules

- **Layout & package:** Declare `:dev.gpu.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Abstract `core:gfx` state only:** Target the shared abstract graphics machine in [src/core/gfx/gfx.lisp](../../../core/gfx/gfx.lisp) (`make-gfx`, `gfx-ref`, `gfx-clear`, `gfx-draw`, `gfx-flip`; see [docs/gfx.md](../../../../docs/gfx.md)).
- **Zero host-backend APIs:** Never reference `isa.vk`, `isa.spirv`, `isa.dx12`, `isa.dxil`, `isa.mtl`, `hostisa.*`, or branch on `XSPE_GPU`. Shared presenters ([src/present/README.md](../../../present/README.md)) and `grv` RVSDG lowering handle every host backend uniformly.
- **Shader ISAs:** Programmable GPU shader/command ISAs live in `src/isa/`, while register-driven GPU device blocks live here.
