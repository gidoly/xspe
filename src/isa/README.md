<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Instruction Set Architectures (`src/isa`)

`src/isa/` holds **single-source, declarative instruction set descriptions** read by the generalized solver (`src/isel/`, `src/rec/`), interpreters, assemblers, and encoders ([docs/isa.md](../../docs/isa.md)).

## Placement rule: `src/isa/` vs `src/hostisa/`

**ANY ISA that can ever be used as a guest belongs in `src/isa/`** — even if it is also used as a host (for example `x86`, `a64`, `rv64`, `vk`, `spirv`, `dxil`, `mtl`, `rdna`, `i915`, `adreno`, `cuda`, `voodoo`).

- *Guest* and *host* are build-time roles assigned to a single description, not separate copies.
- `src/hostisa/` ([src/hostisa/README.md](../hostisa/README.md), [docs/hostisa.md](../../docs/hostisa.md)) is strictly reserved for **host-only** OS, platform, driver, windowing, wait, and submission bindings that are **never** guest ISAs.

## Instructional sample

- [`src/isa/sample/`](sample/README.md) provides a minimal, self-contained template (`files.cmake`, `package.lisp`, `sample.lisp`) demonstrating `defisa`, `defstruct` state, `defregs`, `defexceptions`, `defcontrol`, `defmem`, `definsn`, `define-decoder`, and `define-executor` in the normalized vocabulary ([docs/norm.md](../../docs/norm.md)).
- [`src/isa/rv64/`](rv64/README.md) is the full buildable reference example covering both guest and host roles.
