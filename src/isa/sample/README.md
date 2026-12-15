<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/isa/sample` — Sample ISA Description

Instructional template demonstrating how to define an ISA once in `src/isa/` for both the interpreter and the generalized solver (`src/isel/`, `src/rec/`).

## Key rules

- **Guest placement rule:** **ANY ISA that can ever be used as a guest belongs in `src/isa/`** (even if it is also used as a host). Host-only OS/driver/windowing/submission bindings that are never guest ISAs belong in [src/hostisa/README.md](../../hostisa/README.md).
- **One declarative description:** `defisa`, `defstruct` state, `defregs`, `defexceptions`, `defcontrol`, `defmem`, `definsn`, `define-decoder`, and `define-executor` ([src/isa/README.md](../README.md), [docs/isa.md](../../../docs/isa.md), [docs/norm.md](../../../docs/norm.md)).
- **No `cpuhost.cmake` here:** This sample is not wired into `XSPE_HOSTS` or any machine; it exists as an instructional template.
