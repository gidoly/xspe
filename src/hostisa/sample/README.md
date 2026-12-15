<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/hostisa/sample` — Sample Host-Only Binding

Instructional template demonstrating how to write a host-only OS, driver, windowing, or submission binding under `src/hostisa/`.

## Strict placement boundary (`src/hostisa/` vs `src/isa/`)

> **IMPORTANT:** `src/hostisa/` is **strictly for host-only OS, platform, driver, windowing, and submission bindings that are NEVER guest ISAs**.
>
> If an architecture or command set can **ever** be used as a guest too, **it MUST go in [`src/isa/`](../../isa/README.md)** (not here), because `xspe` describes every ISA once in `src/isa/` and assigns guest/host roles at build time.

## Pattern shown here

- **Wire layouts & thunks (`sample.lisp`):** Declare host C ABI structs with `core:defkmd-struct` and platform boundary calls with `core:defhost` (paired with a C resolute under `tools/ctil/resolute/`).
- **Frame scheduler command ISA (`src/hostisa/<option>/<host>.lisp`):** Annotate each host command's `:kind` (`:issue`, `:wait`, `:poll`, `:sync`, `:work`), `:on`, `:fd`, `:reads`, `:writes`, `:gives`, `:takes`, and `:cost` via `defhostisa` / `defhostcmd` ([docs/hostisa.md](../../../docs/hostisa.md), [src/hostisa/README.md](../README.md)).
