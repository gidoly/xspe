# `src/dev/gpu/nvgpu` — NVIDIA GPU Device Core

Shared GPU device definitions (`:dev.gpu.nvgpu`) factored out of `src/isa/sm53/` so Switch (`gm20b`) and Switch 2 (`ga10f`) host/channel/syncpoint/tiling primitives stand independently of any shader ISA (`sm53`, `sm86`, `cuda`) or host graphics backend.

## Contents

- `package.lisp`: `:dev.gpu.nvgpu` exports.
- `model/gm20b.lisp`, `model/ga10f.lisp`: GPU model declarations (`defmodel ... :family nvgpu :isa nvgpu :role :gpu`).
- `host.lisp`: GPFIFO entries, pushbuffer command headers, puller/syncpoint constants, and `nvgpu-model-*` / `mx-model-*` compile-time model helpers.
- `params.lisp`: GMMU virtual address space bounds (`+gmmu-pool+`, `+gmmu-views+`, `+gmmu-cover+`).
- `syncpt.lisp`: host1x syncpoints and channel allocation (`maxwell-syncpt-*`, `maxwell-channel-open`).
- `gob.lisp`: block-linear GOB layout and lane helpers (`mx-bl-offset`, `mx-bl-size`), including GM20B and T239/GA10F swizzles.
