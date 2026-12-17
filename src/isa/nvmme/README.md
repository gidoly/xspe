# src/isa/nvmme — NVIDIA Macro Unit

Unifies NVIDIA's two GPU macro unit generations as selectable models of a single `nvmme` ISA (`XSPE_NVMME_MODEL`):

- **`mme`** (`model/mme.lisp`): 32-bit Maxwell macro unit (GM20B, Tegra X1). Single-ALU 32-bit words, 8 GPRs (`r0`–`r7`), 1-instruction branch delay slot.
- **`mme2`** (`model/mme2.lisp`): 96-bit Turing+ macro unit (TU104 / GA10F, Tegra239). Dual-ALU 96-bit bundles, 24 GPRs, 3 KiW data RAM, loops, and hardware barriers.

## Files

- `files.cmake`: model discovery (`XSPE_NVMME_MODEL`, default `mme`) and explicit per-model file lists `XSPE_NVMME_MME` and `XSPE_NVMME_MME2`.
- `package.lisp`: `:isa.nvmme` exports plus compile-time `nvmme-model-case`, `nvmme-model-has`, and `nvmme-model-value`.
- `nvmme.lisp`: unified `make-nvmme`, `nvmme-decode`, `nvmme-execute`, `nvmme-start`, `nvmme-step`, `nvmme-run`, `nvmme-pause`, and `nvmme-resume`.
- `mme-*.lisp`: Maxwell 32-bit MME state, instructions, and execution.
- `mme2-*.lisp`, `gen/mme2-enc.lisp`: Turing+ 96-bit MME2 encodings, state, instructions, and execution.

## Status

Slice 1 introduces `src/isa/nvmme/` and its per-model unit tests while keeping `src/isa/mme/` and `src/isa/mme2/` intact until callers (`sm53`, `nx`, `ounce`) migrate.
