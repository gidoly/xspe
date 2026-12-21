# ARM (`src/isa/arm`)

Unified ARM architecture description covering both AArch32 (`a32/`, package `:isa.a32`) and AArch64 (`a64/`, package `:isa.a64`).

Every ARM processor implements one of three execution-state profiles, selected per machine via `XSPE_ARM_MODES` in `machine.cmake`:

- **32-bit ARM only (`a32`)**: ARMv3 through ARMv7-A cores (3DO ARM60, Dreamcast AICA ARM7DI, GBA ARM7TDMI, NDS ARM946E-S / ARM7TDMI, 3DS ARM11 MPCore, PS Vita Cortex-A9, N-Gage, Zeebo).
- **32-bit + 64-bit ARM (`a32 a64`)**: ARMv8-A cores supporting both AArch32 and AArch64 execution states (Switch Cortex-A57, plus ARM7TDMI BPMP and Cortex-A9 ADSP in LLE).
- **64-bit ARM only (`a64`)**: AArch64-only cores (Switch 2 Cortex-A78C, Android arm64, iOS).

`src/isa/arm/cpuhost.cmake` declares `a64` as a CPU host (`XSPE_HOST=a64`) via `XSPE_CPU_HOST_NAMES`, keeping host auto-detection, host feature probing, and `a64` recompiler/isel pairs intact.

See [a32/README.md](a32/README.md) for AArch32 (A32/T32/T16) details and [a64/README.md](a64/README.md) for AArch64 (A64) details.
