<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Intel IXP Network Processor (`ISA.IXP`)

Guest ISA description for the **Intel IXP2400 / IXP2800 Microengine v2** (`:isa.ixp`, models `ixp2400` and `ixp2800`, default `ixp2800`), a 40-bit big-endian multi-threaded packet-processing core (`[IXP2400-PRM]`, `[IXP2800-HRM]`, `[IXP-CODING]`).

## Files

| File | Role |
|---|---|
| `files.cmake` | CMake source list and `XSPE_IXP_MODEL` (`ixp2400`, `ixp2800`) |
| `package.lisp` | `:isa.ixp` package exports |
| `model/ixp2400.lisp` | `ixp2400` model (8 MEs, 8 contexts/ME, 40-bit control store) |
| `model/ixp2800.lisp` | `ixp2800` model (16 MEs, 8 contexts/ME, 40-bit control store) |
| `state.lisp` | 8-context state, Bank A/B GPRs, transfer regs, NN ring, Local Memory, 16-entry CAM, CRC/mul, memory windows |
| `sem.lisp` | `immed`/`immed_w0`/`immed_w1`/`immed_byte`, `alu_shf`, `ld_field`, `mul_32x32`, CAM, CRC, LMEM, SRAM/DRAM transfers, NN FIFO, branches, and `ctx_arb` |

## Refused

| Name | What | Why |
|---|---|---|
| `:no-public-encoding` | 40-bit raw microword binary encoding, decoder, and host emitter | The exact bit-field assignments inside the 40-bit Microengine v2 microword are proprietary to `[IXP2400-PRM]` and the Intel IXA SDK toolchain (`uasm`/`ucld`). Following `src/isa/tpu`, each documented operation is expressed semantically as a lowerable function. |
| `:pipeline-timing` | Cycle-accurate 6-stage pipeline stalls and bypass hazards | Execution timing is outside the functional semantics. |
| `:hash-unit` | Shared 48/64/128-bit hardware hash engine polynomial tables | Polynomial matrix configuration details are omitted. |
| `:msf-media` | Media Switch Fabric receive/transmit FIFO bus timing | Off-engine bus arbitration is outside single-ME ISA semantics. |

## Our choices

- Memories (`Scratchpad` at `+scratch-base+` `#x00000000`, `SRAM` at `+sram-base+` `#x01000000`, and `DRAM` at `+dram-base+` `#x04000000`) live in core's 28-bit big-endian address space (`defmem ixp :order :be :addr-width 32 :space 28`).
- Bank A (`+bank-a+`) and Bank B (`+bank-b+`) each hold 128 32-bit GPRs (16 context-relative registers per thread in `+addr-rel+` mode, or 0..127 in `+addr-abs+` mode).
- `ixp-ctx-arb` implements non-preemptive round-robin scheduling over the 8 hardware contexts gated by 16-bit per-context signal and wait masks (`ctx-sig`, `ctx-wait`).
