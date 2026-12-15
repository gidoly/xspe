# src/isa/nv2a: the Xbox's GPU, the NVIDIA NV2A, as an ISA

The NV2A is the GPU of the original Xbox (a GeForce 3 derivative,
`PMC_BOOT_0` = `0x02A000A3`). Its 3D class is Kelvin (`NV097`, class
`0x97`). This area describes it as a guest GPU, as `src/isa/rsx` describes
the RSX:

* the MMIO register blocks (PMC, PBUS, PFIFO, PTIMER, PFB, PCRTC, PRAMDAC,
  PGRAPH, PRAMIN, the USER channel window) as read and write functions;
* the PFIFO DMA pusher: the push buffer words, the subchannel binding
  through RAMHT, the methods;
* the Kelvin methods as effects on the abstract graphics state
  (`src/core/gfx/gfx.lisp`);
* the vertex program (136 slots, MAC and ILU operations) as an ISA on the
  shading machine (`src/core/shade.lisp`), with its pair to SPIR-V
  (`src/isel/nv2aspv.lisp`);
* the register combiners and the fixed-function vertex path as semantics.

Package `ISA.NV2A` (uses `CL` and `CORE`). The sources of the facts are in
`docs/refs.md`: `[XEMU]` (read for facts), `[ENVYTOOLS]` (register and
method names, MIT), `[NV2AVSH]` (the vertex program's operations, public
domain).

## The bus contract

The machine (`src/sys/xbox`, the xbox-sys area) owns the bus, the CPU and
RAM. This area owns the GPU's state. The machine calls these functions:

| Function | Meaning |
|---|---|
| `(make-nv2a)` | a GPU at power on |
| `(nv2a-reset nv2a)` | the GPU's state at reset |
| `(nv2a-mmio-read nv2a offset size)` -> u32 | a read of the MMIO BAR. OFFSET is the byte offset from the BAR's base (`0xFD000000` on the Xbox), below `0x1000000`. SIZE is 1, 2 or 4 (bytes). The value is in the low bytes. |
| `(nv2a-mmio-write nv2a offset size value)` | a write of the MMIO BAR, the same arguments |
| `(nv2a-pusher-step nv2a budget)` -> u32 | run the PFIFO DMA pusher for at most BUDGET push buffer words. It returns the number of words it used. 0 means the pusher has no work or is stopped (suspended, waiting for a flip or for the CPU). |
| `(nv2a-irq nv2a)` -> 0 or 1 | the GPU's interrupt line: `PMC_INTR_0` and `PMC_INTR_EN_0` together |
| `(nv2a-vblank nv2a)` | the machine's vertical blank: sets `PCRTC_INTR_0` VBLANK |

The machine calls `nv2a-pusher-step` after a write of `DMA_PUT` (USER
window, `0x800040 + 0x10000 * channel`), and again while it returns a
nonzero count. The GPU never calls the CPU.

This area reads and writes guest RAM only through these functions. They
are declared `notinline` with empty bodies here; **the machine defines them
again** (the pattern of `rsx-event`, `src/isa/rsx/state.lisp`):

| Function | Meaning |
|---|---|
| `(nv2a-ram-read32 address)` -> u32 | the little-endian word at the guest physical ADDRESS |
| `(nv2a-ram-write32 address value)` | store a word at the guest physical ADDRESS |
| `(nv2a-ram-size)` -> u32 | the RAM's size in bytes (64 MiB or 128 MiB) |
| `(nv2a-clock-ns)` -> u64 | the guest time in nanoseconds; PTIMER counts from it at the NVPLL clock |
| `(nv2a-event nv2a kind)` | an event after a clear, a draw or a flip (`+nv2a-event-...+`); a presenter defines it again |

Addresses are physical. The GPU masks a DMA object's address with
`0x07FFFFFF` ([XEMU] `pfifo.c`, `pgraph.c`), as the Xbox's RAM is at
physical 0. PRAMIN (the 1 MiB of instance memory at MMIO `0x700000`) is a
store of this area, not guest RAM ([XEMU] `nv2a.c` keeps it apart; on the
hardware it is the top of video memory: *unverified*).

## Files

| File | Role |
|---|---|
| `package.lisp` | the package and its exports |
| `state.lisp` | the MMIO blocks and register names, the `nv2a` struct, the hooks |
| `mmio.lisp` | the BAR: each block's reads and writes, interrupts, vblank, PRAMIN, USER, reset |
| `format.lisp` | the texture, vertex and surface formats as `deftexfmt` rows (codes `#x19000`-`#x193FF`) |
| `defkel.lisp` | the Kelvin method table: `defmethod-kel`, `define-kel-registers`, `define-kel-unrun`, the enums |
| `kelvin.lisp` | the Kelvin (NV097) methods as effects on the abstract graphics state |
| `dispatch.lisp` | `kelvin-method`: a case generated from the table |
| `vp.lisp` | the vertex program: the MAC and ILU slots as ISAs on the shading machine, the interpreter, an assembler |
| `combine.lisp` | the register combiners (RC-STAGE/RC-FINAL) and texture shader stage helpers (bump env, color key, clip planes, dot reflect, shadow compare, polygon stipple) |
| `ffvp.lisp` | the fixed vertex path: skinning, texgen, texture matrices, lighting, fog, composite transform, point parameters |
| `pfifo.lisp` | the DMA pusher and puller, RAMHT, SET_OBJECT; `nv2a-assemble` for the tests |

## What is refused

A method the area does not describe is counted, and its name is said one
time (`nv2a-refused`). An MMIO block the area does not describe reads 0,
and its name is said one time.

The list:

- MMIO: the blocks PRMA, PVIDEO, PCOUNTER, PVPE, PTV, PRMFB, PRMVIO,
  PSTRAPS, PRMCIO and PRMDIO; PGRAPH RDI (the internal RAMs); a USER
  access to a channel that is not current or not in DMA mode.
- PFIFO: a handle with no valid RAMHT entry (after linear-probe search);
  a method below `0x100` that is not `SET_OBJECT` (`0x00`) or `SET_REFERENCE`
  (`0x50`); the methods of a class other than Kelvin (`0x97`), named by class.
- Kelvin: exclusive window clip mode (`SET_WINDOW_CLIP_TYPE` nonzero);
  a float depth buffer (`CONTROL0` `Z_FORMAT`); a depth bias on points or
  lines; YUV and float depth textures; a transform program or launch past
  slot 135 or a constant past 191; more than 65536 inline words in one draw;
  INLINE_ARRAY with no array enabled.
- The combiners: a pixel without a final combiner.
- The fixed vertex path: undocumented enum values in `SKIN_MODE`, `TEXGEN_*`,
  `FOG_GEN_MODE` or `FOG_MODE`.
- The vertex program has no run-time SPIR-V translator yet. The pair
  (`src/isel/nv2aspv.lisp`) covers MOV, ADD, MIN, MAX (MAC) and MOV, RCP,
  RSQ (ILU) with SPIR-V tiles; it names the other 13 operations.
