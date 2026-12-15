# src/isa/m6502 — the MOS 6502 family

One description of the 6502 family. Each CPU is a model of it
(`model/<name>.lisp`, `XSPE_M6502_MODELS`) and an ISA of its own on the one
state `M6502`, as the MIPS models are. The description works in both roles:
as a guest (decoder, executor, step, run, assembler) and as a host
(encoders, isel tiles from the same semantics, a cost model from the cycle
counts).

## Models

| Model     | CPU                                  | Features                              |
|-----------|--------------------------------------|---------------------------------------|
| `mos6502` | MOS 6502 (NMOS)                       | `:nmos :undoc :decimal`              |
| `mos6507` | MOS 6507 (Atari 2600)                 | + `:a13 :no-int` (13 address lines, no IRQ/NMI) |
| `mos6510` | MOS 6510 (Commodore 64)               | + `:port`, P0-P5 at $00/$01          |
| `mos8500` | MOS 8500 (C64, HMOS)                  | as the 6510                           |
| `mos8502` | MOS 8502 (C128)                       | + `:port`, P0-P6                     |
| `rp2a03`  | Ricoh 2A03 (NES, NTSC)                | `:nmos :undoc`, no decimal mode      |
| `rp2a07`  | Ricoh 2A07 (NES, PAL)                 | as the 2A03                           |
| `w65c02s` | WDC W65C02S                           | `:cmos :decimal :bitops :wai-stp`    |
| `r65c02`  | Rockwell R65C02                       | `:cmos :decimal :bitops`             |
| `sy65c02` | Synertek SY65C02                      | `:cmos :decimal`                     |
| `g65sc02` | GTE G65SC02 (65SC02)                  | `:cmos :decimal` (NOP timings as the Synertek's, *unverified*) |
| `w65c816` | WDC W65C816S                          | `:c816 :decimal :wai-stp` (8/16-bit, 24-bit bus, native and emulation modes) |

The models can be loaded together. `DEFOP` (defop.lisp) defines an
operation once, for each loaded model that has its opcode. The differences
between models are `FEATURE-CASE` / `MODEL-VALUE` forms, resolved when the
body expands for its model. No model is tested at run time.

## Facts that the description gives

- **Every cycle is a bus access.** These macros make the cycles:
  `BUS-RD`, `BUS-WR`, `IO`, `FETCH` (cycle.lisp). Each one latches the
  interrupt poll (`IPOLL`) and counts `CYC`. They include the dummy reads
  and writes: the NMOS read-modify-write writes the old value back, the
  CMOS one reads it again, and the indexed modes read before the fix. A
  machine sees all of them through its bus.
- **The interrupt timing.**
  - The poll is latched at the start of each cycle.
  - A taken branch that does not cross a page does not poll in its last
    cycle.
  - An NMI can hijack a BRK or an IRQ.
  - The machine drives the IRQ, NMI and RESET lines (`m6502-irq`,
    `-nmi`, `-rst`). WAI, STP and JAM halt the CPU (`m6502-halt`).
- **Decimal mode** follows [DECIMAL]:
  - On NMOS, N, V and Z come from the binary sum.
  - On CMOS, the flags are valid and the instruction takes one cycle
    more.
  - On the 65C816 (`w65c816`), 8-bit and 16-bit decimal arithmetic have
    valid flags with no extra cycle [W65C816S].
  - The 2A03/2A07 have no decimal mode.
- **NMOS quirks.**
  - JMP ($xxFF) reads its high byte from $xx00.
  - The undocumented opcodes and the JAMs are included.
  - The unstable opcodes are named as unstable: ANE and LXA (their
    constant $EE is a `MODEL-CHOICE`), and SHA, SHX, SHY, TAS.
- **The 6510/8502 port.** $0000 is the direction register and $0001 the
  data register. On a read, the input pins come from `m6502-pin`, which
  the machine sets.
- **Cycle counts as facts.** cost.lisp gives the base cycles of each
  instruction and their extras (`:cross`, `:taken`, `:decimal`). The test
  `m6502_cycles` checks them against the interpreter for every opcode of
  every model.

## The bus

By default, memory is core's flat memory. A machine loads `bus.lisp`
(`XSPE_M6502_BUS=ON`) and defines `m6502-bus-read8`, `-write8`, `-peek8`
and `-idle`: its memory map, its I/O and its idle cycles.

## As a host

These parts exist:
- enc.lisp: run-time encoders, `<MODEL>-ENC/<INSN>`, and `m6502-emit`.
- cost.lisp: the price of a tile is its cycles.
- src/isel/m65.lisp: the host layer. Its tiles come from the semantics:
  an instruction with one register result or one store, whose flags are
  clobbers.
- `src/isel/m65.lisp` + `src/isel/pair.lisp`: the 6502→6502 pair (`tests/isel/m65.lisp`).

`-DXSPE_HOST=m6502` configures. No recompiler layer exists yet.

The pair name is `m65` (`XSPE_PAIR_NAME_m6502`).

## HLE / LLE

At this time, no behaviour is LLE-only. C64 and NES software uses the
undocumented opcodes and the dummy cycles, so both modes keep them.

## Not described yet

- **HuC6280.** No test data, and no copy of its manual on the build
  machine. Its extra instructions, MPR, block moves, the T flag and its
  speed modes need the manual's timings.
- **65CE02.** No source on the build machine.

## Sources

The keys are in docs/refs.md, "The 6502 family": [MCS6500], [64DOC],
[NMOS-NMS], [DECIMAL], [MOS6510], [MOS6507], [MOS8502], [NESDEV],
[W65C02S], [R65C02], [W65C816S], [SST65X02], [SST65816].

## Tests (tests/isa/m6502)

- `m6502_sem`: sample values per model.
- `m6502_prog`, `lower_m6502_prog`: an assembled program on every model.
- `m6502_enc`: the encoders.
- `m6502_cycles`: the cycle facts.
- `m6502_sst_<set>`: SingleStepTests, sampled, compared bus cycle by bus
  cycle (`6502`, `nes6502`, `wdc65c02`, `rockwell65c02`, `synertek65c02`,
  `65816e`, `65816n`). Requires `-DXSPE_M6502_SST=ON`.
- `isel_m65`: the pair's coverings, verified on random state.
