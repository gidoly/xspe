# ISA.UCOM — NEC uCOM-4 4-bit Microcontroller Family

The `ISA.UCOM` module models the NEC uCOM-4 family of 4-bit microcontrollers, covering three closely related variants: `ucom43`, `ucom44`, and `ucom45`. These devices appear in a wide range of NEC-manufactured consumer electronics and are emulated in MAME under `src/devices/cpu/ucom4/`.

## Roles

Both guest and host roles are provided:

- **Guest** — `exec` (instruction execution), `asm` (compile-time assembler)
- **Host** — `enc` (encoding), `cost` (instruction cost)

No attached system is provided and no solver changes are required. See `src/isa/xtensa` for a comparable two-role ISA layout.

## References

- MAME `src/devices/cpu/ucom4/`: `ucom4.cpp`, `ucom4op.cpp`, `ucom4d.cpp`
- NEC uCOM-43/44/45 databooks (hardware manuals)

## Model Table

| Model   | ROM  | RAM   | Stack Depth | Attached Devices                    |
|---------|------|-------|-------------|-------------------------------------|
| `ucom43` | 2K   | 96×4  | 3-level     | `:ucom43 :timer :interrupt`         |
| `ucom44` | 1K   | 64×4  | 1-level     | —                                   |
| `ucom45` | 640  | 32×4  | 1-level     | —                                   |

## File Map

| File          | Purpose                          |
|---------------|----------------------------------|
| `model/`      | Model definitions per variant     |
| `state.lisp`  | Processor state definition         |
| `defuc.lisp`  | `DEFUC` macro and 16-bit normalized encoding builder |
| `alu.lisp`    | ALU operations                   |
| `mem.lisp`    | Memory access helpers            |
| `flow.lisp`   | Program flow / branching logic   |
| `io.lisp`     | I/O port modelling               |
| `exec.lisp`   | Guest execution semantics        |
| `asm.lisp`    | Guest assembler                  |
| `enc.lisp`    | Host encoding                    |
| `cost.lisp`   | Host instruction cost            |

## Key Architectural Rules

- **256-byte page-local PC wrap.** The program counter wraps within a 256-byte page boundary; `ucom-inc-pc` implements this increment with page-local rollover rather than a flat address space.
- **`skip` latch.** When a conditional instruction evaluates true, the `skip` latch is set. This causes the next 1- or 2-byte instruction to be skipped entirely, and forces `prev-op` to 0 during the skipped fetch, preventing side effects.
- **Consecutive `LI` suppression.** In a sequence of `LI` instructions, hardware executes only the first (`(prev-op & #xF0) != #x90`) and treats subsequent `LI`s as no-ops (used for table defaults).
- **Illegal opcodes.** Opcodes `#x1C` and `#x45` raise `:illegal`.
