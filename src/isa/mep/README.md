# Toshiba MeP (`src/isa/mep`, package `ISA.MEP`)

Guest and host ISA description of the Toshiba MeP (Media embedded Processor,
32-bit RISC core with 16-bit and 32-bit little-endian encodings, as used in the
PlayStation Vita F00D security processor).

## Model

* `mepc4` (`src/isa/mep/model/mepc4.lisp`): 32-bit little-endian MeP-c4 core
  with 16 general-purpose registers (`r0`–`r15`, aliases `$tp`=`r13`,
  `$gp`=`r14`, `$sp`=`r15`, no hard-wired zero register), 32 control registers
  (`$pc`, `$lp`, `$sar`, `$rpb`, `$rpe`, `$rpc`, `$hi`, `$lo`, `$mb0`–`$me1`,
  `$psw`, `$epc`, `$exc`, `$cfg`, `$npc`, `$dbg`, `$depc`, `$opt`, `$rcfg`,
  `$ccfg`), hardware `repeat`/`erepeat` loop registers, and control bus
  (`ldcb`/`stcb`).

## Encodings

Every MeP instruction starts with a 16-bit little-endian halfword `hw`:
* `maj = hw[15:12]` in `0x0..0xB`: 16-bit (2-byte) instruction, decoded as
  unified 32-bit word `(hw << 16)`.
* `maj = hw[15:12]` in `0xC..0xF`: 32-bit (4-byte) instruction followed by a
  second 16-bit little-endian halfword `ext`, decoded as `(hw << 16) | ext`.

## Instruction coverage

* **ALU & shifts (`alu.lisp`)**: `mov`, `mov_i8`, `mov_i16`, `movu_i16`, `movh`,
  `movu_i24`, `add_i6`, `add3`, `add3_sp`, `add3_i16`, `sub`, `neg`, `abs`,
  `and`, `or`, `xor`, `nor`, `and3`, `or3`, `xor3`, `sll`, `srl`, `sra`,
  `sll_i5`, `srl_i5`, `sra_i5`, `sll3_i5`, `sl1ad3`, `sl2ad3`, `slt3_r`,
  `sltu3_r`, `slt3_i5`, `sltu3_i5`, `slt3_i16`, `sltu3_i16`, `extb`, `exth`,
  `extub`, `extuh`, `ssarb`, `mul`, `mulu`, `mulr`, `mulru`, `div`, `divu`,
  plus DSP/saturating/min/max/ave/madd/clip ops (marked `UNVERIFIED` pending
  hardware verification).
* **Memory & bit-memory (`mem.lisp`)**: `lb`, `lbu`, `lh`, `lhu`, `lw`, `sb`,
  `sh`, `sw` (register indirect `(rm)`, SP-relative, TP-relative, 16-bit
  displacement `disp16(rm)`, and 24-bit absolute), plus `bsetm`, `bclrm`,
  `bnotm`, `btstm`, `tas`.
* **Control flow (`flow.lisp`)**: `bra`, `beqz`, `bnez`, `beqi`, `bnei`, `beq`,
  `bne`, `blti`, `bgei`, `bsr`, `bsr_24`, `jmp_r`, `jmp_24`, `jsr`, `ret`,
  `reti`, `dret` (`UNVERIFIED`), `repeat`, `erepeat`.
* **Control & system (`ctrl.lisp`)**: `ldc`, `stc`, `ldcb`, `stcb`, `di`, `ei`,
  `swi`, `halt`, `brk` (`break`), `dbreak` (`UNVERIFIED`), `sleep`, `syncm`,
  `cache` (`UNVERIFIED`).

## Host role

`src/isel/mep.lisp` automatically extracts MeP host tiles directly from `defmep`
semantics via `insn-host` / `insn-tiles` (no per-pair hand-written rules) and
prices them through `mep-insn-cost-units` (`core:cost`).
