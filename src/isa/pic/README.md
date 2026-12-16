<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/isa/pic` — Microchip PIC 14-bit (Mid-Range & Enhanced Mid-Range)

Standalone guest ISA description for the Microchip **PIC16** 14-bit Harvard microcontroller family (`:isa.pic`, model `pic16`), covering Mid-Range and Enhanced Mid-Range instructions stored in 16-bit little-endian words (bits `13..0`), grounded in `[PICMID]` and `[PICENH]`.

## Architecture Summary

- **State & Memory (`state.lisp`)**: 8-bit `W`, `STATUS` (`IRP`, `RP1:RP0`, `nTO`, `nPD`, `Z`, `DC`, `C`), 15-bit `PC`/`NPC`, `PCLATH`, `FSR`, `BSR`, `INTCON`, 512 bytes of 4-bank RAM with mirrored SFRs (`INDF`, `PCL`, `STATUS`, `FSR`, `BSR`, `PCLATH`, `INTCON`) and `0x70..0x7F` common RAM, 16-level hardware return stack, and instruction `skip` latch.
- **Instructions (`alu.lisp`, `bit.lisp`, `flow.lisp`)**: All 46 Mid-Range + Enhanced Mid-Range 14-bit opcodes: byte-oriented (`MOVWF`, `CLRW`, `CLRF`, `SUBWF`, `DECF`, `IORWF`, `ANDWF`, `XORWF`, `ADDWF`, `MOVF`, `COMF`, `INCF`, `DECFSZ`, `RRF`, `RLF`, `SWAPF`, `INCFSZ`), enhanced shifts/carry (`LSLF`, `LSRF`, `ASRF`, `SUBWFB`, `ADDWFC`), bit ops (`BCF`, `BSF`, `BTFSC`, `BTFSS`), literals (`MOVLW`, `IORLW`, `ANDLW`, `XORLW`, `SUBLW`, `ADDLW`), and flow/control (`NOP`, `RESET`, `RETURN`, `RETFIE`, `CALLW`, `BRW`, `MOVLB`, `SLEEP`, `CLRWDT`, `CALL`, `GOTO`, `MOVLP`, `BRA`, `RETLW`).
