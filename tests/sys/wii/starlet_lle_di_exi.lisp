;;;; starlet_lle_di_exi.lisp - Wii LLE Slice 10: Starlet DI readback & EXI (0D806800h/0D006800h) routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; Vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x00 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x04 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)
(starlet-sram-write32 #x18 #xEAFFFFFE) ; IRQ   -> B .
(starlet-sram-write32 #x1C #xEAFFFFFE) ; FIQ   -> B .

;; Main Starlet ARM926EJ-S program at FFFF0020h:
;; Phase 1: Write DI_CMDBUF0..2, DI_MAR, DI_LENGTH via 0D806000h and read back via 0D806000h & 0D006000h.
;; Phase 2: Write EXI0 CSR/DATA via 0D806800h and read back via 0D806800h & 0D006800h mirror.
(starlet-sram-write32 #x20 #xE59FA0D8) ; LDR R10, =0D806000h (DI_BASE)
(starlet-sram-write32 #x24 #xE59FB0D8) ; LDR R11, =0D006000h (DI_MIRROR)
(starlet-sram-write32 #x28 #xE59FC0D8) ; LDR R12, =0D806800h (EXI_BASE)
(starlet-sram-write32 #x2C #xE59F90D8) ; LDR R9,  =0D006800h (EXI_MIRROR)
(starlet-sram-write32 #x30 #xE59F80F4) ; LDR R8,  =0D400400h (SRAM_OUT)
(starlet-sram-write32 #x34 #xE59F00D4) ; LDR R0,  =A8000000h (DI_CMDBUF0)
(starlet-sram-write32 #x38 #xE58A0008) ; STR R0,  [R10, #0x08]
(starlet-sram-write32 #x3C #xE59F00D0) ; LDR R0,  =00012340h (DI_CMDBUF1)
(starlet-sram-write32 #x40 #xE58A000C) ; STR R0,  [R10, #0x0C]
(starlet-sram-write32 #x44 #xE59F00CC) ; LDR R0,  =00008000h (DI_CMDBUF2)
(starlet-sram-write32 #x48 #xE58A0010) ; STR R0,  [R10, #0x10]
(starlet-sram-write32 #x4C #xE59F00C8) ; LDR R0,  =00020000h (DI_MAR)
(starlet-sram-write32 #x50 #xE58A0014) ; STR R0,  [R10, #0x14]
(starlet-sram-write32 #x54 #xE59F00C4) ; LDR R0,  =00000800h (DI_LENGTH)
(starlet-sram-write32 #x58 #xE58A0018) ; STR R0,  [R10, #0x18]
(starlet-sram-write32 #x5C #xE59A1008) ; LDR R1,  [R10, #0x08] (DI_CMDBUF0)
(starlet-sram-write32 #x60 #xE59A200C) ; LDR R2,  [R10, #0x0C] (DI_CMDBUF1)
(starlet-sram-write32 #x64 #xE59A3010) ; LDR R3,  [R10, #0x10] (DI_CMDBUF2)
(starlet-sram-write32 #x68 #xE59B4014) ; LDR R4,  [R11, #0x14] (DI_MAR mirror)
(starlet-sram-write32 #x6C #xE59B5018) ; LDR R5,  [R11, #0x18] (DI_LENGTH mirror)
(starlet-sram-write32 #x70 #xE59F00AC) ; LDR R0,  =00000030h (EXI0 CSR: CLK=3)
(starlet-sram-write32 #x74 #xE58C0000) ; STR R0,  [R12, #0x00]
(starlet-sram-write32 #x78 #xE59F00A8) ; LDR R0,  =12345678h (EXI0 DATA)
(starlet-sram-write32 #x7C #xE58C0010) ; STR R0,  [R12, #0x10]
(starlet-sram-write32 #x80 #xE59C6000) ; LDR R6,  [R12, #0x00] (EXI0 CSR)
(starlet-sram-write32 #x84 #xE5997010) ; LDR R7,  [R9,  #0x10] (EXI0 DATA mirror)
(starlet-sram-write32 #x88 #xE5990000) ; LDR R0,  [R9,  #0x00] (EXI0 CSR mirror)
(starlet-sram-write32 #x8C #xE5880000) ; STR R0,  [R8,  #0x00] (SRAM_OUT)
(starlet-sram-write32 #x90 #xEAFFFFFE) ; B .

;; Literal pool at FFFF0100h:
(starlet-sram-write32 #x100 #x0D806000) ; DI_BASE
(starlet-sram-write32 #x104 #x0D006000) ; DI_MIRROR
(starlet-sram-write32 #x108 #x0D806800) ; EXI_BASE
(starlet-sram-write32 #x10C #x0D006800) ; EXI_MIRROR
(starlet-sram-write32 #x110 #xA8000000) ; DI_CMDBUF0
(starlet-sram-write32 #x114 #x00012340) ; DI_CMDBUF1
(starlet-sram-write32 #x118 #x00008000) ; DI_CMDBUF2
(starlet-sram-write32 #x11C #x00020000) ; DI_MAR
(starlet-sram-write32 #x120 #x00000800) ; DI_LENGTH
(starlet-sram-write32 #x124 #x00000030) ; EXI0_CSR
(starlet-sram-write32 #x128 #x12345678) ; EXI0_DATA
(starlet-sram-write32 #x12C #x0D400400) ; SRAM_OUT

(starlet-step 35)

(format t "di: cmd ~8,'0X ~8,'0X ~8,'0X mar ~8,'0X len ~8,'0X~%"
        (aref (arm-r *starlet*) 1)
        (aref (arm-r *starlet*) 2)
        (aref (arm-r *starlet*) 3)
        (aref (arm-r *starlet*) 4)
        (aref (arm-r *starlet*) 5))
(format t "exi: csr ~8,'0X/~8,'0X data ~8,'0X~%"
        (aref (arm-r *starlet*) 6)
        (starlet-sram-read32 #x400)
        (aref (arm-r *starlet*) 7))
(format t "err: starlet-unmapped ~D gc-unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*gc-unmapped* sys.gc::*io-unknown-count*)
