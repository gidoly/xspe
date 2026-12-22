;;;; live_arm11_all_exc_thumb_arm9_mpu_tcm_batch106.lisp - 3DS (CTR) LLE Batch 106:
;;;;   Live Dual-CPU ARM11 Core 0 + ARM946E-S via lle-step:
;;;;   1) ARM11 Core 0 Live High-Vector Exception Suite (HIVECS #xFFFF0000 -> PA #x1FFF4000)
;;;;      + Thumb-1 Interworking:
;;;;      - L1/L2 4 KiB Small-Page VMSA MMU maps VA #xFFFF0000 -> PA #x1FFF4000 (HIVECS) and
;;;;        VA #xD1000000 -> PA #x20100000 in Domain 1 (initially No Access, DACR=#x00000001).
;;;;      - Installs live HIVECS handlers for UND (+0x04), SVC (+0x08), PABT (+0x0C), DABT (+0x10).
;;;;      - Triggers & recovers cleanly from:
;;;;        * Live UND (UDF #0, #xE7F000F0 -> mode #x1B, SPSR=#xDF, LR=pc+4, MOVS pc, lr).
;;;;        * Live SVC #0x66 (#xEF000066 -> mode #x13, SPSR=#xDF, LR=pc+4, r0 += #x66, MOVS pc, lr).
;;;;        * Live PABT (BKPT #0x16, #xE1200176 -> mode #x17, SPSR=#xDF, LR=pc+4, MOVS pc, lr).
;;;;        * Live DABT (Domain 1 fault at VA #xD1000040 -> DFSR=#x0000001B, DFAR=#xD1000040,
;;;;          mode #x17, SPSR=#xDF, LR=pc+8; handler upgrades DACR=#x05 + TLBIALL and retries
;;;;          via SUBS pc, lr, #8 -> loads #x106AA111).
;;;;      - Calls ARM11 Thumb-1 subroutine via BLX (#x1FF80701): PUSH {r4, r5} / MOVS / ADDS /
;;;;        LSLS / EORS / POP {r4, r5} / BX lr -> #x0009C566, verifying callee-saved r4/r5 and
;;;;        clean return to System mode (CPSR & #x3F == #x1F, T=0).
;;;;   2) ARM946E-S Live CP15 MPU Region Config (c6, c0..c7) + ITCM (#x00000000) & DTCM (#xFFF00000)
;;;;      + Boot9 RO (#xFFFF0000) Protection + SWI #0x96 + Thumb-1 Helper:
;;;;      - Configures all 8 CP15 MPU regions (c6, c0..c7) with Extended Data/Inst AP=#x53333333
;;;;        (Regions 0..6 RW=3, Region 7 Boot9 64 KiB Priv-RO=5) and enables MPU + ITCM + DTCM +
;;;;        HIVECS (SCTLR=#x00052079).
;;;;      - Verifies ITCM mirror (#x01FFA000 <-> #x00002000) and DTCM (#xFFF00000, #xFFF00100) R/W.
;;;;      - Verifies Boot9 RO (#xFFFF0040 == #xB0079106): write attempt triggers live ARM9 MPU RO
;;;;        DABT (+0x10 -> mode #x17, SPSR=#xDF, LR=pc+8, skipped via SUBS pc, lr, #4) and Boot9
;;;;        remains unmodified.
;;;;      - Executes live ARM9 SWI #0x96 (+0x08 -> mode #x13, SPSR=#xDF, LR=pc+4, r0 += #x96) and
;;;;        live ARM9 Thumb-1 helper via BLX (#x00000A01, PUSH/ADDS/LSLS/EORS/POP on DTCM stack,
;;;;        BX lr -> #x00031696).
;;;;   3) Bidirectional PXI Handshake & Clean Final State:
;;;;      - ARM11 kicks ARM9 via PXI11->9 + PXI_SYNC11 (IRQ9 #12); ARM9 replies with ACK #x1060ACE9
;;;;        and combined summary digest (#xB96EE317) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50).
;;;;      - ARM11 verifies ACK and digest on-CPU; both CPUs park cleanly with *lle-fault* == 0,
;;;;        arm-irq-line == 0, IRQ9_IF == 0, GICC_IAR == 1023, and *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*)
         (type u8 *emit-arm9*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)
(defparameter *emit-arm9* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-core-id (id core)
  (declare (type u32 id) (type u8 core))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8))
         (tmask (ash 1 core)))
    (declare (type u32 word bit tw tb tmask))
    (setq *bus-master* (arm11-core-master core))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (when (>= id 32)
      (lle-write32 0 (+ #x17E01800 tw)
                   (logior (lle-read32 0 (+ #x17E01800 tw)) (ash tmask tb))))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (setq *bus-master* 0))
  nil)

;;; ---- A32 Emitters --------------------------------------------------------

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (lle-phys-write32 *emit-arm9* *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-b (target)
  (declare (type u32 target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior #xEA000000 imm24)))
  nil)

(defun emit-blx-r (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF30 (logand rm #xF)))
  nil)

(defun emit-mcr-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-mrc-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE100F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-mrs-spsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE14F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-msr-cpsr-f-zero ()
  (emit-w #xE328F000)
  nil)

(defun emit-swi (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF)))
  nil)

(defun emit-bkpt (imm16)
  (declare (type u32 imm16))
  (emit-w (logior #xE1200070
                  (ash (logand (ash imm16 -4) #xFFF) 8)
                  (logand imm16 #xF)))
  nil)

(defun emit-wfi ()
  (emit-w #xE320F003)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

;;; ---- Main Batch 106 Live Dual-CPU Hardware Test --------------------------

(defun test-live-arm11-all-exc-thumb-arm9-mpu-tcm-batch106 ()
  (lle-reset)
  (let ((u0            *lle-unmapped*)
        (insns11-0     *lle-insns*)
        (insns9-0      *lle-arm9-insns*)
        (ttbr0         #x20000000)
        (l2-vec        #x20004000)
        (l2-dom1       #x20005000)
        (page-a-pa     #x20100000)
        (page-a-va     #xD1000000)
        (a11-base      #x1FF80000)
        (a11-lit       #x1FF80500)
        (a11-thumb     #x1FF80700)
        (log11-pa      #x1FF81000)
        (a9-base       #x00000100)
        (a9-lit        #x00000500)
        (a9-swi-hdlr   #x00000800)
        (a9-dabt-hdlr  #x00000900)
        (a9-thumb      #x00000A00)
        (log9-pa       #x08001000)
        (a11-und-pc    0)
        (a11-svc-pc    0)
        (a11-pabt-pc   0)
        (a11-dabt-pc   0)
        (a11-park      0)
        (a9-dabt-pc    0)
        (a9-swi-pc     0)
        (a9-park       0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec l2-dom1 page-a-pa page-a-va
                   a11-base a11-lit a11-thumb log11-pa
                   a9-base a9-lit a9-swi-hdlr a9-dabt-hdlr a9-thumb log9-pa
                   a11-und-pc a11-svc-pc a11-pabt-pc a11-dabt-pc a11-park
                   a9-dabt-pc a9-swi-pc a9-park))

    ;; 1) Enable MPCore GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller (enable #12 = PXI_SYNC11) & ARM9 PXI FIFO/SYNC
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (ash 1 12))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, backing page, logs, and DTCM scratchpad
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range page-a-pa #x1000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ log11-pa (* i 4)) 0))
    (dotimes (i 32)
      (lle-phys-write32 1 (+ log9-pa (* i 4)) 0))
    (lle-phys-write32 0 (+ page-a-pa #x40) #x106AA111)

    ;; 4) Build ARM11 VMSA L1 + L2 4 KiB Small Page Tables:
    ;;    - AXI WRAM (#x1FF): Dom 0, AP=3 (#x1FF00C02)
    ;;    - FCRAM (#x200..#x201), PXI (#x101), GIC (#x17E): Dom 0, AP=1 (#x...00402)
    ;;    - #xFFF -> L2 l2-vec  (Dom 0) -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1, Small Page)
    ;;    - #xD10 -> L2 l2-dom1 (Dom 1) -> entry 0:    VA #xD1000000 -> PA #x20100000 (AP=3, Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x201 2)) #x20100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #xD10 2)) (logior l2-dom1 (ash 1 5) 1))
    (lle-phys-write32 0 (+ l2-vec  (ash #xF0 2)) (logior #x1FFF4000 #x12))
    (lle-phys-write32 0 (+ l2-dom1 (ash 0    2)) (logior page-a-pa #x32))

    ;; 5) Assemble ARM11 High Vector Table at PA #x1FFF4000 (mapped to VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* #x1FFF4300)
    (setq *emit-pc* #x1FFF4004) (emit-b #x1FFF4040) ; UND  -> #xFFFF0040
    (setq *emit-pc* #x1FFF4008) (emit-b #x1FFF40A0) ; SVC  -> #xFFFF00A0
    (setq *emit-pc* #x1FFF400C) (emit-b #x1FFF4100) ; PABT -> #xFFFF0100
    (setq *emit-pc* #x1FFF4010) (emit-b #x1FFF4160) ; DABT -> #xFFFF0160

    ;; ARM11 UND Handler at PA #x1FFF4040 (VA #xFFFF0040)
    (setq *emit-pc* #x1FFF4040)
    (emit-w #xE92D000F)              ; STMFD sp!, {r0-r3}
    (emit-w #xE51E0004)              ; LDR r0, [lr, #-4] -> faulting UDF opcode
    (emit-mrs-spsr 1)                ; r1 = SPSR_und (#x000000DF)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)          ; r2 = #x1B (UND mode)
    (emit-lit 3 log11-pa)
    (emit-str 0 3 #x00)              ; log11[0x00] = #xE7F000F0
    (emit-str 1 3 #x04)              ; log11[0x04] = #x000000DF
    (emit-str 14 3 #x08)             ; log11[0x08] = a11-und-pc + 4
    (emit-str 2 3 #x0C)              ; log11[0x0C] = #x0000001B
    (emit-w #xE8BD000F)              ; LDMFD sp!, {r0-r3}
    (emit-w #xE1B0F00E)              ; MOVS pc, lr

    ;; ARM11 SVC Handler at PA #x1FFF40A0 (VA #xFFFF00A0)
    (setq *emit-pc* #x1FFF40A0)
    (emit-w #xE92D001E)              ; STMFD sp!, {r1-r4}
    (emit-w #xE51E1004)              ; LDR r1, [lr, #-4] -> SVC #0x66
    (emit-and-imm 1 1 #xFF)          ; r1 = #x66
    (emit-mrs-spsr 2)                ; r2 = SPSR_svc (#x000000DF)
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)          ; r3 = #x13 (SVC mode)
    (emit-lit 4 log11-pa)
    (emit-str 1 4 #x10)              ; log11[0x10] = #x00000066
    (emit-str 2 4 #x14)              ; log11[0x14] = #x000000DF
    (emit-str 14 4 #x18)             ; log11[0x18] = a11-svc-pc + 4
    (emit-str 3 4 #x1C)              ; log11[0x1C] = #x00000013
    (emit-add-imm 0 0 #x66)          ; r0 = #x10650000 + #x66 = #x10650066
    (emit-w #xE8BD001E)              ; LDMFD sp!, {r1-r4}
    (emit-w #xE1B0F00E)              ; MOVS pc, lr

    ;; ARM11 PABT Handler at PA #x1FFF4100 (VA #xFFFF0100)
    (setq *emit-pc* #x1FFF4100)
    (emit-w #xE92D000F)              ; STMFD sp!, {r0-r3}
    (emit-w #xE51E0004)              ; LDR r0, [lr, #-4] -> BKPT #0x16 (#xE1200176)
    (emit-mrs-spsr 1)                ; r1 = SPSR_abt (#x000000DF)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)          ; r2 = #x17 (ABT mode)
    (emit-lit 3 log11-pa)
    (emit-str 0 3 #x24)              ; log11[0x24] = #xE1200176
    (emit-str 1 3 #x28)              ; log11[0x28] = #x000000DF
    (emit-str 14 3 #x2C)             ; log11[0x2C] = a11-pabt-pc + 4
    (emit-str 2 3 #x30)              ; log11[0x30] = #x00000017
    (emit-w #xE8BD000F)              ; LDMFD sp!, {r0-r3}
    (emit-w #xE1B0F00E)              ; MOVS pc, lr

    ;; ARM11 DABT Handler at PA #x1FFF4160 (VA #xFFFF0160)
    (setq *emit-pc* #x1FFF4160)
    (emit-w #xE92D003F)              ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 0)           ; r0 = DFSR (#x0000001B, Dom1 Page Domain Read)
    (emit-mrc-p15 1 6 0 0)           ; r1 = DFAR (#xD1000040)
    (emit-mrs-spsr 2)                ; r2 = SPSR_abt (#x000000DF)
    (emit-mrs-cpsr 4)
    (emit-and-imm 4 4 #x1F)          ; r4 = #x17 (ABT mode)
    (emit-lit 3 log11-pa)
    (emit-str 0 3 #x34)              ; log11[0x34] = #x0000001B
    (emit-str 1 3 #x38)              ; log11[0x38] = #xD1000040
    (emit-str 2 3 #x3C)              ; log11[0x3C] = #x000000DF
    (emit-str 14 3 #x40)             ; log11[0x40] = a11-dabt-pc + 8
    (emit-str 4 3 #x44)              ; log11[0x44] = #x00000017
    (emit-mov 5 #x05)                ; Dom0=Client(01), Dom1=Client(01)
    (emit-mcr-p15 5 3 0 0)           ; DACR = #x00000005
    (emit-mov 5 0)
    (emit-mcr-p15 5 8 7 0)           ; TLBIALL
    (emit-w #xE8BD003F)              ; LDMFD sp!, {r0-r5}
    (emit-w #xE25EF008)              ; SUBS pc, lr, #8 (retry faulting LDR)

    ;; 6) Assemble ARM11 Thumb-1 Interworking Subroutine at #x1FF80700:
    ;;    PUSH {r4, r5}    (#xB430) | MOVS r4, r0     (#x0004)
    ;;    ADDS r4, r4, r1  (#x1864) | LSLS r4, r4, #4 (#x0124)
    ;;    MOVS r5, #0xA5   (#x25A5) | EORS r4, r5     (#x406C)
    ;;    LSLS r0, r4, #8  (#x0220) | ADDS r0, #0x66  (#x3066)
    ;;    POP  {r4, r5}    (#xBC30) | BX   lr         (#x4770)
    ;;    Input: r0=#x5A, r1=#x3C -> ((#x5A+#x3C)<<4 ^ #xA5)<<8 + #x66 = #x0009C566
    (lle-phys-write32 0 (+ a11-thumb #x00) #x0004B430)
    (lle-phys-write32 0 (+ a11-thumb #x04) #x01241864)
    (lle-phys-write32 0 (+ a11-thumb #x08) #x406C25A5)
    (lle-phys-write32 0 (+ a11-thumb #x0C) #x30660220)
    (lle-phys-write32 0 (+ a11-thumb #x10) #x4770BC30)

    ;; 7) Assemble ARM11 Core 0 Main Program at #x1FF80000 (literal pool #x1FF80500)
    (setq *emit-arm9* 0 *emit-pc* a11-base *emit-lit* a11-lit)
    (emit-lit 10 log11-pa)           ; r10 = log11-pa (#x1FF81000)

    ;; Enable ARM11 CP15 VMSA MMU + HIVECS (#xFFFF0000)
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)           ; TTBCR = 0
    (emit-lit 0 ttbr0)
    (emit-mcr-p15 0 2 0 0)           ; TTBR0 = #x20000000
    (emit-mov 0 #x01)
    (emit-mcr-p15 0 3 0 0)           ; DACR = #x00000001 (Dom0=Client, Dom1=NoAccess)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)           ; TLBIALL
    (emit-lit 0 #x00052079)          ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)

    ;; Trigger live UND (#xFFFF0004)
    (emit-msr-cpsr-f-zero)
    (setq a11-und-pc *emit-pc*)
    (emit-w #xE7F000F0)              ; UDF #0

    ;; Trigger live SVC #0x66 (#xFFFF0008)
    (emit-lit 0 #x10650000)
    (emit-msr-cpsr-f-zero)
    (setq a11-svc-pc *emit-pc*)
    (emit-swi #x66)
    (emit-str 0 10 #x20)             ; log11[0x20] = #x10650066
    (emit-mov 6 0)
    (emit-eor 6 6 0)                 ; r6 = #x10650066 (digest accumulator)

    ;; Trigger live PABT (#xFFFF000C) via BKPT #0x16
    (emit-msr-cpsr-f-zero)
    (setq a11-pabt-pc *emit-pc*)
    (emit-bkpt #x16)

    ;; Trigger live DABT (#xFFFF0010) via Domain 1 No-Access fault at VA #xD1000040
    (emit-lit 4 (+ page-a-va #x40))
    (emit-msr-cpsr-f-zero)
    (setq a11-dabt-pc *emit-pc*)
    (emit-ldr 0 4 0)                 ; faults -> DACR upgraded -> retried -> #x106AA111
    (emit-str 0 10 #x48)             ; log11[0x48] = #x106AA111
    (emit-eor 6 6 0)                 ; fold into digest

    ;; Call ARM11 Thumb-1 subroutine via BLX and verify callee-saved r4/r5 & CPSR
    (emit-lit 4 #xCAFE1111)
    (emit-lit 5 #xBEEF2222)
    (emit-mov 0 #x5A)
    (emit-mov 1 #x3C)
    (emit-lit 2 (+ a11-thumb 1))
    (emit-blx-r 2)                   ; Thumb-1 -> #x0009C566
    (emit-str 0 10 #x4C)             ; log11[0x4C] = #x0009C566
    (emit-str 4 10 #x50)             ; log11[0x50] = #xCAFE1111
    (emit-str 5 10 #x54)             ; log11[0x54] = #xBEEF2222
    (emit-eor 6 6 0)                 ; r6 = ARM11 digest (#x00066411)
    (emit-mrs-cpsr 1)
    (emit-and-imm 1 1 #x3F)          ; System mode (#x1F), T=0
    (emit-str 1 10 #x58)             ; log11[0x58] = #x0000001F
    (emit-str 6 10 #x5C)             ; log11[0x5C] = #x00066411

    ;; Send ARM11 digest over PXI11->9 + PXI_SYNC11 (IRQ9 #12) and wait in WFI
    (emit-lit 4 #x10163000)          ; PXI11 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)              ; PXI_CNT11 FIFO enable
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)              ; PXI_SYNC11 IRQ enable
    (emit-str 6 4 #x08)              ; PXI_SEND11 = #x00066411
    (emit-lit 0 #xA000A600)          ; IRQ_EN | pulse ARM9 IRQ #12 | sync byte #xA6
    (emit-str 0 4 #x00)              ; PXI_SYNC11 -> wakes ARM9 from WFI
    (emit-wfi)                       ; wait for ARM9 PXI_SYNC9 -> GIC SPI #x50

    ;; Woke on GIC SPI #x50: ack IAR/EOIR, pop ARM9 ACK & digest, verify on-CPU
    (emit-lit 5 #x17E00100)          ; GICC base
    (emit-ldr 3 5 #x0C)              ; GICC_IAR == #x50
    (emit-str 3 10 #x60)             ; log11[0x60] = #x00000050
    (emit-ldr 0 4 #x00)              ; PXI_SYNC11
    (emit-and-imm 0 0 #xFF)          ; sync byte == #x6A
    (emit-str 0 10 #x64)             ; log11[0x64] = #x0000006A
    (emit-ldr 1 4 #x0C)              ; PXI_RECV11 word 0 = #x1060ACE9
    (emit-str 1 10 #x68)             ; log11[0x68] = #x1060ACE9
    (emit-ldr 2 4 #x0C)              ; PXI_RECV11 word 1 = #xB96EE317
    (emit-str 2 10 #x6C)             ; log11[0x6C] = #xB96EE317
    (emit-str 3 5 #x10)              ; GICC_EOIR = #x50
    ;; On-CPU diff check against expected ACK & combined digest
    (emit-lit 7 #x1060ACE9)
    (emit-eor 8 1 7)
    (emit-lit 7 #xB96EE317)
    (emit-eor 7 2 7)
    (emit-orr 8 8 7)
    (emit-str 8 10 #x70)             ; log11[0x70] = #x00000000
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; 8) Seed ARM9 Boot9 High Vector Trampolines (+0x08 SWI, +0x10 DABT) & RO Sentinel (+0x40)
    (mem-write 32 (+ +boot9+ #x08) #xE59FF014 :le) ; LDR pc, [pc, #0x14] -> [#xFFFF0024]
    (mem-write 32 (+ +boot9+ #x10) #xE59FF014 :le) ; LDR pc, [pc, #0x14] -> [#xFFFF002C]
    (mem-write 32 (+ +boot9+ #x24) a9-swi-hdlr :le)
    (mem-write 32 (+ +boot9+ #x2C) a9-dabt-hdlr :le)
    (mem-write 32 (+ +boot9+ #x40) #xB0079106 :le)

    ;; 9) Assemble ARM9 SWI #0x96 Handler in ITCM at #x00000800
    (setq *emit-arm9* 1 *emit-pc* a9-swi-hdlr *emit-lit* (+ a9-swi-hdlr #x80))
    (emit-w #xE92D001E)              ; STMFD sp!, {r1-r4}
    (emit-w #xE51E1004)              ; LDR r1, [lr, #-4] -> SWI #0x96
    (emit-and-imm 1 1 #xFF)          ; r1 = #x96
    (emit-mrs-spsr 2)                ; r2 = SPSR_svc (#x000000DF)
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)          ; r3 = #x13 (SVC mode)
    (emit-lit 4 log9-pa)
    (emit-str 1 4 #x30)              ; log9[0x30] = #x00000096
    (emit-str 2 4 #x34)              ; log9[0x34] = #x000000DF
    (emit-str 14 4 #x38)             ; log9[0x38] = a9-swi-pc + 4
    (emit-str 3 4 #x3C)              ; log9[0x3C] = #x00000013
    (emit-add-imm 0 0 #x96)          ; r0 = #x09600000 + #x96 = #x09600096
    (emit-w #xE8BD001E)              ; LDMFD sp!, {r1-r4}
    (emit-w #xE1B0F00E)              ; MOVS pc, lr

    ;; 10) Assemble ARM9 DABT Handler in ITCM at #x00000900 (catches Boot9 RO write fault)
    (setq *emit-arm9* 1 *emit-pc* a9-dabt-hdlr *emit-lit* (+ a9-dabt-hdlr #x80))
    (emit-w #xE92D000F)              ; STMFD sp!, {r0-r3}
    (emit-mrs-cpsr 0)
    (emit-and-imm 0 0 #x1F)          ; r0 = #x17 (ABT mode)
    (emit-mrs-spsr 1)                ; r1 = SPSR_abt (#x000000DF)
    (emit-lit 3 log9-pa)
    (emit-str 0 3 #x20)              ; log9[0x20] = #x00000017
    (emit-str 1 3 #x24)              ; log9[0x24] = #x000000DF
    (emit-str 14 3 #x28)             ; log9[0x28] = a9-dabt-pc + 8
    (emit-w #xE8BD000F)              ; LDMFD sp!, {r0-r3}
    (emit-w #xE25EF004)              ; SUBS pc, lr, #4 (skip faulting STR to Boot9 RO)

    ;; 11) Assemble ARM9 Thumb-1 Helper Subroutine in ITCM at #x00000A00:
    ;;     PUSH {r4, r5}    (#xB430) | MOVS r4, r0     (#x0004)
    ;;     ADDS r4, r4, r1  (#x1864) | LSLS r4, r4, #3 (#x00E4)
    ;;     MOVS r5, #0x96   (#x2596) | EORS r4, r5     (#x406C)
    ;;     LSLS r0, r4, #8  (#x0220) | ADDS r0, #0x96  (#x3096)
    ;;     POP  {r4, r5}    (#xBC30) | BX   lr         (#x4770)
    ;;     Input: r0=#x49, r1=#x27 -> ((#x49+#x27)<<3 ^ #x96)<<8 + #x96 = #x00031696
    (lle-phys-write32 1 (+ a9-thumb #x00) #x0004B430)
    (lle-phys-write32 1 (+ a9-thumb #x04) #x00E41864)
    (lle-phys-write32 1 (+ a9-thumb #x08) #x406C2596)
    (lle-phys-write32 1 (+ a9-thumb #x0C) #x30960220)
    (lle-phys-write32 1 (+ a9-thumb #x10) #x4770BC30)

    ;; 12) Assemble ARM946E-S Main Program in ITCM at #x00000100 (literal pool #x00000500)
    (setq *emit-arm9* 1 *emit-pc* a9-base *emit-lit* a9-lit)
    (emit-lit 6 #x10008000)          ; r6 = ARM9 PXI base
    (emit-lit 7 #x10001000)          ; r7 = ARM9 IRQ9 base
    (emit-lit 10 log9-pa)            ; r10 = log9-pa (#x08001000)

    ;; Woke from WFI on IRQ9 #12: ack IRQ9_IF, read sync byte, pop ARM11 digest
    (emit-ldr 0 7 #x04)              ; IRQ9_IF == #x00001000
    (emit-str 0 10 #x00)             ; log9[0x00] = #x00001000
    (emit-str 0 7 #x04)              ; W1C ack IRQ9 #12
    (emit-ldr 0 6 #x00)              ; PXI_SYNC9
    (emit-and-imm 0 0 #xFF)          ; sync byte == #xA6
    (emit-str 0 10 #x04)             ; log9[0x04] = #x000000A6
    (emit-ldr 8 6 #x0C)              ; r8 = ARM11 digest (#x00066411)
    (emit-str 8 10 #x08)             ; log9[0x08] = #x00066411

    ;; Configure all 8 ARM946E-S CP15 MPU Regions (c6, c0..c7) + Extended AP + Enable MPU/ITCM/DTCM/HIVECS
    (emit-lit 1 #x0000003F) (emit-mcr-p15 1 6 0 0) ; Region 0: 4 GiB background (sz=31, en=1)
    (emit-lit 1 #x0000001D) (emit-mcr-p15 1 6 1 0) ; Region 1: ITCM #x00000000, 32 KiB (sz=14, en=1)
    (emit-lit 1 #x08000027) (emit-mcr-p15 1 6 2 0) ; Region 2: ARM9 WRAM #x08000000, 1 MiB (sz=19, en=1)
    (emit-lit 1 #x1000002F) (emit-mcr-p15 1 6 3 0) ; Region 3: ARM9 IO #x10000000, 16 MiB (sz=23, en=1)
    (emit-lit 1 #x20000035) (emit-mcr-p15 1 6 4 0) ; Region 4: FCRAM #x20000000, 128 MiB (sz=26, en=1)
    (emit-lit 1 #x01FF801D) (emit-mcr-p15 1 6 5 0) ; Region 5: ITCM mirror #x01FF8000, 32 KiB (sz=14, en=1)
    (emit-lit 1 #xFFF0001B) (emit-mcr-p15 1 6 6 0) ; Region 6: DTCM #xFFF00000, 16 KiB (sz=13, en=1)
    (emit-lit 1 #xFFFF001F) (emit-mcr-p15 1 6 7 0) ; Region 7: Boot9 #xFFFF0000, 64 KiB (sz=15, en=1)
    (emit-lit 1 #x53333333)          ; Regions 0..6 = RW(3), Region 7 (Boot9) = Priv-RO(5)
    (emit-mcr-p15 1 5 0 2)           ; Extended Data AP (c5, c0, 2)
    (emit-mcr-p15 1 5 0 3)           ; Extended Inst AP (c5, c0, 3)
    (emit-lit 1 #x00052079)          ; ITCM en | DTCM en | HIVECS | MPU en
    (emit-mcr-p15 1 1 0 0)           ; CP15 SCTLR
    (emit-mrc-p15 1 1 0 0)
    (emit-str 1 10 #x0C)             ; log9[0x0C] = #x00052079

    ;; Verify ITCM mirror (#x01FFA000 <-> #x00002000) and DTCM (#xFFF00000, #xFFF00100) R/W
    (emit-lit 1 #x01FFA000)
    (emit-lit 2 #x10617C0D)
    (emit-str 2 1 0)
    (emit-lit 1 #x00002000)
    (emit-ldr 2 1 0)                 ; ITCM readback = #x10617C0D
    (emit-str 2 10 #x10)             ; log9[0x10] = #x10617C0D
    (emit-eor 8 8 2)                 ; fold into combined digest

    (emit-lit 1 #xFFF00000)          ; DTCM base
    (emit-lit 2 #x106D7C0D)
    (emit-str 2 1 0)
    (emit-ldr 2 1 0)                 ; DTCM[0] readback = #x106D7C0D
    (emit-str 2 10 #x14)             ; log9[0x14] = #x106D7C0D
    (emit-eor 8 8 2)                 ; fold into combined digest

    (emit-lit 2 #x106D7100)
    (emit-str 2 1 #x100)             ; DTCM[+0x100]
    (emit-ldr 2 1 #x100)
    (emit-str 2 10 #x18)             ; log9[0x18] = #x106D7100

    ;; Verify Boot9 RO (#xFFFF0040): read succeeds, write faults via MPU Region 7 RO, Boot9 unmodified
    (emit-lit 1 #xFFFF0040)
    (emit-ldr 2 1 0)                 ; Boot9 sentinel = #xB0079106
    (emit-str 2 10 #x1C)             ; log9[0x1C] = #xB0079106
    (emit-lit 3 #xBAD9B007)
    (emit-msr-cpsr-f-zero)
    (setq a9-dabt-pc *emit-pc*)
    (emit-str 3 1 0)                 ; MPU RO DABT -> skipped by a9-dabt-hdlr
    (emit-ldr 2 1 0)                 ; Boot9 still #xB0079106!
    (emit-str 2 10 #x2C)             ; log9[0x2C] = #xB0079106
    (emit-eor 8 8 2)                 ; fold into combined digest

    ;; Execute live ARM9 SWI #0x96 (+0x08 -> Boot9 trampoline -> a9-swi-hdlr)
    (emit-lit 0 #x09600000)
    (emit-msr-cpsr-f-zero)
    (setq a9-swi-pc *emit-pc*)
    (emit-swi #x96)
    (emit-str 0 10 #x40)             ; log9[0x40] = #x09600096
    (emit-eor 8 8 0)                 ; fold into combined digest

    ;; Execute live ARM9 Thumb-1 helper via BLX (uses DTCM stack for PUSH/POP)
    (emit-lit 4 #xAAAA9999)
    (emit-lit 5 #x55556666)
    (emit-mov 0 #x49)
    (emit-mov 1 #x27)
    (emit-lit 2 (+ a9-thumb 1))
    (emit-blx-r 2)                   ; Thumb-1 -> #x00031696
    (emit-str 0 10 #x44)             ; log9[0x44] = #x00031696
    (emit-str 4 10 #x48)             ; log9[0x48] = #xAAAA9999
    (emit-str 5 10 #x4C)             ; log9[0x4C] = #x55556666
    (emit-eor 8 8 0)                 ; r8 = combined summary digest (#xB96EE317)
    (emit-mrs-cpsr 1)
    (emit-and-imm 1 1 #x3F)          ; System mode (#x1F), T=0
    (emit-str 1 10 #x50)             ; log9[0x50] = #x0000001F
    (emit-str 8 10 #x54)             ; log9[0x54] = #xB96EE317

    ;; Send ACK (#x1060ACE9) + combined digest (#xB96EE317) over PXI9->11 + PXI_SYNC9 (SPI #x50)
    (emit-lit 0 #x1060ACE9)
    (emit-str 0 6 #x08)              ; PXI_SEND9 word 0 = ACK
    (emit-str 8 6 #x08)              ; PXI_SEND9 word 1 = combined digest
    (emit-lit 0 #xA0006A00)          ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #x6A
    (emit-str 0 6 #x00)              ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; 13) Initialize ARM11 Core 0 & ARM946E-S in System mode (#xDF) with banked stacks
    (setf (arm-pc *arm11-0*) a11-base
          (arm-cpsr *arm11-0*) #xDF
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) a9-base
          (arm-cpsr *arm9*) #xDF
          (arm-halted *arm9*) 1)
    (arm-set-mode-r13 *arm11-0* +mode-usr+ #x1FFF2800)
    (arm-set-mode-r13 *arm11-0* +mode-svc+ #x1FFF2000)
    (arm-set-mode-r13 *arm11-0* +mode-und+ #x1FFF2400)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ #x1FFF3000)
    (arm-set-mode-r13 *arm9*    +mode-usr+ #xFFF03800)
    (arm-set-mode-r13 *arm9*    +mode-svc+ #xFFF03A00)
    (arm-set-mode-r13 *arm9*    +mode-abt+ #xFFF03C00)
    (setq *bus-master* 0)

    ;; 14) Step live dual-CPU execution generously so both CPUs complete and park cleanly
    (dotimes (i 1600) (lle-step))

    ;; 15) Verify both CPUs executed live instructions and parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park)
    (check-eq 4  (arm-pc *arm9*) a9-park)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*) 0)
    (check-eq 7  (logand (arm-cpsr *arm11-0*) #x3F) #x1F)
    (check-eq 8  (logand (arm-cpsr *arm9*) #x3F) #x1F)
    (check-eq 9  (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #x00000005)
    (check-eq 10 (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)

    ;; 16) Verify ARM11 High-Vector Exception Suite (UND, SVC #0x66, PABT, DABT) + Thumb-1
    (check-eq 11 (lle-phys-read32 0 (+ log11-pa #x00)) #xE7F000F0)       ; UND opcode
    (check-eq 12 (lle-phys-read32 0 (+ log11-pa #x04)) #x000000DF)       ; UND SPSR
    (check-eq 13 (lle-phys-read32 0 (+ log11-pa #x08)) (+ a11-und-pc 4)) ; UND LR
    (check-eq 14 (lle-phys-read32 0 (+ log11-pa #x0C)) #x0000001B)       ; UND mode
    (check-eq 15 (lle-phys-read32 0 (+ log11-pa #x10)) #x00000066)       ; SVC #0x66 imm
    (check-eq 16 (lle-phys-read32 0 (+ log11-pa #x14)) #x000000DF)       ; SVC SPSR
    (check-eq 17 (lle-phys-read32 0 (+ log11-pa #x18)) (+ a11-svc-pc 4)) ; SVC LR
    (check-eq 18 (lle-phys-read32 0 (+ log11-pa #x1C)) #x00000013)       ; SVC mode
    (check-eq 19 (lle-phys-read32 0 (+ log11-pa #x20)) #x10650066)       ; SVC return r0
    (check-eq 20 (lle-phys-read32 0 (+ log11-pa #x24)) #xE1200176)       ; PABT BKPT #0x16 opcode
    (check-eq 21 (lle-phys-read32 0 (+ log11-pa #x28)) #x000000DF)       ; PABT SPSR
    (check-eq 22 (lle-phys-read32 0 (+ log11-pa #x2C)) (+ a11-pabt-pc 4)); PABT LR
    (check-eq 23 (lle-phys-read32 0 (+ log11-pa #x30)) #x00000017)       ; PABT mode
    (check-eq 24 (lle-phys-read32 0 (+ log11-pa #x34)) #x0000001B)       ; DABT DFSR (Dom1 Page Domain)
    (check-eq 25 (lle-phys-read32 0 (+ log11-pa #x38)) #xD1000040)       ; DABT DFAR
    (check-eq 26 (lle-phys-read32 0 (+ log11-pa #x3C)) #x000000DF)       ; DABT SPSR
    (check-eq 27 (lle-phys-read32 0 (+ log11-pa #x40)) (+ a11-dabt-pc 8)); DABT LR
    (check-eq 28 (lle-phys-read32 0 (+ log11-pa #x44)) #x00000017)       ; DABT mode
    (check-eq 29 (lle-phys-read32 0 (+ log11-pa #x48)) #x106AA111)       ; DABT recovered load
    (check-eq 30 (lle-phys-read32 0 (+ log11-pa #x4C)) #x0009C566)       ; ARM11 Thumb-1 result
    (check-eq 31 (lle-phys-read32 0 (+ log11-pa #x50)) #xCAFE1111)       ; ARM11 Thumb-1 preserved r4
    (check-eq 32 (lle-phys-read32 0 (+ log11-pa #x54)) #xBEEF2222)       ; ARM11 Thumb-1 preserved r5
    (check-eq 33 (lle-phys-read32 0 (+ log11-pa #x58)) #x0000001F)       ; ARM11 post-Thumb CPSR mode/T
    (check-eq 34 (lle-phys-read32 0 (+ log11-pa #x5C)) #x00066411)       ; ARM11 digest

    ;; 17) Verify ARM946E-S CP15 MPU Regions (c6, c0..c7), ITCM/DTCM, Boot9 RO, SWI #0x96, Thumb-1
    (check-eq 35 (aref (arm-cp15 *arm9*) (+ +cp15-region+ 0)) #x0000003F)
    (check-eq 36 (aref (arm-cp15 *arm9*) (+ +cp15-region+ 1)) #x0000001D)
    (check-eq 37 (aref (arm-cp15 *arm9*) (+ +cp15-region+ 2)) #x08000027)
    (check-eq 38 (aref (arm-cp15 *arm9*) (+ +cp15-region+ 3)) #x1000002F)
    (check-eq 39 (aref (arm-cp15 *arm9*) (+ +cp15-region+ 4)) #x20000035)
    (check-eq 40 (aref (arm-cp15 *arm9*) (+ +cp15-region+ 5)) #x01FF801D)
    (check-eq 41 (aref (arm-cp15 *arm9*) (+ +cp15-region+ 6)) #xFFF0001B)
    (check-eq 42 (aref (arm-cp15 *arm9*) (+ +cp15-region+ 7)) #xFFFF001F)
    (check-eq 43 (lle-phys-read32 1 (+ log9-pa #x00)) #x00001000)        ; ARM9 IRQ9_IF bit 12
    (check-eq 44 (lle-phys-read32 1 (+ log9-pa #x04)) #x000000A6)        ; PXI_SYNC9 recv byte
    (check-eq 45 (lle-phys-read32 1 (+ log9-pa #x08)) #x00066411)        ; PXI_RECV9 ARM11 digest
    (check-eq 46 (lle-phys-read32 1 (+ log9-pa #x0C)) #x00052079)        ; ARM9 SCTLR
    (check-eq 47 (lle-phys-read32 1 (+ log9-pa #x10)) #x10617C0D)        ; ITCM mirror readback
    (check-eq 48 (lle-phys-read32 1 (+ log9-pa #x14)) #x106D7C0D)        ; DTCM #xFFF00000 readback
    (check-eq 49 (lle-phys-read32 1 (+ log9-pa #x18)) #x106D7100)        ; DTCM #xFFF00100 readback
    (check-eq 50 (lle-phys-read32 1 (+ log9-pa #x1C)) #xB0079106)        ; Boot9 initial read
    (check-eq 51 (lle-phys-read32 1 (+ log9-pa #x20)) #x00000017)        ; ARM9 MPU RO DABT mode
    (check-eq 52 (lle-phys-read32 1 (+ log9-pa #x24)) #x000000DF)        ; ARM9 MPU RO DABT SPSR
    (check-eq 53 (lle-phys-read32 1 (+ log9-pa #x28)) (+ a9-dabt-pc 8))  ; ARM9 MPU RO DABT LR
    (check-eq 54 (lle-phys-read32 1 (+ log9-pa #x2C)) #xB0079106)        ; Boot9 unmodified after write
    (check-eq 55 (mem-read 32 (+ +boot9+ #x40) :le)   #xB0079106)        ; Boot9 phys verify unmodified
    (check-eq 56 (lle-phys-read32 1 (+ log9-pa #x30)) #x00000096)        ; ARM9 SWI #0x96 imm
    (check-eq 57 (lle-phys-read32 1 (+ log9-pa #x34)) #x000000DF)        ; ARM9 SWI SPSR
    (check-eq 58 (lle-phys-read32 1 (+ log9-pa #x38)) (+ a9-swi-pc 4))   ; ARM9 SWI LR
    (check-eq 59 (lle-phys-read32 1 (+ log9-pa #x3C)) #x00000013)        ; ARM9 SWI mode
    (check-eq 60 (lle-phys-read32 1 (+ log9-pa #x40)) #x09600096)        ; ARM9 SWI return r0
    (check-eq 61 (lle-phys-read32 1 (+ log9-pa #x44)) #x00031696)        ; ARM9 Thumb-1 result
    (check-eq 62 (lle-phys-read32 1 (+ log9-pa #x48)) #xAAAA9999)        ; ARM9 Thumb-1 preserved r4
    (check-eq 63 (lle-phys-read32 1 (+ log9-pa #x4C)) #x55556666)        ; ARM9 Thumb-1 preserved r5
    (check-eq 64 (lle-phys-read32 1 (+ log9-pa #x50)) #x0000001F)        ; ARM9 post-Thumb CPSR mode/T
    (check-eq 65 (lle-phys-read32 1 (+ log9-pa #x54)) #xB96EE317)        ; ARM9 combined digest

    ;; 18) Verify Bidirectional PXI Handshake & On-CPU Verification
    (check-eq 66 (lle-phys-read32 0 (+ log11-pa #x60)) #x00000050)       ; GICC_IAR == #x50
    (check-eq 67 (lle-phys-read32 0 (+ log11-pa #x64)) #x0000006A)       ; PXI_SYNC11 recv byte
    (check-eq 68 (lle-phys-read32 0 (+ log11-pa #x68)) #x1060ACE9)       ; PXI_RECV11 ACK token
    (check-eq 69 (lle-phys-read32 0 (+ log11-pa #x6C)) #xB96EE317)       ; PXI_RECV11 combined digest
    (check-eq 70 (lle-phys-read32 0 (+ log11-pa #x70)) #x00000000)       ; ARM11 on-CPU diff == 0

    ;; 19) Clean final hardware state: zero faults, zero pending IRQs, GICC_IAR == 1023, zero unmapped
    (check-eq 71 *lle-fault* 0)
    (check-eq 72 (arm-irq-line *arm11-0*) 0)
    (check-eq 73 (arm-irq-line *arm9*) 0)
    (check-eq 74 (lle-phys-read32 1 #x10001004) 0)
    (setq *bus-master* 0)
    (check-eq 75 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 76 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-all-exc-thumb-arm9-mpu-tcm-batch106)
  (if (= *fail* 0)
      (progn
        (say 0 "ctr_lle_live_arm11_all_exc_thumb_arm9_mpu_tcm_batch106: PASS")
        0)
      (progn
        (say 0 "ctr_lle_live_arm11_all_exc_thumb_arm9_mpu_tcm_batch106: FAIL (" (udec *fail*) " failures)")
        1)))

(main)
