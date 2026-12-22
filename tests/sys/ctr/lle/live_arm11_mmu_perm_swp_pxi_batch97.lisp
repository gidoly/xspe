;;;; live_arm11_mmu_perm_swp_pxi_batch97.lisp - 3DS (CTR) LLE Batch 97:
;;;;   Live Dual-CPU ARM11 Core 0 + ARM946E-S via lle-step:
;;;;   1) ARM11 CP15 VMSA MMU Domain & Permission Fault Recovery + L2 4 KiB Small Pages:
;;;;      - L1 table (#x20000000) + L2 4 KiB small-page tables in FCRAM (#x20004000..#x20006000).
;;;;      - Page A (VA #xD1000000 -> PA #x20100000) in Domain 1 with DACR=#x00000001 (No Access):
;;;;        triggers live DABT #1 (Page Domain Fault, DFSR=#x0000001B, DFAR=#xD1000040,
;;;;        SPSR_abt=#x000000D3, LR_abt=fault_pc+8); DABT handler upgrades DACR -> #x00000005,
;;;;        issues TLBIALL (MCR p15, 0, r5, c8, c7, 0), retries via SUBS PC, LR, #8, and verifies
;;;;        the recovered load reads #x97AA1101.
;;;;      - Page B (VA #xD0000000 -> PA #x20101000) in Domain 0 as User-RO (AP=2, APX=0):
;;;;        switches ARM11 to User mode (CPSR=#xD0), verifies User read (#x97BB2202) succeeds,
;;;;        attempts User write -> triggers live DABT #2 (Page Permission Fault, DFSR=#x0000080F,
;;;;        DFAR=#xD0000080, SPSR_abt=#x000000D0, LR_abt=fault_pc+8); DABT handler skips faulting
;;;;        store via SUBS PC, LR, #4; verifies Page B remained unmodified (#x97BB2202); returns
;;;;        to SVC mode via SWI #0x21 (SVC handler returns with MOV PC, LR) and verifies SVC write.
;;;;   2) ARM11 Atomic SWP / SWPB + LDREX / STREX / CLREX + UMULL / UMLAL / SMULL / SMLAL:
;;;;      - Live SWP & SWPB in AXI WRAM (#x1FF81800): #x11223344 -> #xAABBCCDD -> #xAABB77DD.
;;;;      - Live LDREX/STREX success (rd=0) and LDREX/CLREX/STREX failure (rd=1, memory intact).
;;;;      - Live 64-bit multiply-accumulate: UMULL, UMLAL (with carry), SMULL (neg*pos), SMLAL.
;;;;   3) Dual-CPU ARM11 <-> ARM9 PXI Bidirectional Handshake:
;;;;      - ARM11 sends XOR summary digest (#xEDF2DC41) over PXI_SEND11 + PXI_SYNC11 (IRQ9 #12),
;;;;        halts in WFI; ARM9 wakes, verifies digest on-CPU, echoes ACK (#x9700ACE9) + reply
;;;;        (#x48574BD6) over PXI_SEND9 + PXI_SYNC9 (GIC SPI #x50); both CPUs park cleanly with
;;;;        *lle-fault* == 0 and *lle-unmapped* == u0.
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

(defun emit-mov-r (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE1A00000 (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-b-cond (cond-bits target)
  (declare (type u32 cond-bits target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior cond-bits imm24)))
  nil)

(defun emit-b (target)
  (declare (type u32 target))
  (emit-b-cond #xEA000000 target)
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-b-cond #x1A000000 target)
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

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
  nil)

(defun emit-msr-cpsr-f-zero ()
  (emit-w #xE328F000)
  nil)

(defun emit-swi (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF)))
  nil)

(defun emit-swp (rt rt2 rn)
  (declare (type u32 rt rt2 rn))
  (emit-w (logior #xE1000090
                  (ash (logand rn #xF) 16)
                  (ash (logand rt #xF) 12)
                  (logand rt2 #xF)))
  nil)

(defun emit-swpb (rt rt2 rn)
  (declare (type u32 rt rt2 rn))
  (emit-w (logior #xE1400090
                  (ash (logand rn #xF) 16)
                  (ash (logand rt #xF) 12)
                  (logand rt2 #xF)))
  nil)

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F
                  (ash (logand rn #xF) 16)
                  (ash (logand rt #xF) 12)))
  nil)

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rt #xF)))
  nil)

(defun emit-clrex ()
  (emit-w #xF57FF01F)
  nil)

(defun emit-umull (rdlo rdhi rn rm)
  (declare (type u32 rdlo rdhi rn rm))
  (emit-w (logior #xE0800090
                  (ash (logand rdhi #xF) 16)
                  (ash (logand rdlo #xF) 12)
                  (ash (logand rm #xF) 8)
                  (logand rn #xF)))
  nil)

(defun emit-umlal (rdlo rdhi rn rm)
  (declare (type u32 rdlo rdhi rn rm))
  (emit-w (logior #xE0A00090
                  (ash (logand rdhi #xF) 16)
                  (ash (logand rdlo #xF) 12)
                  (ash (logand rm #xF) 8)
                  (logand rn #xF)))
  nil)

(defun emit-smull (rdlo rdhi rn rm)
  (declare (type u32 rdlo rdhi rn rm))
  (emit-w (logior #xE0C00090
                  (ash (logand rdhi #xF) 16)
                  (ash (logand rdlo #xF) 12)
                  (ash (logand rm #xF) 8)
                  (logand rn #xF)))
  nil)

(defun emit-smlal (rdlo rdhi rn rm)
  (declare (type u32 rdlo rdhi rn rm))
  (emit-w (logior #xE0E00090
                  (ash (logand rdhi #xF) 16)
                  (ash (logand rdlo #xF) 12)
                  (ash (logand rm #xF) 8)
                  (logand rn #xF)))
  nil)

(defun emit-wfi ()
  (emit-w #xE320F003)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

;;; ---- Main Batch 97 Live Hardware Test ------------------------------------

(defun test-live-arm11-mmu-perm-swp-pxi-batch97 ()
  (lle-reset)
  (let ((u0          *lle-unmapped*)
        (insns11-0   *lle-insns*)
        (insns9-0    *lle-arm9-insns*)
        (ttbr0       #x20000000)
        (l2-vec      #x20004000)
        (l2-dom1     #x20005000)
        (l2-dom0     #x20006000)
        (page-a-pa   #x20100000)
        (page-b-pa   #x20101000)
        (page-a-va   #xD1000000)
        (page-b-va   #xD0000000)
        (a11-base    #x1FF80000)
        (a11-lit     #x1FF80600)
        (log11-pa    #x1FF81000)
        (swp-pa      #x1FF81800)
        (a9-base     #x08000000)
        (a9-lit      #x08000400)
        (log9-pa     #x08001000)
        (dabt1-pc    0)
        (dabt2-pc    0)
        (a11-park    0)
        (a9-park     0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec l2-dom1 l2-dom0 page-a-pa page-b-pa
                   page-a-va page-b-va a11-base a11-lit log11-pa swp-pa
                   a9-base a9-lit log9-pa dabt1-pc dabt2-pc a11-park a9-park))

    ;; 1) Enable GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller (enable #12 = PXI_SYNC11) & ARM9 PXI FIFO/SYNC
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (ash 1 12))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, backing pages, logs, and scratchpad
    (lle-zero-range ttbr0 #x8000)
    (lle-zero-range page-a-pa #x2000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ log11-pa (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 0 (+ swp-pa (* i 4)) 0)
      (lle-phys-write32 1 (+ log9-pa (* i 4)) 0))

    ;; Seed Page A (+0x40) and Page B (+0x80) sentinels
    (lle-phys-write32 0 (+ page-a-pa #x40) #x97AA1101)
    (lle-phys-write32 0 (+ page-b-pa #x80) #x97BB2202)

    ;; 4) Build ARM11 VMSA L1 + L2 4 KiB Small Page Tables:
    ;;    - AXI WRAM (#x1FF): Dom 0, AP=3 (User+Priv RW & Exec -> #x1FF00C02)
    ;;    - FCRAM (#x200..#x201), PXI (#x101), GIC (#x17E): Dom 0, AP=1 (Priv RW -> #x...00402)
    ;;    - #xFFF -> L2 l2-vec  (Dom 0) -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1, Small Page)
    ;;    - #xD10 -> L2 l2-dom1 (Dom 1) -> entry 0:    VA #xD1000000 -> PA #x20100000 (AP=3, Small Page)
    ;;    - #xD00 -> L2 l2-dom0 (Dom 0) -> entry 0:    VA #xD0000000 -> PA #x20101000 (AP=2, User-RO)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x201 2)) #x20100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #xD10 2)) (logior l2-dom1 (ash 1 5) 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #xD00 2)) (logior l2-dom0 1))
    (lle-phys-write32 0 (+ l2-vec  (ash #xF0 2)) (logior #x1FFF4000 #x12))
    (lle-phys-write32 0 (+ l2-dom1 (ash 0    2)) (logior page-a-pa #x32))
    (lle-phys-write32 0 (+ l2-dom0 (ash 0    2)) (logior page-b-pa #x22))

    ;; 5) Assemble ARM11 High Vector Table at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* #x1FFF4300)
    (setq *emit-pc* #x1FFF4008) (emit-b #x1FFF4120) ; SVC  -> #xFFFF0120
    (setq *emit-pc* #x1FFF4010) (emit-b #x1FFF4040) ; DABT -> #xFFFF0040

    ;; DABT Handler at PA #x1FFF4040 (VA #xFFFF0040):
    (setq *emit-pc* #x1FFF4040)
    (emit-w #xE92D003F)              ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 0)           ; r0 = DFSR
    (emit-mrc-p15 1 6 0 0)           ; r1 = DFAR
    (emit-mrs-spsr 2)                ; r2 = SPSR_abt
    (emit-lit 3 log11-pa)
    (emit-ldr 4 3 #x00)
    (emit-add-imm 4 4 1)
    (emit-str 4 3 #x00)              ; log11[0x00] = dabt_count
    (emit-and-imm 4 0 #x0F)
    (emit-cmp-imm 4 #x0B)            ; Page Domain Fault (0xB)?
    (let ((bne-perm *emit-pc*))
      (declare (type u32 bne-perm))
      (emit-w 0)                     ; placeholder for BNE perm_fault
      ;; DABT #1: Page Domain Fault (Domain 1) -> upgrade DACR to #x5 + TLBIALL + retry
      (emit-str 0 3 #x04)            ; log11[0x04] = dabt1_dfsr (#x0000001B)
      (emit-str 1 3 #x08)            ; log11[0x08] = dabt1_dfar (#xD1000040)
      (emit-str 2 3 #x0C)            ; log11[0x0C] = dabt1_spsr (#x000000D3)
      (emit-str 14 3 #x10)           ; log11[0x10] = dabt1_lr   (dabt1-pc + 8)
      (emit-mov 5 #x05)              ; Dom0=Client(01), Dom1=Client(01)
      (emit-mcr-p15 5 3 0 0)         ; DACR = #x00000005
      (emit-mov 5 0)
      (emit-mcr-p15 5 8 7 0)         ; TLBIALL
      (emit-w #xE8BD003F)            ; LDMFD sp!, {r0-r5}
      (emit-w #xE25EF008)            ; SUBS pc, lr, #8 (retry faulting LDR)
      ;; DABT #2: Page Permission Fault (User-RO write) -> skip faulting STR
      (let ((perm-pc *emit-pc*))
        (declare (type u32 perm-pc))
        (let ((saved *emit-pc*))
          (declare (type u32 saved))
          (setq *emit-pc* bne-perm)
          (emit-bne perm-pc)
          (setq *emit-pc* saved))
        (emit-str 0 3 #x18)          ; log11[0x18] = dabt2_dfsr (#x0000080F)
        (emit-str 1 3 #x1C)          ; log11[0x1C] = dabt2_dfar (#xD0000080)
        (emit-str 2 3 #x20)          ; log11[0x20] = dabt2_spsr (#x000000D0)
        (emit-str 14 3 #x24)         ; log11[0x24] = dabt2_lr   (dabt2-pc + 8)
        (emit-w #xE8BD003F)          ; LDMFD sp!, {r0-r5}
        (emit-w #xE25EF004)))        ; SUBS pc, lr, #4 (skip faulting STR)

    ;; SVC Handler at PA #x1FFF4120 (VA #xFFFF0120):
    (setq *emit-pc* #x1FFF4120)
    (emit-w #xE92D000F)              ; STMFD sp!, {r0-r3}
    (emit-w #xE51E0004)              ; LDR r0, [lr, #-4] -> SWI #0x21
    (emit-and-imm 0 0 #xFF)          ; r0 = #x21
    (emit-mrs-spsr 1)                ; r1 = SPSR_svc (#x000000D0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)          ; r2 = #x13 (SVC mode)
    (emit-lit 3 log11-pa)
    (emit-str 0 3 #x34)              ; log11[0x34] = #x00000021
    (emit-str 1 3 #x38)              ; log11[0x38] = #x000000D0
    (emit-str 2 3 #x3C)              ; log11[0x3C] = #x00000013
    (emit-w #xE8BD000F)              ; LDMFD sp!, {r0-r3}
    (emit-w #xE1A0F00E)              ; MOV pc, lr (return to caller staying in SVC mode!)

    ;; 6) Assemble ARM11 Core 0 Main Program at #x1FF80000 (literal pool #x1FF80600)
    (setq *emit-arm9* 0 *emit-pc* a11-base *emit-lit* a11-lit)
    (emit-lit 10 log11-pa)           ; r10 = log11-pa (#x1FF81000)

    ;; --- Phase 1: CP15 VMSA MMU + Domain Fault + User-RO Permission Fault + SWI #0x21 ---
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

    ;; Page A Domain Fault (VA #xD1000040, Domain 1 No Access -> DABT #1 -> upgrade DACR -> retry)
    (emit-lit 4 (+ page-a-va #x40))
    (emit-msr-cpsr-f-zero)
    (setq dabt1-pc *emit-pc*)
    (emit-ldr 0 4 0)                 ; faults -> retried -> loads #x97AA1101
    (emit-str 0 10 #x14)             ; log11[0x14] = #x97AA1101
    (emit-mov-r 6 0)                 ; r6 = digest accumulator

    ;; Page B User-RO Permission Fault (VA #xD0000080, Domain 0 AP=2)
    (emit-lit 4 (+ page-b-va #x80))
    (emit-lit 1 #xBAD09797)
    (emit-msr-cpsr-f-zero)
    (emit-msr-cpsr-c #xD0)           ; switch ARM11 to User mode (CPSR = #x000000D0)
    (emit-ldr 0 4 0)                 ; User read succeeds -> #x97BB2202
    (emit-str 0 10 #x28)             ; log11[0x28] = #x97BB2202
    (setq dabt2-pc *emit-pc*)
    (emit-str 1 4 0)                 ; User write faults -> DABT #2 skips via SUBS pc, lr, #4
    (emit-ldr 0 4 0)                 ; verify Page B remained unmodified (#x97BB2202)
    (emit-str 0 10 #x2C)             ; log11[0x2C] = #x97BB2202
    (emit-eor 6 6 0)                 ; fold into digest
    (emit-swi #x21)                  ; return to SVC mode via SWI #0x21

    ;; Verify we are back in SVC mode (#x13) and SVC write to Page B (+0x84) succeeds
    (emit-mrs-cpsr 0)
    (emit-and-imm 0 0 #x1F)
    (emit-str 0 10 #x40)             ; log11[0x40] = #x00000013
    (emit-lit 1 #x97BB55CC)
    (emit-str 1 4 4)                 ; Priv write to AP=2 Page B succeeds
    (emit-ldr 0 4 4)
    (emit-str 0 10 #x30)             ; log11[0x30] = #x97BB55CC

    ;; --- Phase 2: Atomic SWP / SWPB + LDREX / STREX / CLREX + 64-bit MAC ---
    ;; SWP and SWPB in AXI WRAM (#x1FF81800)
    (emit-lit 4 swp-pa)
    (emit-lit 0 #x11223344)
    (emit-str 0 4 0)
    (emit-lit 2 #xAABBCCDD)
    (emit-swp 1 2 4)                 ; r1 = #x11223344, [swp-pa] = #xAABBCCDD
    (emit-str 1 10 #x44)             ; log11[0x44] = #x11223344
    (emit-eor 6 6 1)
    (emit-add-imm 4 4 1)             ; r4 = swp-pa + 1
    (emit-mov 5 #x77)
    (emit-swpb 3 5 4)                ; r3 = #x000000CC, [swp-pa] = #xAABB77DD
    (emit-str 3 10 #x48)             ; log11[0x48] = #x000000CC
    (emit-lit 4 swp-pa)
    (emit-ldr 0 4 0)
    (emit-str 0 10 #x4C)             ; log11[0x4C] = #xAABB77DD
    (emit-eor 6 6 0)

    ;; LDREX / STREX (success) + LDREX / CLREX / STREX (failure) at swp-pa + 4
    (emit-lit 4 (+ swp-pa 4))
    (emit-lit 0 #x55667788)
    (emit-str 0 4 0)
    (emit-ldrex 1 4)                 ; r1 = #x55667788, monitor armed
    (emit-lit 2 #x99AABBCC)
    (emit-strex 3 2 4)               ; r3 = 0 (success), [swp-pa+4] = #x99AABBCC
    (emit-str 1 10 #x50)             ; log11[0x50] = #x55667788
    (emit-str 3 10 #x54)             ; log11[0x54] = #x00000000
    (emit-ldrex 1 4)                 ; re-arm monitor
    (emit-clrex)                     ; clear exclusive monitor
    (emit-lit 2 #xDEADDEAD)
    (emit-strex 3 2 4)               ; r3 = 1 (failed after CLREX!), memory intact
    (emit-str 3 10 #x58)             ; log11[0x58] = #x00000001
    (emit-ldr 0 4 0)
    (emit-str 0 10 #x5C)             ; log11[0x5C] = #x99AABBCC
    (emit-eor 6 6 0)

    ;; UMULL / UMLAL / SMULL / SMLAL 64-bit Multiply-Accumulate
    ;; UMULL: #x80000003 * #x00000005 = #x00000002_8000000F
    (emit-lit 2 #x80000003)
    (emit-lit 3 #x00000005)
    (emit-umull 0 1 2 3)
    (emit-str 0 10 #x60)             ; log11[0x60] = #x8000000F (lo)
    (emit-str 1 10 #x64)             ; log11[0x64] = #x00000002 (hi)
    ;; UMLAL: + #x90000001 * #x00000003 = #x00000004_30000012 (carry into hi!)
    (emit-lit 2 #x90000001)
    (emit-lit 3 #x00000003)
    (emit-umlal 0 1 2 3)
    (emit-str 0 10 #x68)             ; log11[0x68] = #x30000012 (lo)
    (emit-str 1 10 #x6C)             ; log11[0x6C] = #x00000004 (hi)
    (emit-eor 6 6 0)
    (emit-eor 6 6 1)
    ;; SMULL: #xFFF00000 (-0x100000) * #x00002003 = #xFFFFFFFD_FFD00000
    (emit-lit 2 #xFFF00000)
    (emit-lit 3 #x00002003)
    (emit-smull 0 1 2 3)
    (emit-str 0 10 #x70)             ; log11[0x70] = #xFFD00000 (lo)
    (emit-str 1 10 #x74)             ; log11[0x74] = #xFFFFFFFD (hi)
    ;; SMLAL: + #xFFFFF000 (-0x1000) * #xFFBFFFFF (-0x400001) = #x00000001_FFD01000
    (emit-lit 2 #xFFFFF000)
    (emit-lit 3 #xFFBFFFFF)
    (emit-smlal 0 1 2 3)
    (emit-str 0 10 #x78)             ; log11[0x78] = #xFFD01000 (lo)
    (emit-str 1 10 #x7C)             ; log11[0x7C] = #x00000001 (hi)
    (emit-eor 6 6 0)
    (emit-eor 6 6 1)
    (emit-str 6 10 #x80)             ; log11[0x80] = #xEDF2DC41 (summary digest)

    ;; --- Phase 3: Dual-CPU ARM11 <-> ARM9 PXI Bidirectional Handshake ---
    (emit-lit 4 #x10163000)          ; ARM11 PXI base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)              ; PXI_CNT11: FIFO enable
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)              ; PXI_SYNC11: IRQ enable
    (emit-str 6 4 #x08)              ; PXI_SEND11 = summary digest (#xEDF2DC41)
    (emit-lit 0 #xA0009700)          ; IRQ_EN | pulse ARM9 IRQ #12 | sync byte #x97
    (emit-str 0 4 #x00)              ; PXI_SYNC11 -> wakes ARM9 from WFI
    (emit-wfi)                       ; wait for ARM9 PXI_SYNC9 -> GIC SPI #x50

    (emit-lit 5 #x17E00100)          ; GICC base
    (emit-ldr 3 5 #x0C)              ; GICC_IAR == #x50
    (emit-str 3 10 #x84)             ; log11[0x84] = #x00000050
    (emit-ldr 0 4 #x00)              ; PXI_SYNC11
    (emit-and-imm 0 0 #xFF)          ; sync byte == #x79
    (emit-str 0 10 #x88)             ; log11[0x88] = #x00000079
    (emit-ldr 1 4 #x0C)              ; PXI_RECV11 word 0 = ACK token (#x9700ACE9)
    (emit-str 1 10 #x8C)             ; log11[0x8C] = #x9700ACE9
    (emit-ldr 2 4 #x0C)              ; PXI_RECV11 word 1 = reply digest (#x48574BD6)
    (emit-str 2 10 #x90)             ; log11[0x90] = #x48574BD6
    (emit-str 3 5 #x10)              ; GICC_EOIR = #x50
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; 7) Assemble ARM946E-S Program at #x08000000 (literal pool #x08000400)
    (setq *emit-arm9* 1 *emit-pc* a9-base *emit-lit* a9-lit)
    (emit-lit 4 #x10008000)          ; ARM9 PXI base
    (emit-lit 5 #x10001000)          ; ARM9 IRQ9 base
    (emit-lit 10 log9-pa)            ; r10 = log9-pa (#x08001000)
    (emit-ldr 0 5 #x04)              ; IRQ9_IF == #x00001000 (bit 12)
    (emit-str 0 10 #x00)             ; log9[0x00] = #x00001000
    (emit-str 0 5 #x04)              ; W1C ack IRQ9 #12
    (emit-ldr 0 4 #x00)              ; PXI_SYNC9
    (emit-and-imm 0 0 #xFF)          ; sync byte == #x97
    (emit-str 0 10 #x04)             ; log9[0x04] = #x00000097
    (emit-ldr 1 4 #x0C)              ; PXI_RECV9 = digest from ARM11 (#xEDF2DC41)
    (emit-str 1 10 #x08)             ; log9[0x08] = #xEDF2DC41
    (emit-lit 2 #xEDF2DC41)
    (emit-eor 3 1 2)                 ; r3 = 0 on exact digest match
    (emit-str 3 10 #x0C)             ; log9[0x0C] = #x00000000
    (emit-lit 2 #xA5A59797)
    (emit-eor 2 1 2)                 ; r2 = reply digest (#x48574BD6)
    (emit-str 2 10 #x10)             ; log9[0x10] = #x48574BD6
    (emit-lit 0 #x9700ACE9)          ; ACK token
    (emit-str 0 4 #x08)              ; PXI_SEND9 word 0 = #x9700ACE9
    (emit-str 2 4 #x08)              ; PXI_SEND9 word 1 = #x48574BD6
    (emit-lit 0 #xA0007900)          ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #x79
    (emit-str 0 4 #x00)              ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; 8) Configure ARM11 Core 0 (SVC mode + banked stacks) and ARM946E-S (halted in WFI)
    (setf (arm-pc *arm11-0*) a11-base
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) a9-base
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 1)
    (arm-set-mode-r13 *arm11-0* +mode-svc+ #x1FFF2000)
    (arm-set-mode-r13 *arm11-0* +mode-usr+ #x1FFF2800)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ #x1FFF3000)
    (setq *bus-master* 0)

    ;; Step live dual-CPU execution
    (dotimes (i 500) (lle-step))

    ;; 9) Verify both CPUs executed live instructions and parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park)
    (check-eq 4  (arm-pc *arm9*) a9-park)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*) 0)
    (check-eq 7  (logand (arm-cpsr *arm11-0*) #x1F) #x13)
    (check-eq 8  (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #x00000005)
    (check-eq 9  (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)

    ;; 10) Verify Phase 1: MMU L2 Small Page Domain Fault & User-RO Permission Fault + SWI #0x21
    (check-eq 10 (lle-phys-read32 0 (+ log11-pa #x00)) 2)               ; dabt_count == 2
    (check-eq 11 (lle-phys-read32 0 (+ log11-pa #x04)) #x0000001B)      ; DABT #1 DFSR (Dom1 Page Domain Read)
    (check-eq 12 (lle-phys-read32 0 (+ log11-pa #x08)) #xD1000040)      ; DABT #1 DFAR
    (check-eq 13 (lle-phys-read32 0 (+ log11-pa #x0C)) #x000000D3)      ; DABT #1 SPSR_abt (SVC)
    (check-eq 14 (lle-phys-read32 0 (+ log11-pa #x10)) (+ dabt1-pc 8))  ; DABT #1 LR_abt
    (check-eq 15 (lle-phys-read32 0 (+ log11-pa #x14)) #x97AA1101)      ; Page A recovered load
    (check-eq 16 (lle-phys-read32 0 (+ log11-pa #x18)) #x0000080F)      ; DABT #2 DFSR (Dom0 Page Perm Write)
    (check-eq 17 (lle-phys-read32 0 (+ log11-pa #x1C)) #xD0000080)      ; DABT #2 DFAR
    (check-eq 18 (lle-phys-read32 0 (+ log11-pa #x20)) #x000000D0)      ; DABT #2 SPSR_abt (User)
    (check-eq 19 (lle-phys-read32 0 (+ log11-pa #x24)) (+ dabt2-pc 8))  ; DABT #2 LR_abt
    (check-eq 20 (lle-phys-read32 0 (+ log11-pa #x28)) #x97BB2202)      ; Page B User read
    (check-eq 21 (lle-phys-read32 0 (+ log11-pa #x2C)) #x97BB2202)      ; Page B unmodified after User write fault
    (check-eq 22 (lle-phys-read32 0 (+ page-b-pa #x80)) #x97BB2202)     ; Page B phys verify unmodified
    (check-eq 23 (lle-phys-read32 0 (+ log11-pa #x30)) #x97BB55CC)      ; Page B SVC write readback
    (check-eq 24 (lle-phys-read32 0 (+ page-b-pa #x84)) #x97BB55CC)     ; Page B phys verify SVC write
    (check-eq 25 (lle-phys-read32 0 (+ log11-pa #x34)) #x00000021)      ; SWI #0x21 imm
    (check-eq 26 (lle-phys-read32 0 (+ log11-pa #x38)) #x000000D0)      ; SPSR_svc (User)
    (check-eq 27 (lle-phys-read32 0 (+ log11-pa #x3C)) #x00000013)      ; SVC handler mode
    (check-eq 28 (lle-phys-read32 0 (+ log11-pa #x40)) #x00000013)      ; Post-SWI mode (SVC)

    ;; 11) Verify Phase 2: SWP / SWPB + LDREX / STREX / CLREX + UMULL / UMLAL / SMULL / SMLAL
    (check-eq 29 (lle-phys-read32 0 (+ log11-pa #x44)) #x11223344)      ; SWP old word
    (check-eq 30 (lle-phys-read32 0 (+ log11-pa #x48)) #x000000CC)      ; SWPB old byte at +1
    (check-eq 31 (lle-phys-read32 0 (+ log11-pa #x4C)) #xAABB77DD)      ; Word after SWPB
    (check-eq 32 (lle-phys-read32 0 swp-pa)            #xAABB77DD)      ; Phys verify SWP/SWPB
    (check-eq 33 (lle-phys-read32 0 (+ log11-pa #x50)) #x55667788)      ; LDREX initial word
    (check-eq 34 (lle-phys-read32 0 (+ log11-pa #x54)) #x00000000)      ; STREX success status (0)
    (check-eq 35 (lle-phys-read32 0 (+ log11-pa #x58)) #x00000001)      ; STREX after CLREX fail status (1)
    (check-eq 36 (lle-phys-read32 0 (+ log11-pa #x5C)) #x99AABBCC)      ; Exclusive word unchanged after CLREX fail
    (check-eq 37 (lle-phys-read32 0 (+ swp-pa 4))      #x99AABBCC)      ; Phys verify exclusive word
    (check-eq 38 (lle-phys-read32 0 (+ log11-pa #x60)) #x8000000F)      ; UMULL lo
    (check-eq 39 (lle-phys-read32 0 (+ log11-pa #x64)) #x00000002)      ; UMULL hi
    (check-eq 40 (lle-phys-read32 0 (+ log11-pa #x68)) #x30000012)      ; UMLAL lo
    (check-eq 41 (lle-phys-read32 0 (+ log11-pa #x6C)) #x00000004)      ; UMLAL hi
    (check-eq 42 (lle-phys-read32 0 (+ log11-pa #x70)) #xFFD00000)      ; SMULL lo
    (check-eq 43 (lle-phys-read32 0 (+ log11-pa #x74)) #xFFFFFFFD)      ; SMULL hi
    (check-eq 44 (lle-phys-read32 0 (+ log11-pa #x78)) #xFFD01000)      ; SMLAL lo
    (check-eq 45 (lle-phys-read32 0 (+ log11-pa #x7C)) #x00000001)      ; SMLAL hi
    (check-eq 46 (lle-phys-read32 0 (+ log11-pa #x80)) #xEDF2DC41)      ; Summary digest on ARM11

    ;; 12) Verify Phase 3: Dual-CPU ARM11 <-> ARM9 PXI Bidirectional Handshake
    (check-eq 47 (lle-phys-read32 0 (+ log11-pa #x84)) #x00000050)      ; GICC_IAR == #x50
    (check-eq 48 (lle-phys-read32 0 (+ log11-pa #x88)) #x00000079)      ; PXI_SYNC11 recv byte
    (check-eq 49 (lle-phys-read32 0 (+ log11-pa #x8C)) #x9700ACE9)      ; PXI_RECV11 ACK token
    (check-eq 50 (lle-phys-read32 0 (+ log11-pa #x90)) #x48574BD6)      ; PXI_RECV11 reply digest
    (check-eq 51 (lle-phys-read32 1 (+ log9-pa  #x00)) #x00001000)      ; ARM9 IRQ9_IF bit 12
    (check-eq 52 (lle-phys-read32 1 (+ log9-pa  #x04)) #x00000097)      ; PXI_SYNC9 recv byte
    (check-eq 53 (lle-phys-read32 1 (+ log9-pa  #x08)) #xEDF2DC41)      ; PXI_RECV9 digest
    (check-eq 54 (lle-phys-read32 1 (+ log9-pa  #x0C)) #x00000000)      ; ARM9 digest mismatch == 0
    (check-eq 55 (lle-phys-read32 1 (+ log9-pa  #x10)) #x48574BD6)      ; ARM9 computed reply

    ;; 13) Clean final hardware state: zero faults, zero pending IRQs, GICC_IAR == 1023, zero unmapped
    (check-eq 56 *lle-fault* 0)
    (check-eq 57 (arm-irq-line *arm11-0*) 0)
    (check-eq 58 (arm-irq-line *arm9*) 0)
    (check-eq 59 (lle-phys-read32 1 #x10001004) 0)
    (setq *bus-master* 0)
    (check-eq 60 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 61 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-mmu-perm-swp-pxi-batch97)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm11_mmu_perm_swp_pxi_batch97 failed"))
  (say 0 "ctr_lle_live_arm11_mmu_perm_swp_pxi_batch97: PASS")
  nil)

(main)
