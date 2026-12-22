;;;; coupled_arm11_mmu_fault_usr_vfp_pxi.lisp - Batch 56 live coupled ARM11 VMSA MMU Fault Recovery
;;;;   (DABT + PABT), User Mode (USR + SVC), VFPv2 (VMUL/VADD/VMLA.F32) & ARM9 PXI Handoff test:
;;;;   - ARM11 Core 0 enables VFPv2 (CPACR CP10/CP11 full access + FPEXC.EN=1) and CP15 VMSA MMU
;;;;     with HIVECS (#xFFFF0000 -> PA #x1FFF4000, Domain 1 Client enforcing AP/APX/XN).
;;;;   - Triggers a live Data Abort (DABT #xFFFF0010) on unmapped VA #xE0001000: handler verifies
;;;;     DFSR (#x00000017) and FAR (#xE0001000), installs L2 small-page PTE, invalidates TLB
;;;;     (MCR p15,0,r0,c8,c7,0), and resumes via SUBS pc, lr, #8; load succeeds (#x56FA0101).
;;;;   - Triggers a live Prefetch Abort (PABT #xFFFF000C) via BLX to unmapped VA #xE0003000: handler
;;;;     verifies IFSR (#x00000007) and LR_abt-4 (#xE0003000), installs executable L2 PTE, flushes
;;;;     TLB, and resumes via SUBS pc, lr, #4; callee runs and returns #x56FA0111.
;;;;   - Drops to User Mode (USR, CPSR[4:0]=#x10), executes VFPv2 kernel (VMUL.F32 + VADD.F32 +
;;;;     VMLA.F32 -> 3.5*2.0 + 1.25 + 2.0*0.5 = 9.25f = #x41140000), reads USR-RO page #xE0002000
;;;;     (#x11223344), then writes #x41140000 to #xE0002000 -> triggers Permission DABT
;;;;     (DFSR=#x0000081F, FAR=#xE0002000); handler upgrades PTE to AP=3 + TLB flush + resumes;
;;;;     USR write succeeds!
;;;;   - USR mode executes SVC #0x56 -> SVC handler verifies SPSR_svc mode (#x10), SVC imm (#x56),
;;;;     and USR VFP result (#x41140000), forwards it to ARM9 via PXI11->9 + PXI_SYNC11 (#x56),
;;;;     awaits ARM9 ACK (#x41140056) over PXI9->11, and returns to USR via MOVS pc, lr.
;;;;   - Live ARM9 receives #x41140000 + sync byte #x56, verifies exact IEEE-754 float bits, and
;;;;     ACKs back #x41140056 + sync byte #xA9 over PXI9->11.
;;;;   - Verifies clean final state: both CPUs parked, ARM11 back in USR mode, *lle-fault* == 0,
;;;;     arm-irq-line == 0 on both CPUs, GICC_IAR == 1023, and *lle-unmapped* == u0.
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

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (emit-w (logior #xE1500000 (ash (logand rn #xF) 16) (logand rm #xF)))
  nil)

(defun emit-tst-imm12 (rn imm12)
  (declare (type u32 rn imm12))
  (emit-w (logior #xE3100000 (ash (logand rn #xF) 16) (logand imm12 #xFFF)))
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

(defun emit-beq (target)
  (declare (type u32 target))
  (emit-b-cond #x0A000000 target)
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-b-cond #x1A000000 target)
  nil)

(defun emit-blx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF30 (logand rm #xF)))
  nil)

(defun emit-bx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF10 (logand rm #xF)))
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

(defun emit-mrs-spsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE14F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
  nil)

(defun emit-svc (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF)))
  nil)

(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12)))
  nil)

(defun emit-vmov-s-from-r (sn rt)
  (declare (type u32 sn rt))
  (emit-w (logior #xEE000A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vmov-r-from-s (rt sn)
  (declare (type u32 rt sn))
  (emit-w (logior #xEE100A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vfp-f32 (base sd sn sm)
  (declare (type u32 base sd sn sm))
  (emit-w (logior base
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vmul-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-vfp-f32 #xEE200A00 sd sn sm)
  nil)

(defun emit-vadd-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-vfp-f32 #xEE300A00 sd sn sm)
  nil)

(defun emit-vmla-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-vfp-f32 #xEE000A00 sd sn sm)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-coupled-arm11-mmu-fault-usr-vfp-pxi ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (ttbr0     #x20000000)
        (l2-vec    #x20004000)
        (l2-data   #x20005000)
        (log-pa    #x20020000)
        (dabt-pa   #x20021000)
        (ro-pa     #x20022000)
        (pabt-pa   #x20023000)
        (log-va    #xE0000000)
        (dabt-va   #xE0001000)
        (ro-va     #xE0002000)
        (pabt-va   #xE0003000)
        (arm9-log  #x08001000)
        (a11-park  0)
        (a9-park   0))
    (declare (type u64 u0)
             (type u32 ttbr0 l2-vec l2-data log-pa dabt-pa ro-pa pabt-pa
                   log-va dabt-va ro-va pabt-va arm9-log a11-park a9-park))

    ;; Zero page tables and FCRAM working pages
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range log-pa #x4000)

    ;; Seed physical pages:
    ;; - dabt-pa (#x20021000): sentinel read after unmapped DABT recovery
    ;; - ro-pa   (#x20022000): initial sentinel readable from USR before RO->RW upgrade
    (lle-phys-write32 0 dabt-pa #x56FA0101)
    (lle-phys-write32 0 ro-pa   #x11223344)

    ;; Assemble executable subroutine at pabt-pa (#x20023000), called via VA #xE0003000:
    ;;   ADD r0, r0, #0x10; BX lr
    (setq *emit-arm9* 0 *emit-pc* pabt-pa *emit-lit* (+ pabt-pa #x100))
    (emit-add-imm 0 0 #x10)
    (emit-bx 14)

    ;; Build ARM11 VMSA L1 + L2 page tables (all in Domain 1 = Client so AP/APX/XN are enforced):
    ;; - #x1FF00000: AXI WRAM identity, AP=3 (Priv+USR RW), Dom=1, Section -> #x1FF00C22
    ;; - #x20000000: FCRAM identity, AP=1 (Priv RW only), Dom=1, Section -> #x20000422
    ;; - #x10100000: ARM11 MMIO (PXI11) identity, AP=1 (Priv RW), Dom=1 -> #x10100422
    ;; - #x17E00000: MPCore GIC identity, AP=1 (Priv RW), Dom=1 -> #x17E00422
    ;; - #xE0000000: Coarse L2 table l2-data, Dom=1 -> l2-data | (1<<5) | 1
    ;; - #xFFF00000: Coarse L2 table l2-vec, Dom=1 -> l2-vec | (1<<5) | 1
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C22)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00422)
    (lle-phys-write32 0 (+ ttbr0 (ash #xE00 2)) (logior l2-data (ash 1 5) 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec  (ash 1 5) 1))

    ;; L2 high vector page: VA #xFFFF0000 -> PA #x1FFF4000, Small Page, AP=1 (Priv RW), XN=0
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior #x1FFF4000 #x12))

    ;; L2 data/code pages under #xE0000000:
    ;; - Entry 0 (VA #xE0000000): telemetry log-pa, AP=1 (Priv RW), XN=0
    ;; - Entry 1 (VA #xE0001000): 0 (UNMAPPED -> DABT Page Translation Fault)
    ;; - Entry 2 (VA #xE0002000): ro-pa, AP=2 (Priv RW / USR RO), XN=0 -> Permission DABT on USR write
    ;; - Entry 3 (VA #xE0003000): 0 (UNMAPPED -> PABT Page Translation Fault)
    (lle-phys-write32 0 (+ l2-data (ash 0 2)) (logior log-pa #x12))
    (lle-phys-write32 0 (+ l2-data (ash 1 2)) 0)
    (lle-phys-write32 0 (+ l2-data (ash 2 2)) (logior ro-pa  #x22))
    (lle-phys-write32 0 (+ l2-data (ash 3 2)) 0)

    ;; Assemble ARM11 High Vector Table at PA #x1FFF4000 (VA #xFFFF0000):
    ;;   #xFFFF0008 (SVC)  -> B #xFFFF0040 (PA #x1FFF4040)
    ;;   #xFFFF000C (PABT) -> B #xFFFF00C0 (PA #x1FFF40C0)
    ;;   #xFFFF0010 (DABT) -> B #xFFFF0140 (PA #x1FFF4140)
    (setq *emit-arm9* 0 *emit-lit* #x1FFF4300)
    (setq *emit-pc* #x1FFF4008) (emit-b #x1FFF4040)
    (setq *emit-pc* #x1FFF400C) (emit-b #x1FFF40C0)
    (setq *emit-pc* #x1FFF4010) (emit-b #x1FFF4140)

    ;; SVC Handler at PA #x1FFF4040 (VA #xFFFF0040):
    (setq *emit-pc* #x1FFF4040)
    (emit-lit 2 log-va)
    (emit-ldr 3 2 #x1C)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x1C)              ; log[0x1C] = svc_count
    (emit-mrs-spsr 1)
    (emit-and-imm 1 1 #x1F)
    (emit-str 1 2 #x20)              ; log[0x20] = SPSR_svc mode (#x10 USR)
    (emit-sub-imm 3 14 4)
    (emit-ldr 3 3 0)
    (emit-and-imm 3 3 #xFF)
    (emit-str 3 2 #x24)              ; log[0x24] = SVC imm (#x56)
    (emit-lit 4 ro-va)
    (emit-ldr 0 4 0)
    (emit-str 0 2 #x28)              ; log[0x28] = USR VFP result (#x41140000)
    (emit-lit 4 #x10163000)          ; PXI11 base
    (emit-lit 3 #x00005600)          ; PXI_SYNC11 send byte = #x56
    (emit-str 3 4 #x00)
    (emit-str 0 4 #x08)              ; PXI_SEND11 = #x41140000
    (let ((wait-ack *emit-pc*))
      (declare (type u32 wait-ack))
      (emit-ldr 3 4 #x04)            ; PXI_CNT11
      (emit-tst-imm12 3 #xC01)       ; bit 8 (RECV_EMPTY) == #x100
      (emit-bne wait-ack))
    (emit-ldr 0 4 #x0C)              ; r0 = PXI_RECV11 ACK (#x41140056)
    (emit-ldr 3 4 #x00)              ; r3 = PXI_SYNC11 (low byte #xA9)
    (emit-str 0 2 #x2C)              ; log[0x2C] = svc_pxi_ack
    (emit-str 3 2 #x30)              ; log[0x30] = svc_pxi_sync
    (emit-w #xE1B0F00E)              ; MOVS pc, lr (return to USR with ACK in r0)

    ;; PABT Handler at PA #x1FFF40C0 (VA #xFFFF00C0):
    (setq *emit-pc* #x1FFF40C0)
    (emit-w #xE92D003F)              ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 1)           ; r0 = IFSR (c5, c0, 1)
    (emit-sub-imm 1 14 4)            ; r1 = LR_abt - 4 (faulting instruction PC)
    (emit-lit 2 log-va)
    (emit-ldr 3 2 #x38)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x38)              ; log[0x38] = pabt_count
    (emit-str 0 2 #x3C)              ; log[0x3C] = pabt_ifsr (#x00000007)
    (emit-str 1 2 #x40)              ; log[0x40] = pabt_pc (#xE0003000)
    (emit-lit 4 (+ l2-data (ash 3 2)))
    (emit-lit 5 (logior pabt-pa #x32)) ; AP=3 RW/RW, Small Page, XN=0
    (emit-str 5 4 0)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)           ; TLBIALL
    (emit-w #xE8BD003F)              ; LDMFD sp!, {r0-r5}
    (emit-w #xE25EF004)              ; SUBS pc, lr, #4

    ;; DABT Handler at PA #x1FFF4140 (VA #xFFFF0140):
    (setq *emit-pc* #x1FFF4140)
    (emit-w #xE92D003F)              ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 0)           ; r0 = DFSR (c5, c0, 0)
    (emit-mrc-p15 1 6 0 0)           ; r1 = FAR  (c6, c0, 0)
    (emit-lit 2 log-va)
    (emit-ldr 3 2 #x08)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x08)              ; log[0x08] = dabt_count
    (emit-and-imm 4 0 #x0F)
    (emit-cmp-imm 4 7)               ; Page Translation Fault?
    (let ((bne-patch *emit-pc*))
      (declare (type u32 bne-patch))
      (emit-w 0)                     ; placeholder for BNE perm_branch
      ;; Translation fault recovery (VA #xE0001000 -> PA #x20021000, AP=3)
      (emit-str 0 2 #x0C)            ; log[0x0C] = dabt1_dfsr (#x00000017)
      (emit-str 1 2 #x10)            ; log[0x10] = dabt1_far  (#xE0001000)
      (emit-lit 4 (+ l2-data (ash 1 2)))
      (emit-lit 5 (logior dabt-pa #x32))
      (emit-str 5 4 0)
      (let ((b-done-patch *emit-pc*))
        (declare (type u32 b-done-patch))
        (emit-w 0)                   ; placeholder for B dabt_done
        (let ((perm-pc *emit-pc*))
          (declare (type u32 perm-pc))
          ;; Patch BNE perm-pc
          (let ((saved *emit-pc*))
            (declare (type u32 saved))
            (setq *emit-pc* bne-patch)
            (emit-bne perm-pc)
            (setq *emit-pc* saved))
          ;; Permission fault recovery (VA #xE0002000: upgrade AP=2 -> AP=3)
          (emit-str 0 2 #x14)        ; log[0x14] = dabt2_dfsr (#x0000081F)
          (emit-str 1 2 #x18)        ; log[0x18] = dabt2_far  (#xE0002000)
          (emit-lit 4 (+ l2-data (ash 2 2)))
          (emit-lit 5 (logior ro-pa #x32))
          (emit-str 5 4 0)
          (let ((done-pc *emit-pc*))
            (declare (type u32 done-pc))
            ;; Patch B done-pc
            (let ((saved *emit-pc*))
              (declare (type u32 saved))
              (setq *emit-pc* b-done-patch)
              (emit-b done-pc)
              (setq *emit-pc* saved))
            (emit-mov 0 0)
            (emit-mcr-p15 0 8 7 0)   ; TLBIALL
            (emit-w #xE8BD003F)      ; LDMFD sp!, {r0-r5}
            (emit-w #xE25EF008)))))  ; SUBS pc, lr, #8

    ;; Assemble ARM11 Core 0 Main Program at #x1FF80000 (literal pool #x1FF80400)
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80400)
    ;; 1) Enable PXI11 FIFO (#x10163004 = #x8000)
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)
    ;; 2) Enable VFPv2: CPACR (c1,c0,2) = #x00F00000 (CP10+CP11 full access), FPEXC = #x40000000 (EN=1)
    (emit-lit 0 #x00F00000)
    (emit-mcr-p15 0 1 0 2)
    (emit-lit 0 #x40000000)
    (emit-vmsr-fpexc 0)
    ;; 3) Enable CP15 VMSA MMU + HIVECS (Domain 1 = Client -> DACR = #x00000004)
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)           ; TTBCR = 0
    (emit-lit 0 ttbr0)
    (emit-mcr-p15 0 2 0 0)           ; TTBR0 = #x20000000
    (emit-mov 0 4)
    (emit-mcr-p15 0 3 0 0)           ; DACR = Domain 1 Client (01 << 2)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)           ; TLBIALL
    (emit-lit 0 #x00052079)          ; SCTLR: M=1, V=1 (HIVECS #xFFFF0000)
    (emit-mcr-p15 0 1 0 0)
    ;; 4) Trigger Unmapped Data Abort on VA #xE0001000 -> DABT maps PTE + resumes -> r0 = #x56FA0101
    (emit-lit 4 dabt-va)
    (emit-ldr 0 4 0)
    (emit-lit 7 log-va)
    (emit-str 0 7 #x00)              ; log[0x00] = #x56FA0101
    ;; 5) Trigger Unmapped Prefetch Abort on VA #xE0003000 -> PABT maps PTE + resumes -> r0 = #x56FA0111
    (emit-lit 5 pabt-va)
    (emit-blx 5)
    (emit-str 0 7 #x04)              ; log[0x04] = #x56FA0111
    ;; 6) Drop to User Mode (USR, CPSR[4:0]=#x10, I=1, F=1)
    (emit-msr-cpsr-c #xD0)
    ;; 7) Execute VFPv2 FP32 kernel in USR mode:
    ;;    s0=3.5f, s1=2.0f, s2=1.25f, s3=0.5f
    ;;    s4 = (3.5 * 2.0) + 1.25 + (2.0 * 0.5) = 9.25f (#x41140000)
    (emit-lit 0 #x40600000)          ; 3.5f
    (emit-lit 1 #x40000000)          ; 2.0f
    (emit-lit 2 #x3FA00000)          ; 1.25f
    (emit-lit 3 #x3F000000)          ; 0.5f
    (emit-vmov-s-from-r 0 0)
    (emit-vmov-s-from-r 1 1)
    (emit-vmov-s-from-r 2 2)
    (emit-vmov-s-from-r 3 3)
    (emit-vmul-f32 4 0 1)            ; s4 = 7.0f
    (emit-vadd-f32 4 4 2)            ; s4 = 8.25f
    (emit-vmla-f32 4 1 3)            ; s4 = 9.25f (#x41140000)
    (emit-vmov-r-from-s 0 4)         ; r0 = #x41140000
    ;; 8) Read USR-RO page #xE0002000 (succeeds: r6 = #x11223344), then write r0 -> Permission DABT -> upgraded!
    (emit-lit 5 ro-va)
    (emit-ldr 6 5 0)
    (emit-str 0 5 0)                 ; triggers Permission DABT -> resumes & writes #x41140000
    (emit-str 6 5 4)                 ; writes pre-fault RO read sentinel #x11223344 to [ro-va+4]
    ;; 9) Escalate to SVC via SVC #0x56 -> forwards #x41140000 to ARM9 over PXI, returns ACK in r0
    (emit-svc #x56)
    (emit-str 0 5 8)                 ; stores ARM9 ACK (#x41140056) to [ro-va+8]
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; Assemble Live ARM9 Program at #x08000000 (literal pool #x08000200)
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000200)
    (emit-lit 4 #x10008000)          ; PXI9 base
    (emit-lit 0 #x00008000)          ; PXI_CNT9 FIFO enable
    (emit-str 0 4 #x04)
    (let ((wait-rx *emit-pc*))
      (declare (type u32 wait-rx))
      (emit-ldr 3 4 #x04)            ; PXI_CNT9
      (emit-tst-imm12 3 #xC01)       ; bit 8 (RECV_EMPTY) == #x100
      (emit-bne wait-rx))
    (emit-ldr 0 4 #x0C)              ; r0 = PXI_RECV9 (#x41140000)
    (emit-ldr 1 4 #x00)              ; r1 = PXI_SYNC9 (low byte #x56)
    (emit-lit 5 arm9-log)
    (emit-str 0 5 #x00)              ; arm9_log[0x00] = received float bits
    (emit-str 1 5 #x04)              ; arm9_log[0x04] = PXI_SYNC9
    (emit-lit 2 #x41140000)          ; expected 9.25f IEEE-754 bits
    (emit-cmp-reg 0 2)
    (let ((neq-patch *emit-pc*))
      (declare (type u32 neq-patch))
      (emit-w 0)                     ; placeholder for BNE bad_ack
      (emit-lit 2 #x41140056)        ; good ACK
      (let ((send-patch *emit-pc*))
        (declare (type u32 send-patch))
        (emit-w 0)                   ; placeholder for B send_ack
        (let ((bad-pc *emit-pc*))
          (declare (type u32 bad-pc))
          (let ((saved *emit-pc*))
            (declare (type u32 saved))
            (setq *emit-pc* neq-patch)
            (emit-bne bad-pc)
            (setq *emit-pc* saved))
          (emit-lit 2 #xBAD00000)
          (let ((send-pc *emit-pc*))
            (declare (type u32 send-pc))
            (let ((saved *emit-pc*))
              (declare (type u32 saved))
              (setq *emit-pc* send-patch)
              (emit-b send-pc)
              (setq *emit-pc* saved))
            (emit-lit 3 #x0000A900)  ; PXI_SYNC9 send byte = #xA9
            (emit-str 3 4 #x00)
            (emit-str 2 4 #x08)      ; PXI_SEND9 = ACK
            (emit-str 2 5 #x08)      ; arm9_log[0x08] = sent ACK
            (setq a9-park *emit-pc*)
            (emit-park)))))

    ;; Configure ARM11 Core 0 (SVC mode + banked stacks) and ARM9
    (setf (arm-pc *arm11-0*) #x1FF80000
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x08000000
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 0)
    (arm-set-mode-r13 *arm11-0* +mode-svc+ #x1FFF2000)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ #x1FFF3000)
    (arm-set-mode-r13 *arm11-0* +mode-usr+ #x1FFF1000)
    (setq *bus-master* 0)

    ;; Step coupled ARM11 + ARM9 execution
    (dotimes (i 250) (lle-step))

    ;; 1) Both CPUs parked cleanly; ARM11 back in USR mode with MMU + HIVECS + VFPv2 active
    (check-eq 1  (arm-pc *arm11-0*) a11-park)
    (check-eq 2  (arm-pc *arm9*) a9-park)
    (check-eq 3  (logand (arm-cpsr *arm11-0*) #x1F) #x10)
    (check-eq 4  (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)
    (check-eq 5  (arm-vbase *arm11-0*) #xFFFF0000)
    (check-eq 6  (aref (arm-cp15 *arm11-0*) +cp15-cpacr+) #x00F00000)
    (check-eq 7  (arm-fpexc *arm11-0*) #x40000000)

    ;; 2) Unmapped DABT + Unmapped PABT + USR-RO Permission DABT recovery telemetry
    (check-eq 8  (lle-phys-read32 0 (+ log-pa #x00)) #x56FA0101) ; post-DABT load value
    (check-eq 9  (lle-phys-read32 0 (+ log-pa #x04)) #x56FA0111) ; post-PABT callee return
    (check-eq 10 (lle-phys-read32 0 (+ log-pa #x08)) 2)          ; dabt_count == 2
    (check-eq 11 (lle-phys-read32 0 (+ log-pa #x0C)) #x00000017) ; DABT1 DFSR (Dom1 Page Translation Read)
    (check-eq 12 (lle-phys-read32 0 (+ log-pa #x10)) #xE0001000) ; DABT1 FAR
    (check-eq 13 (lle-phys-read32 0 (+ log-pa #x14)) #x0000081F) ; DABT2 DFSR (Dom1 Page Permission Write)
    (check-eq 14 (lle-phys-read32 0 (+ log-pa #x18)) #xE0002000) ; DABT2 FAR
    (check-eq 15 (lle-phys-read32 0 (+ log-pa #x38)) 1)          ; pabt_count == 1
    (check-eq 16 (lle-phys-read32 0 (+ log-pa #x3C)) #x00000007) ; PABT IFSR (Page Translation Fault)
    (check-eq 17 (lle-phys-read32 0 (+ log-pa #x40)) #xE0003000) ; PABT faulting PC

    ;; 3) USR VFPv2 result & upgraded page writes
    (check-eq 18 (lle-phys-read32 0 (+ ro-pa #x00)) #x41140000)  ; 9.25f IEEE-754 written by USR
    (check-eq 19 (lle-phys-read32 0 (+ ro-pa #x04)) #x11223344)  ; pre-upgrade RO read sentinel
    (check-eq 20 (lle-phys-read32 0 (+ ro-pa #x08)) #x41140056)  ; ARM9 PXI ACK returned to USR

    ;; 4) SVC #0x56 + ARM11->ARM9->ARM11 PXI handoff telemetry
    (check-eq 21 (lle-phys-read32 0 (+ log-pa #x1C)) 1)          ; svc_count == 1
    (check-eq 22 (lle-phys-read32 0 (+ log-pa #x20)) #x10)       ; SVC entered from USR mode
    (check-eq 23 (lle-phys-read32 0 (+ log-pa #x24)) #x56)       ; SVC immediate == #x56
    (check-eq 24 (lle-phys-read32 0 (+ log-pa #x28)) #x41140000) ; SVC read USR VFP result
    (check-eq 25 (lle-phys-read32 0 (+ log-pa #x2C)) #x41140056) ; SVC received ARM9 PXI ACK
    (check-eq 26 (logand (lle-phys-read32 0 (+ log-pa #x30)) #xFF) #xA9) ; PXI_SYNC11 byte from ARM9

    ;; 5) Live ARM9 verification telemetry
    (check-eq 27 (lle-phys-read32 1 (+ arm9-log #x00)) #x41140000) ; ARM9 received exact 9.25f bits
    (check-eq 28 (logand (lle-phys-read32 1 (+ arm9-log #x04)) #xFF) #x56) ; ARM9 saw PXI_SYNC11 byte #x56
    (check-eq 29 (lle-phys-read32 1 (+ arm9-log #x08)) #x41140056) ; ARM9 sent ACK

    ;; 6) Clean final state: zero faults, zero IRQ lines, GICC_IAR == 1023, zero unmapped accesses
    (check-eq 30 *lle-fault* 0)
    (check-eq 31 (arm-irq-line *arm11-0*) 0)
    (check-eq 32 (arm-irq-line *arm9*) 0)
    (setq *bus-master* 0)
    (check-eq 33 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 34 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-coupled-arm11-mmu-fault-usr-vfp-pxi)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_arm11_mmu_fault_usr_vfp_pxi failed"))
  (say 0 "ctr_lle_coupled_arm11_mmu_fault_usr_vfp_pxi: PASS")
  nil)

(main)
