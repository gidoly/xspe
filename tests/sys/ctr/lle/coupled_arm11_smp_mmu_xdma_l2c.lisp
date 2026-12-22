;;;; coupled_arm11_smp_mmu_xdma_l2c.lisp - Batch 55 live coupled Dual-Core ARM11 MPCore SMP integration test:
;;;;   Live ARM11 Core 0 + Core 1 integration via lle-step:
;;;;   - Core 0 enables CP15 VMSA MMU (remapping VA #xE0000000 -> FCRAM PA #x20000000, identity MMIO/MPCore/L2C/CDMA0,
;;;;     and high vectors VA #xFFFF0000 -> PA #x1FFF4000), initializes shared FCRAM state with LDREX/STREX spinlock,
;;;;     configures New3DS L2C-310 (#x17E10000: CTRL, AUX_CTRL, INV_WAY, CLEAN_WAY, CACHE_SYNC), and wakes Core 1
;;;;     from WFI via GIC SGI #1 (ICDSGIR #x17E01F00).
;;;;   - Core 1 wakes from WFI, acknowledges SGI #1 (GICC_IAR/EOIR), enables its own CP15 VMSA MMU with a DISTINCT
;;;;     VA mapping (VA #xE1000000 -> SAME shared FCRAM PA #x20000000, high vectors VA #xFFFF0000 -> PA #x1FFF5000),
;;;;     acquires the shared LDREX/STREX spinlock, increments the shared counter, programs its MPCore Private Timer
;;;;     (PPI 29), takes a live Timer IRQ through its MMU-remapped high vector, and sends GIC SGI #2 back to Core 0.
;;;;   - Core 0 wakes from WFI, acknowledges SGI #2 (source CPU 1 -> IAR #x0402), triggers a PL330 CDMA0/XDMA
;;;;     (#x10200000) memory-to-memory DMA transfer (DMAMOV/DMALD/DMAST/DMALP/DMALPEND/DMASEV/DMAEND), takes the
;;;;     live CDMA0 completion GIC SPI #x40 IRQ through its MMU-remapped high vector, runs L2C INV_WAY + CACHE_SYNC,
;;;;     verifies all 16 DMA destination words through its remapped VA #xE0022000, and verifies Core 1's lock/timer
;;;;     telemetry.
;;;;   - Verifies clean final state: both ARM11 cores parked, *lle-fault* == 0, arm-irq-line == 0 on both cores,
;;;;     GICC_IAR == 1023 on both cores, and *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)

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

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 0 *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (lle-phys-write32 0 *emit-lit* val)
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

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

(defun emit-ldr-post4 (rd rn)
  (declare (type u32 rd rn))
  (emit-w (logior #xE4900004 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F (ash (logand rn #xF) 16) (ash (logand rt #xF) 12)))
  nil)

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rt #xF)))
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior #x1A000000 imm24)))
  nil)

(defun emit-mcr-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun emit-spinlock-inc (base-reg)
  "Emit LDREX/STREX spinlock acquire on [BASE-REG+0], increment [BASE-REG+4], release lock."
  (declare (type u32 base-reg))
  (let ((lock-pc *emit-pc*))
    (declare (type u32 lock-pc))
    (emit-ldrex 0 base-reg)
    (emit-cmp-imm 0 0)
    (emit-bne lock-pc)
    (emit-mov 1 1)
    (emit-strex 2 1 base-reg)
    (emit-cmp-imm 2 0)
    (emit-bne lock-pc)
    (emit-ldr 0 base-reg 4)
    (emit-add-imm 0 0 1)
    (emit-str 0 base-reg 4)
    (emit-mov 0 0)
    (emit-str 0 base-reg 0))
  nil)

(defun pl330-emit8 (addr val)
  (declare (type u32 addr) (type u8 val))
  (lle-phys-write8 0 addr val)
  (wrap 32 (+ addr 1)))

(defun pl330-emit32 (addr val)
  (declare (type u32 addr val))
  (let ((p addr))
    (declare (type u32 p))
    (setq p (pl330-emit8 p (logand val #xFF)))
    (setq p (pl330-emit8 p (logand (ash val -8) #xFF)))
    (setq p (pl330-emit8 p (logand (ash val -16) #xFF)))
    (pl330-emit8 p (logand (ash val -24) #xFF))))

(defun build-pl330-m2m (prog-pa src-pa dst-pa words)
  "Assemble PL330 mem-to-mem program at PROG-PA copying WORDS 32-bit words from SRC-PA to DST-PA + DMASEV 0 + DMAEND."
  (declare (type u32 prog-pa src-pa dst-pa words))
  (let ((p prog-pa))
    (declare (type u32 p))
    ;; DMAMOV SAR, src-pa
    (setq p (pl330-emit8 p #xBC)) (setq p (pl330-emit8 p #x00)) (setq p (pl330-emit32 p src-pa))
    ;; DMAMOV CCR, #x00014005 (src_inc=1, src_bsz=4B, dst_inc=1, dst_bsz=4B, blen=1)
    (setq p (pl330-emit8 p #xBC)) (setq p (pl330-emit8 p #x01)) (setq p (pl330-emit32 p #x00014005))
    ;; DMAMOV DAR, dst-pa
    (setq p (pl330-emit8 p #xBC)) (setq p (pl330-emit8 p #x02)) (setq p (pl330-emit32 p dst-pa))
    ;; DMALP lc0, words - 1
    (setq p (pl330-emit8 p #x20)) (setq p (pl330-emit8 p (logand (- words 1) #xFF)))
    ;; DMALD; DMAST
    (setq p (pl330-emit8 p #x04))
    (setq p (pl330-emit8 p #x08))
    ;; DMALPEND lc0, back=2
    (setq p (pl330-emit8 p #x38)) (setq p (pl330-emit8 p #x02))
    ;; DMASEV ev=0
    (setq p (pl330-emit8 p #x34)) (setq p (pl330-emit8 p #x00))
    ;; DMAEND
    (pl330-emit8 p #x00))
  nil)

(defun test-coupled-arm11-smp-mmu-xdma-l2c ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (c0-ttbr0 #x20000000)
        (c1-ttbr0 #x20004000)
        (c0-l2vec #x20008000)
        (c1-l2vec #x20009000)
        (shared-pa #x20020000)
        (c0-log-pa #x20020100)
        (dma-src-pa #x20021000)
        (dma-dst-pa #x20022000)
        (dma-prg-pa #x20023000)
        (c0-shared-va #xE0020000)
        (c0-log-va    #xE0020100)
        (c0-dst-va    #xE0022000)
        (c1-shared-va #xE1020000)
        (core0-park-pc 0)
        (core1-park-pc 0))
    (declare (type u64 u0)
             (type u32 c0-ttbr0 c1-ttbr0 c0-l2vec c1-l2vec
                   shared-pa c0-log-pa dma-src-pa dma-dst-pa dma-prg-pa
                   c0-shared-va c0-log-va c0-dst-va c1-shared-va
                   core0-park-pc core1-park-pc))

    ;; Zero FCRAM working area (#x20020000..#x20023FFF)
    (lle-zero-range shared-pa #x4000)

    ;; Seed PL330 DMA source buffer (16 words) and assemble PL330 program
    (dotimes (i 16)
      (lle-phys-write32 0 (+ dma-src-pa (* i 4)) (+ #xA1100000 i)))
    (build-pl330-m2m dma-prg-pa dma-src-pa dma-dst-pa 16)

    ;; Build Core 0 VMSA L1 + L2 page tables (TTBR0 = #x20000000)
    ;; Domain 0 (Client via DACR #x55555555), AP=3 (#xC00), Section (#x2) -> #xC02
    (lle-phys-write32 0 (+ c0-ttbr0 (ash #x1FF 2)) #x1FF00C02) ; AXI WRAM identity
    (lle-phys-write32 0 (+ c0-ttbr0 (ash #x17E 2)) #x17E00C02) ; MPCore + L2C-310 identity
    (lle-phys-write32 0 (+ c0-ttbr0 (ash #x102 2)) #x10200C02) ; CDMA0/CDMA1 identity
    (lle-phys-write32 0 (+ c0-ttbr0 (ash #xE00 2)) #x20000C02) ; Remapped FCRAM VA #xE00xxxxx -> PA #x200xxxxx
    (lle-phys-write32 0 (+ c0-ttbr0 (ash #xFFF 2)) (logior c0-l2vec 1)) ; Coarse L2 for #xFFF00000..
    (lle-phys-write32 0 (+ c0-l2vec (ash #xF0 2))  #x1FFF4032) ; 4 KiB Small Page: VA #xFFFF0000 -> PA #x1FFF4000

    ;; Build Core 1 VMSA L1 + L2 page tables (TTBR0 = #x20004000)
    (lle-phys-write32 0 (+ c1-ttbr0 (ash #x1FF 2)) #x1FF00C02) ; AXI WRAM identity
    (lle-phys-write32 0 (+ c1-ttbr0 (ash #x17E 2)) #x17E00C02) ; MPCore + L2C-310 identity
    (lle-phys-write32 0 (+ c1-ttbr0 (ash #xE10 2)) #x20000C02) ; DISTINCT VA #xE10xxxxx -> SAME FCRAM PA #x200xxxxx
    (lle-phys-write32 0 (+ c1-ttbr0 (ash #xFFF 2)) (logior c1-l2vec 1)) ; Coarse L2 for #xFFF00000..
    (lle-phys-write32 0 (+ c1-l2vec (ash #xF0 2))  #x1FFF5032) ; 4 KiB Small Page: VA #xFFFF0000 -> PA #x1FFF5000

    ;; Enable GIC interrupts:
    ;; Core 0: SGI #2 (from Core 1) + CDMA0 event 0 GIC SPI #x40
    (gic-enable-core-id 2 0)
    (gic-enable-core-id #x40 0)
    ;; Core 1: SGI #1 (from Core 0) + MPCore Private Timer PPI 29
    (gic-enable-core-id 1 1)
    (gic-enable-core-id 29 1)

    ;; Park ARM9 cleanly in ITCM
    (lle-write32 1 #x00000000 #xEAFFFFFE)

    ;; ---- Core 0 IRQ Vector & Handler at PA #x1FFF4000 (Core 0 VA #xFFFF0000) ----
    (lle-phys-write32 0 #x1FFF4018 #xEA000008) ; IRQ vector -> B #xFFFF0040
    (setq *emit-pc* #x1FFF4040 *emit-lit* #x1FFF4200)
    (emit-w #xE92D400F)                      ; stmfd sp!, {r0-r3, lr}
    (emit-lit 0 #x17E00100)                  ; GICC base
    (emit-ldr 1 0 #x0C)                      ; r1 = GICC_IAR (expect #x0040)
    (emit-lit 2 #x10200000)                  ; CDMA0 base
    (emit-mov 3 1)
    (emit-str 3 2 #x2C)                      ; CDMA0 INTCLR = 1 (deassert SPI #x40)
    (emit-str 1 0 #x10)                      ; GICC_EOIR = r1
    (emit-lit 2 c0-log-va)                   ; Core 0 remapped VA log (#xE0020100)
    (emit-str 1 2 #x1C)                      ; log[7] = core0_dma_iar (#x40)
    (emit-ldr 3 2 #x18)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x18)                      ; log[6] = core0_dma_irqs++
    (emit-w #xE8BD400F)                      ; ldmfd sp!, {r0-r3, lr}
    (emit-w #xE25EF004)                      ; subs pc, lr, #4

    ;; ---- Core 1 IRQ Vector & Handler at PA #x1FFF5000 (Core 1 VA #xFFFF0000) ----
    (lle-phys-write32 0 #x1FFF5018 #xEA000008) ; IRQ vector -> B #xFFFF0040
    (setq *emit-pc* #x1FFF5040 *emit-lit* #x1FFF5200)
    (emit-w #xE92D400F)                      ; stmfd sp!, {r0-r3, lr}
    (emit-lit 0 #x17E00100)                  ; GICC base
    (emit-ldr 1 0 #x0C)                      ; r1 = GICC_IAR (expect 29 = #x1D)
    (emit-lit 2 #x17E00600)                  ; MPCore Private Timer base
    (emit-mov 3 1)
    (emit-str 3 2 #x0C)                      ; PRIV_ISR = 1 (W1C, deassert PPI 29)
    (emit-str 1 0 #x10)                      ; GICC_EOIR = r1
    (emit-lit 2 c1-shared-va)                ; Core 1 distinct remapped VA (#xE1020000)
    (emit-str 1 2 #x10)                      ; shared[4] = core1_timer_iar (29)
    (emit-ldr 3 2 #x0C)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x0C)                      ; shared[3] = core1_timer_irqs++
    (emit-w #xE8BD400F)                      ; ldmfd sp!, {r0-r3, lr}
    (emit-w #xE25EF004)                      ; subs pc, lr, #4

    ;; ---- Core 0 Main Program at PA #x1FF80100 ----
    (setq *emit-pc* #x1FF80100 *emit-lit* #x1FF80500)
    ;; 1) Set up Core 0 IRQ stack (SP_irq = #x1FFF4F00)
    (emit-msr-cpsr-c #xD2)
    (emit-lit 13 #x1FFF4F00)
    (emit-msr-cpsr-c #xD3)

    ;; 2) Enable Core 0 CP15 VMSA MMU + HIVECS (#xFFFF0000 -> PA #x1FFF4000)
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)                   ; TTBCR = 0
    (emit-lit 0 c0-ttbr0)
    (emit-mcr-p15 0 2 0 0)                   ; TTBR0 = #x20000000
    (emit-lit 0 #x55555555)
    (emit-mcr-p15 0 3 0 0)                   ; DACR = all Client
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)                   ; TLBIALL
    (emit-lit 0 #x00052079)
    (emit-mcr-p15 0 1 0 0)                   ; SCTLR = MMU enable + HIVECS

    ;; 3) Initialize shared FCRAM via remapped VA #xE0020000 and run LDREX/STREX increment (16 -> 17)
    (emit-lit 4 c0-shared-va)
    (emit-mov 0 0)
    (emit-str 0 4 #x00)                      ; spinlock = 0
    (emit-mov 0 #x10)
    (emit-str 0 4 #x04)                      ; shared_counter = 16 (#x10)
    (emit-spinlock-inc 4)                    ; shared_counter: 16 -> 17 (#x11)

    ;; 4) Configure L2C-310 (#x17E10000): CTRL, AUX_CTRL, INV_WAY, CACHE_SYNC, enable, CLEAN_WAY
    (emit-lit 5 #x17E10000)
    (emit-lit 6 c0-log-va)
    (emit-ldr 0 5 #x000)                     ; L2C_CACHE_ID (#x410000C8)
    (emit-str 0 6 #x00)                      ; log[0]
    (emit-mov 0 0)
    (emit-str 0 5 #x100)                     ; L2C_CTRL = 0
    (emit-lit 0 #x02060001)
    (emit-str 0 5 #x104)                     ; L2C_AUX_CTRL = #x02060001
    (emit-mov 0 #xFF)
    (emit-str 0 5 #x77C)                     ; L2C_INV_WAY = #xFF
    (emit-mov 0 0)
    (emit-str 0 5 #x730)                     ; L2C_CACHE_SYNC = 0
    (emit-mov 0 1)
    (emit-str 0 5 #x100)                     ; L2C_CTRL = 1 (enable)
    (emit-mov 0 #xFF)
    (emit-str 0 5 #x7BC)                     ; L2C_CLEAN_WAY = #xFF
    (emit-ldr 0 5 #x100) (emit-str 0 6 #x04) ; log[1] = L2C_CTRL (1)
    (emit-ldr 0 5 #x104) (emit-str 0 6 #x08) ; log[2] = L2C_AUX_CTRL (#x02060001)
    (emit-ldr 0 5 #x77C) (emit-str 0 6 #x0C) ; log[3] = L2C_INV_WAY (0)
    (emit-ldr 0 5 #x7BC) (emit-str 0 6 #x10) ; log[4] = L2C_CLEAN_WAY (0)

    ;; 5) Wake Core 1 via GIC SGI #1 (filter=0, target=CPU1, id=1 -> #x00020001)
    (emit-lit 7 #x17E01000)
    (emit-lit 0 #x00020001)
    (emit-str 0 7 #xF00)                     ; GICD_SGIR -> wakes Core 1 from WFI

    ;; 6) Wait in WFI (CPSR.I=1) for Core 1's SGI #2, then ack GICC_IAR/EOIR
    (emit-wfi)
    (emit-lit 7 #x17E00100)
    (emit-ldr 0 7 #x0C)                      ; GICC_IAR (expect #x0402 = SGI #2 from CPU 1)
    (emit-str 0 6 #x14)                      ; log[5] = core0_sgi_iar
    (emit-str 0 7 #x10)                      ; GICC_EOIR

    ;; 7) Unmask IRQ, trigger PL330 CDMA0 (#x10200000) mem-to-mem transfer -> live SPI #x40 IRQ
    (emit-msr-cpsr-c #x53)                   ; SVC mode, IRQ unmasked
    (emit-lit 7 #x10200000)                  ; CDMA0 base
    (emit-mov 0 1)
    (emit-str 0 7 #x020)                     ; CDMA0 INTEN = bit 0 (event 0 -> SPI #x40)
    (emit-lit 0 #x00A00000)                  ; DMAGO ch=0, ns=0
    (emit-str 0 7 #xD08)                     ; DBGINST0
    (emit-lit 0 dma-prg-pa)                  ; physical address of PL330 program
    (emit-str 0 7 #xD0C)                     ; DBGINST1
    (emit-mov 0 0)
    (emit-str 0 7 #xD04)                     ; DBGCMD = 0 -> executes transfer & fires SPI #x40!
    ;; Next instruction runs after Core 0 returns from its live SPI #x40 IRQ handler
    (emit-msr-cpsr-c #xD3)                   ; Mask IRQ again

    ;; 8) Invalidate L2C ways + sync, then verify all 16 DMA words through Core 0 remapped VA #xE0022000
    (emit-mov 0 #xFF)
    (emit-str 0 5 #x77C)                     ; L2C_INV_WAY = #xFF
    (emit-mov 0 0)
    (emit-str 0 5 #x730)                     ; L2C_CACHE_SYNC = 0
    (emit-lit 0 c0-dst-va)                   ; VA #xE0022000 -> PA #x20022000
    (emit-ldr 1 0 #x00) (emit-str 1 6 #x20)  ; log[8] = dma_word0 (#xA1100000)
    (emit-ldr 1 0 #x3C) (emit-str 1 6 #x24)  ; log[9] = dma_word15 (#xA110000F)
    (emit-lit 1 #xA1100000)                  ; expected word
    (emit-mov 2 16)                          ; 16 words
    (emit-mov 3 0)                           ; diff accumulator
    (let ((vloop *emit-pc*))
      (declare (type u32 vloop))
      (emit-ldr-post4 8 0)
      (emit-eor 9 8 1)
      (emit-orr 3 3 9)
      (emit-add-imm 1 1 1)
      (emit-subs-imm 2 2 1)
      (emit-bne vloop))
    (emit-str 3 6 #x28)                      ; log[10] = dma_diff (0)

    ;; 9) Read Core 1's shared counter & telemetry through Core 0's remapped VA #xE0020000
    (emit-ldr 0 4 #x04) (emit-str 0 6 #x2C)  ; log[11] = shared_counter (#x12)
    (emit-ldr 0 4 #x14) (emit-str 0 6 #x30)  ; log[12] = core1_done (#xC01ED04E)
    (emit-ldr 0 4 #x0C) (emit-str 0 6 #x34)  ; log[13] = core1_timer_irqs (1)

    (setq core0-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Core 1 Main Program at PA #x1FF80800 ----
    (setq *emit-pc* #x1FF80800 *emit-lit* #x1FF80C00)
    ;; 1) Start in WFI waiting for Core 0's GIC SGI #1
    (emit-wfi)

    ;; 2) Acknowledge SGI #1 (GICC_IAR/EOIR)
    (emit-lit 7 #x17E00100)
    (emit-ldr 8 7 #x0C)                      ; r8 = GICC_IAR (expect #x0001 = SGI #1 from CPU 0)
    (emit-str 8 7 #x10)                      ; GICC_EOIR

    ;; 3) Set up Core 1 IRQ stack (SP_irq = #x1FFF5F00)
    (emit-msr-cpsr-c #xD2)
    (emit-lit 13 #x1FFF5F00)
    (emit-msr-cpsr-c #xD3)

    ;; 4) Enable Core 1's own CP15 VMSA MMU + HIVECS (#xFFFF0000 -> PA #x1FFF5000)
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)                   ; TTBCR = 0
    (emit-lit 0 c1-ttbr0)
    (emit-mcr-p15 0 2 0 0)                   ; TTBR0 = #x20004000
    (emit-lit 0 #x55555555)
    (emit-mcr-p15 0 3 0 0)                   ; DACR = all Client
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)                   ; TLBIALL
    (emit-lit 0 #x00052079)
    (emit-mcr-p15 0 1 0 0)                   ; SCTLR = MMU enable + HIVECS

    ;; 5) Access shared FCRAM via Core 1's DISTINCT VA #xE1020000 -> PA #x20020000
    (emit-lit 4 c1-shared-va)
    (emit-str 8 4 #x08)                      ; shared[2] = core1_sgi_iar (#x0001)
    (emit-spinlock-inc 4)                    ; LDREX/STREX spinlock + shared_counter: 17 -> 18 (#x12)

    ;; 6) Program Core 1 MPCore Private Timer (#x17E00600, PPI 29) and take live Timer IRQ
    (emit-lit 5 #x17E00600)
    (emit-lit 0 #x000000C0)                  ; load = 192 cycles (3 lle-steps)
    (emit-str 0 5 #x00)                      ; PRIV_LOAD
    (emit-mov 0 1)
    (emit-str 0 5 #x0C)                      ; PRIV_ISR W1C clear
    (emit-mov 0 5)                           ; enable (bit 0) | IRQ enable (bit 2), one-shot
    (emit-str 0 5 #x08)                      ; PRIV_CTL
    (emit-msr-cpsr-c #x53)                   ; Unmask IRQ in SVC mode
    (emit-wfi)                               ; Wait for live PPI 29 IRQ -> vectors to VA #xFFFF0018 (PA #x1FFF5018)
    (emit-msr-cpsr-c #xD3)                   ; Mask IRQ again

    ;; 7) Publish completion magic and send GIC SGI #2 back to Core 0 (filter=0, target=CPU0, id=2 -> #x00010002)
    (emit-lit 0 #xC01ED04E)
    (emit-str 0 4 #x14)                      ; shared[5] = core1_done
    (emit-lit 7 #x17E01000)
    (emit-lit 0 #x00010002)
    (emit-str 0 7 #xF00)                     ; GICD_SGIR -> wakes Core 0 from WFI

    (setq core1-park-pc *emit-pc*)
    (emit-park)

    ;; Launch Core 0, Core 1 (will immediately hit WFI on step 1), and parked ARM9
    (setq *arm11-1-awake* 1)
    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #x1FF80800
          (arm-cpsr *arm11-1*) #xD3
          (arm-halted *arm11-1*) 0
          (arm-pc *arm9*) #x00000000
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 0)

    ;; Phase 1: after 4 lle-steps, Core 1 is halted in WFI while Core 0 is still setting up MMU/L2C
    (dotimes (i 4) (lle-step))
    (check-eq 1 (arm-halted *arm11-1*) 1)
    (check-eq 2 (arm-halted *arm11-0*) 0)

    ;; Phase 2: step until full dual-core SMP + MMU + L2C + Timer IRQ + SGI + PL330 CDMA0 flow completes
    (dotimes (i 350) (lle-step))

    ;; Verify both ARM11 cores reached their park loops cleanly with MMU + HIVECS active
    (check-eq 3  (arm-pc *arm11-0*) core0-park-pc)
    (check-eq 4  (arm-pc *arm11-1*) core1-park-pc)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm11-1*) 0)
    (check-eq 7  (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)
    (check-eq 8  (logand (aref (arm-cp15 *arm11-1*) +cp15-control+) #x2001) #x2001)
    (check-eq 9  (arm-vbase *arm11-0*) #xFFFF0000)
    (check-eq 10 (arm-vbase *arm11-1*) #xFFFF0000)

    ;; Verify clean IRQ & GIC state on BOTH ARM11 cores
    (check-eq 11 (arm-irq-line *arm11-0*) 0)
    (check-eq 12 (arm-irq-line *arm11-1*) 0)
    (setq *bus-master* 0)
    (check-eq 13 (lle-read32 0 #x17E0010C) 1023)
    (setq *bus-master* 1)
    (check-eq 14 (lle-read32 0 #x17E0010C) 1023)

    ;; Verify distinct VA -> same PA MMU translation from both Core 0 and Core 1
    (setq *bus-master* 0)
    (check-eq 15 (lle-read32 0 (+ c0-shared-va #x00)) 0)          ; spinlock released
    (check-eq 16 (lle-read32 0 (+ c0-shared-va #x04)) #x00000012) ; 16 + Core 0 + Core 1 = 18
    (setq *bus-master* 1)
    (check-eq 17 (lle-read32 0 (+ c1-shared-va #x04)) #x00000012) ; Core 1 sees same PA via #xE1020004
    (check-eq 18 (lle-read32 0 (+ c1-shared-va #x08)) #x00000001) ; Core 1 SGI #1 from CPU 0
    (check-eq 19 (lle-read32 0 (+ c1-shared-va #x0C)) #x00000001) ; Core 1 Private Timer IRQ count == 1
    (check-eq 20 (lle-read32 0 (+ c1-shared-va #x10)) #x0000001D) ; Core 1 Timer GICC_IAR == PPI 29
    (check-eq 21 (lle-read32 0 (+ c1-shared-va #x14)) #xC01ED04E) ; Core 1 completion magic
    (setq *bus-master* 0)

    ;; Verify Core 0 L2C-310, SGI #2, PL330 CDMA0 IRQ & DMA telemetry via Core 0 VA #xE0020100
    (check-eq 22 (lle-read32 0 (+ c0-log-va #x00)) #x410000C8)    ; L2C-310 Cache ID
    (check-eq 23 (lle-read32 0 (+ c0-log-va #x04)) #x00000001)    ; L2C_CTRL == 1
    (check-eq 24 (lle-read32 0 (+ c0-log-va #x08)) #x02060001)    ; L2C_AUX_CTRL
    (check-eq 25 (lle-read32 0 (+ c0-log-va #x0C)) #x00000000)    ; L2C_INV_WAY complete
    (check-eq 26 (lle-read32 0 (+ c0-log-va #x10)) #x00000000)    ; L2C_CLEAN_WAY complete
    (check-eq 27 (lle-read32 0 (+ c0-log-va #x14)) #x00000402)    ; Core 0 SGI #2 from CPU 1
    (check-eq 28 (lle-read32 0 (+ c0-log-va #x18)) #x00000001)    ; Core 0 CDMA0 IRQ count == 1
    (check-eq 29 (lle-read32 0 (+ c0-log-va #x1C)) #x00000040)    ; Core 0 CDMA0 GIC SPI #x40
    (check-eq 30 (lle-read32 0 (+ c0-log-va #x20)) #xA1100000)    ; DMA dst[0] via VA #xE0022000
    (check-eq 31 (lle-read32 0 (+ c0-log-va #x24)) #xA110000F)    ; DMA dst[15] via VA #xE002203C
    (check-eq 32 (lle-read32 0 (+ c0-log-va #x28)) #x00000000)    ; Core 0 on-CPU DMA diff == 0
    (check-eq 33 (lle-read32 0 (+ c0-log-va #x2C)) #x00000012)    ; Core 0 observed shared counter
    (check-eq 34 (lle-read32 0 (+ c0-log-va #x30)) #xC01ED04E)    ; Core 0 observed Core 1 done
    (check-eq 35 (lle-read32 0 (+ c0-log-va #x34)) #x00000001)    ; Core 0 observed Core 1 timer IRQs

    ;; Verify all 16 physical DMA destination words + guard word
    (let ((dma-mism 0))
      (declare (type u32 dma-mism))
      (dotimes (i 16)
        (when (/= (lle-phys-read32 0 (+ dma-dst-pa (* i 4))) (+ #xA1100000 i))
          (setq dma-mism (+ dma-mism 1))))
      (check-eq 36 dma-mism 0)
      (check-eq 37 (lle-phys-read32 0 (+ dma-dst-pa #x40)) 0))

    ;; Verify zero faults and zero unmapped accesses across the entire live coupled run
    (check-eq 38 *lle-fault* 0)
    (check-eq 39 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-coupled-arm11-smp-mmu-xdma-l2c)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_arm11_smp_mmu_xdma_l2c failed"))
  (say 0 "ctr_lle_coupled_arm11_smp_mmu_xdma_l2c: PASS")
  nil)

(main)
