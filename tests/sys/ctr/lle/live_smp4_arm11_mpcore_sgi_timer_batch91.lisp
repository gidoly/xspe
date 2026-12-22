;;;; live_smp4_arm11_mpcore_sgi_timer_batch91.lisp - 3DS (CTR) LLE Batch 91:
;;;;   Live Multi-Core 4x ARM11 MPCore SMP (Cores 0..3) + Live ARM946E-S LLE Integration Test:
;;;;   - All 4 ARM11 MPCore CPUs (Cores 0..3) execute live ARMv6K machine code concurrently via lle-step:
;;;;     1) Core 0 (#x1FF80000):
;;;;        * Reads MPIDR (MRC p15, 0, r1, c0, c0, 5 -> 0), enables SCU (#x17E00000 = 1), verifies
;;;;          SCU_CONFIG (#x17E00004 == 3, 4 CPUs) and SCU_CTRL (#x17E00000 == 1).
;;;;        * Initializes its per-core stack in AXI WRAM (SP = #x1FF82000), verifies push/pop roundtrip
;;;;          (#x57AC0000), and logs SP + stack tag to shared AXI WRAM (#x1FF81000).
;;;;        * Programs its per-core MPCore Private Timer (#x17E00600, LOAD=#xC0, CTL=5 one-shot+IRQ),
;;;;          halts in WFI, wakes on PPI #x1D (29), acks GICC_IAR (#x1D), clears PRIV_ISR (#x17E0060C),
;;;;          writes GICC_EOIR, and logs #x1D to shared AXI WRAM.
;;;;        * Powers on Cores 2 & 3 via PDN_LGR_CPU_CNT2/3 (#x10141312/#x10141313 -> #x31) and
;;;;          broadcasts GIC SGI #3 via GICD_SGIR (#x17E01F00 = #x01000003, filter=1 all other CPUs),
;;;;          waking Cores 1..3 from live WFI.
;;;;        * Joins Cores 1..3 in a live 4-core LDREX/STREX atomic counter increment (#x1FF81000 -> 4)
;;;;          + bitmask OR (#x1FF81004 -> #xF) + ARMv6K DMB (MCR p15, 0, r0, c7, c10, 5) + barrier.
;;;;        * Collects distinct completion SGIs from Cores 1..3 (SGI #4 -> #x0404, SGI #5 -> #x0805,
;;;;          SGI #6 -> #x0C06), sends #x914C000F to ARM9 via PXI11->9 (#x10163000 + PXI_SYNC11 IRQ 12),
;;;;          waits in WFI for ARM9's PXI_SYNC9 ACK (GIC SPI #x50), logs ACK, and parks cleanly.
;;;;     2) Cores 1, 2, 3 (#x1FF80400, #x1FF80600, #x1FF80800):
;;;;        * Enter live WFI on step 1; woken simultaneously by Core 0's GICD_SGIR broadcast (#x01000003).
;;;;        * Acknowledge SGI #3 (GICC_IAR == #x0003 / GICC_EOIR), read MPIDR (1..3), initialize
;;;;          per-core AXI WRAM stacks (SP = #x1FF82400 / #x1FF82800 / #x1FF82C00) with push/pop tags.
;;;;        * Each core runs its own per-core MPCore Private Timer (#x17E00600, PPI #x1D) WFI wakeup,
;;;;          acks GICC_IAR (#x1D), clears PRIV_ISR, and writes its per-core timer log.
;;;;        * Participate in the live 4-core LDREX/STREX atomic counter + bitmask + DMB barrier in
;;;;          shared AXI WRAM, send completion SGIs (#4/#5/#6) back to Core 0, and park cleanly.
;;;;     3) ARM946E-S (#x08000000):
;;;;        * Enables ARM9 IRQ 12 (PXI_SYNC11) + PXI9 and halts in WFI.
;;;;        * Wakes on Core 0's PXI_SYNC11 IRQ 12, clears IF bit 12, reads PXI_SYNC9 (#x91) &
;;;;          PXI_RECV9 (#x914C000F), verifies shared AXI WRAM barrier_count (4) & core_mask (#xF),
;;;;          stamps #xA9910004 in AXI WRAM, replies #xA991000F + PXI_SYNC9 (#xA9, SPI #x50), and parks.
;;;;   - Verifies clean final state: all 5 CPUs parked & unhalted, *lle-fault* == 0, arm-irq-line == 0
;;;;     on all 5 CPUs, GICC_IAR == 1023 on all 4 ARM11 cores, and *lle-unmapped* == u0.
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

(defun emit-mov-lsl-reg (rd rm rs)
  (declare (type u32 rd rm rs))
  (emit-w (logior #xE1A00010 (ash (logand rd #xF) 12) (ash (logand rs #xF) 8) (logand rm #xF)))
  nil)

(defun emit-mov-lsl-imm (rd rm imm5)
  (declare (type u32 rd rm imm5))
  (emit-w (logior #xE1A00000 (ash (logand rd #xF) 12) (ash (logand imm5 #x1F) 7) (logand rm #xF)))
  nil)

(defun emit-mov-lsr-imm (rd rm imm5)
  (declare (type u32 rd rm imm5))
  (emit-w (logior #xE1A00020 (ash (logand rd #xF) 12) (ash (logand imm5 #x1F) 7) (logand rm #xF)))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-reg-lsl (rd rn rm imm5)
  (declare (type u32 rd rn rm imm5))
  (emit-w (logior #xE0800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand imm5 #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-orr-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (emit-w (logior #xE1500000 (ash (logand rn #xF) 16) (logand rm #xF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F (ash (logand rn #xF) 16) (ash (logand rt #xF) 12)))
  nil)

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rt #xF)))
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

(defun emit-beq (target)
  (declare (type u32 target))
  (emit-b-cond #x0A000000 target)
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

(defun emit-dmb ()
  ;; ARMv6K Data Memory Barrier: MCR p15, 0, r0, c7, c10, 5
  (emit-mov 0 0)
  (emit-mcr-p15 0 7 10 5)
  nil)

(defun emit-wfi ()
  ;; MCR p15, 0, r0, c7, c0, 4
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  ;; B .
  (emit-w #xEAFFFFFE)
  nil)

(defun emit-init-stack-and-log ()
  "Initialize per-core AXI WRAM stack SP = #x1FF82000 + (MPIDR << 10), verify push/pop, log SP & tag (r8=#x1FF81000, r1=mpidr)."
  (emit-lit 0 #x1FF82000)
  (emit-add-reg-lsl 13 0 1 10)      ; SP = #x1FF82000 + (mpidr << 10)
  (emit-add-imm 9 8 #x20)
  (emit-str-idx4 13 9 1)            ; [shared+0x20 + mpidr*4] = SP
  (emit-lit 0 #x57AC0000)
  (emit-orr-reg 0 0 1)              ; r0 = #x57AC0000 | mpidr
  (emit-sub-imm 13 13 4)            ; push onto per-core stack
  (emit-str 0 13 0)
  (emit-ldr 2 13 0)                 ; pop back from per-core stack
  (emit-add-imm 13 13 4)
  (emit-add-imm 9 8 #x30)
  (emit-str-idx4 2 9 1)             ; [shared+0x30 + mpidr*4] = #x57AC0000 | mpidr
  nil)

(defun emit-priv-timer-wfi ()
  "Program per-core MPCore Private Timer (#x17E00600, PPI #x1D), wake from WFI, ack GIC & PRIV_ISR, log #x1D -> r4."
  (emit-lit 5 #x17E00600)           ; Banked per-core MPCore Private Timer base
  (emit-lit 0 #x000000C0)           ; LOAD = 192 cycles (3 lle-steps at +lle-cpi+ = 64)
  (emit-str 0 5 #x00)               ; PRIV_LOAD
  (emit-mov 0 1)
  (emit-str 0 5 #x0C)               ; PRIV_ISR W1C clear
  (emit-mov 0 5)                    ; CTL = enable (bit 0) | IRQ enable (bit 2), one-shot
  (emit-str 0 5 #x08)               ; PRIV_CTL
  (emit-wfi)                        ; Halt until per-core PPI #x1D wakes this CPU
  (emit-ldr 4 10 #x0C)              ; r4 = GICC_IAR (#x0000001D)
  (emit-mov 0 1)
  (emit-str 0 5 #x0C)               ; PRIV_ISR W1C clear (deassert PPI #x1D)
  (emit-str 4 10 #x10)              ; GICC_EOIR = r4
  (emit-add-imm 9 8 #x40)
  (emit-str-idx4 4 9 1)             ; [shared+0x40 + mpidr*4] = #x1D
  nil)

(defun emit-4core-barrier ()
  "Emit live 4-core LDREX/STREX atomic counter + bitmask + DMB + spin barrier in shared AXI WRAM (r8=#x1FF81000, r1=mpidr, r3=iar)."
  ;; 1) Atomic increment [r8 + 0] (barrier_count: 0 -> 4)
  (let ((inc-pc *emit-pc*))
    (declare (type u32 inc-pc))
    (emit-ldrex 0 8)
    (emit-add-imm 0 0 1)
    (emit-strex 2 0 8)
    (emit-cmp-imm 2 0)
    (emit-bne inc-pc))
  ;; 2) Atomic bitmask OR [r8 + 4] (core_mask |= 1 << mpidr)
  (emit-add-imm 9 8 4)
  (emit-mov 5 1)
  (emit-mov-lsl-reg 5 5 1)
  (let ((mask-pc *emit-pc*))
    (declare (type u32 mask-pc))
    (emit-ldrex 0 9)
    (emit-orr-reg 0 0 5)
    (emit-strex 2 0 9)
    (emit-cmp-imm 2 0)
    (emit-bne mask-pc))
  ;; 3) ARMv6K Data Memory Barrier
  (emit-dmb)
  ;; 4) Store per-core signature (#x91C00000 | (mpidr << 16) | r3) at [r8 + 0x10 + mpidr*4]
  (emit-lit 0 #x91C00000)
  (emit-mov-lsl-imm 2 1 16)
  (emit-orr-reg 0 0 2)
  (emit-orr-reg 0 0 3)
  (emit-add-imm 9 8 #x10)
  (emit-str-idx4 0 9 1)
  ;; 5) Spin until all 4 cores arrive ([r8 + 0] == 4)
  (let ((wait-pc *emit-pc*))
    (declare (type u32 wait-pc))
    (emit-ldr 0 8 0)
    (emit-cmp-imm 0 4)
    (emit-bne wait-pc))
  ;; 6) Post-barrier DMB
  (emit-dmb)
  nil)

(defun emit-secondary-core (code-pc lit-pc sgi-reply-id)
  "Assemble secondary ARM11 core (1..3): WFI -> wake on SGI #3 -> MPIDR -> stack -> PrivTimer PPI #x1D -> 4-core barrier -> reply SGI -> park."
  (declare (type u32 code-pc lit-pc sgi-reply-id))
  (setq *emit-arm9* 0 *emit-pc* code-pc *emit-lit* lit-pc)
  ;; Halt immediately in WFI on step 1 until Core 0 broadcasts GICD_SGIR #3
  (emit-wfi)
  (emit-lit 8  #x1FF81000)          ; Shared AXI WRAM block
  (emit-lit 10 #x17E00100)          ; GICC base
  (emit-lit 11 #x17E01F00)          ; GICD_SGIR
  ;; Acknowledge broadcast SGI #3 from Core 0
  (emit-ldr 3 10 #x0C)              ; r3 = GICC_IAR (#x00000003)
  (emit-str 3 10 #x10)              ; GICC_EOIR
  ;; Read MPIDR (MRC p15, 0, r1, c0, c0, 5 -> 1, 2, or 3)
  (emit-mrc-p15 1 0 0 5)
  ;; Initialize per-core stack & stack roundtrip check
  (emit-init-stack-and-log)
  ;; Fire per-core MPCore Private Timer (PPI #x1D) & wake from WFI
  (emit-priv-timer-wfi)
  ;; Join 4-core LDREX/STREX atomic barrier in shared AXI WRAM
  (emit-4core-barrier)
  ;; Send per-core completion SGI (filter=0, target=bit 0 [Core 0])
  (emit-lit 0 (logior #x00010000 (logand sgi-reply-id #xF)))
  (emit-str 0 11 0)                 ; GICD_SGIR
  (let ((park-pc *emit-pc*))
    (declare (type u32 park-pc))
    (emit-park)
    park-pc))

(defun test-live-smp4-arm11-mpcore-sgi-timer-batch91 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (shared #x1FF81000)
        (a9-log #x08000300)
        (c0-park 0)
        (c1-park 0)
        (c2-park 0)
        (c3-park 0)
        (a9-park 0))
    (declare (type u64 u0)
             (type u32 shared a9-log c0-park c1-park c2-park c3-park a9-park))

    ;; Enable GIC interrupts:
    ;;   Core 0: PPI #x1D (Private Timer), SGIs 4/5/6 (Cores 1..3 completion), SPI #x50 (PXI_SYNC9)
    ;;   Cores 1..3: SGI #3 (Core 0 wake broadcast) + PPI #x1D (per-core Private Timer)
    (gic-enable-core-id 29 0)
    (gic-enable-core-id 4 0)
    (gic-enable-core-id 5 0)
    (gic-enable-core-id 6 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 3 1)
    (gic-enable-core-id 29 1)
    (gic-enable-core-id 3 2)
    (gic-enable-core-id 29 2)
    (gic-enable-core-id 3 3)
    (gic-enable-core-id 29 3)

    ;; ---- Assemble ARM11 Cores 1, 2, 3 in AXI WRAM ----
    (setq c1-park (emit-secondary-core #x1FF80400 #x1FF80580 4))
    (setq c2-park (emit-secondary-core #x1FF80600 #x1FF80780 5))
    (setq c3-park (emit-secondary-core #x1FF80800 #x1FF80980 6))

    ;; ---- Assemble ARM11 Core 0 at #x1FF80000 (literal pool #x1FF80300) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80300)
    (emit-lit 8  shared)            ; r8  = #x1FF81000 (shared AXI WRAM)
    (emit-lit 10 #x17E00100)        ; r10 = GICC base
    ;; 1) Read MPIDR (0), enable SCU (#x17E00000 = 1), log SCU_CONFIG (#x17E00004 == 3) & SCU_CTRL (1)
    (emit-mrc-p15 1 0 0 5)
    (emit-lit 4 #x17E00000)         ; SCU base
    (emit-mov 0 1)
    (emit-str 0 4 #x00)             ; SCU_CTRL = 1
    (emit-ldr 0 4 #x04)             ; SCU_CONFIG -> 3 (4 CPUs)
    (emit-str 0 8 #x08)             ; [shared+0x08] = 3
    (emit-ldr 0 4 #x00)             ; SCU_CTRL -> 1
    (emit-str 0 8 #x0C)             ; [shared+0x0C] = 1
    ;; 2) Initialize Core 0 stack & stack roundtrip check
    (emit-init-stack-and-log)
    ;; 3) Program Core 0 MPCore Private Timer (#x17E00600, PPI #x1D), wake from WFI, save #x1D in r3
    (emit-priv-timer-wfi)
    (emit-mov-lsl-imm 3 4 0)        ; r3 = #x1D (Core 0 PPI ack for barrier signature)
    ;; 4) Power on Cores 2 & 3 via PDN_LGR_CPU_CNT2/3 and broadcast GIC SGI #3 to Cores 1..3
    (emit-lit 4 #x10141300)
    (emit-mov 0 1)
    (emit-strb 0 4 #x12)            ; PDN_LGR_CPU_CNT2 = 1 -> #x31
    (emit-strb 0 4 #x13)            ; PDN_LGR_CPU_CNT3 = 1 -> #x31
    (emit-lit 4 #x17E01F00)         ; GICD_SGIR
    (emit-lit 0 #x01000003)         ; filter=1 (all other CPUs), SGI #3
    (emit-str 0 4 0)                ; Wakes Cores 1, 2, 3 from WFI
    ;; 5) Join 4-core LDREX/STREX atomic barrier in shared AXI WRAM
    (emit-4core-barrier)
    ;; 6) Collect all 3 completion SGIs from Cores 1..3 (#x0404, #x0805, #x0C06)
    (emit-mov 6 0)                  ; received count = 0
    (emit-lit 7 1023)               ; spurious IAR sentinel
    (let ((sgi-loop *emit-pc*))
      (declare (type u32 sgi-loop))
      (emit-ldr 3 10 #x0C)          ; GICC_IAR
      (emit-cmp-reg 3 7)
      (emit-beq sgi-loop)
      (emit-str 3 10 #x10)          ; GICC_EOIR
      (emit-mov-lsr-imm 0 3 10)     ; r0 = src_cpu (1..3)
      (emit-and-imm 0 0 3)
      (emit-add-imm 9 8 #x4C)       ; [shared + 0x4C + src_cpu*4] -> +0x50/+0x54/+0x58
      (emit-str-idx4 3 9 0)
      (emit-add-imm 6 6 1)
      (emit-cmp-imm 6 3)
      (emit-bne sgi-loop))
    ;; 7) Send 4-core summary (#x914C0000 | core_mask) to ARM9 via PXI11->9 + PXI_SYNC11 (IRQ 12)
    (emit-lit 4 #x10163000)         ; PXI11 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)             ; PXI_CNT11 FIFO enable
    (emit-ldr 1 8 #x04)             ; r1 = core_mask (#x0000000F)
    (emit-lit 0 #x914C0000)
    (emit-orr-reg 0 0 1)            ; r0 = #x914C000F
    (emit-str 0 4 #x08)             ; PXI_SEND11
    (emit-lit 0 #xA0009100)         ; bit 31 IRQ_EN | bit 29 ARM9 IRQ 12 | sync byte #x91
    (emit-str 0 4 #x00)             ; PXI_SYNC11
    ;; 8) Wait in WFI for ARM9's PXI_SYNC9 -> GIC SPI #x50 ACK
    (emit-wfi)
    (emit-ldr 3 10 #x0C)            ; GICC_IAR -> #x50
    (emit-str 3 10 #x10)            ; GICC_EOIR
    (emit-str 3 8 #x6C)             ; [shared+0x6C] = #x50
    (emit-ldrb 0 4 #x00)            ; PXI_SYNC11 byte 0 -> #xA9
    (emit-str 0 8 #x70)             ; [shared+0x70] = #xA9
    (emit-ldr 0 4 #x0C)             ; PXI_RECV11 -> #xA991000F
    (emit-str 0 8 #x74)             ; [shared+0x74] = ARM9 PXI ACK
    (setq c0-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM946E-S Program in ARM9 WRAM (#x08000000, literal pool #x08000200) ----
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000200)
    ;; 1) Enable ARM9 IRQ 12 (PXI_SYNC11) & PXI9, then halt in WFI
    (emit-lit 5 #x10001000)         ; ARM9 IRQ controller base (IE=+0, IF=+4)
    (emit-lit 0 #x00001000)         ; bit 12 = PXI_SYNC11
    (emit-str 0 5 #x00)             ; IE = #x1000
    (emit-lit 4 #x10008000)         ; PXI9 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)             ; PXI_CNT9 FIFO enable
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)             ; PXI_SYNC9 IRQ_EN
    (emit-wfi)                      ; Halt until Core 0 finishes 4-core SMP + timers & rings PXI_SYNC11
    ;; 2) Woke on IRQ 12: clear IF bit 12, read PXI9 & verify shared AXI WRAM barrier_count & core_mask
    (emit-lit 0 #x00001000)
    (emit-str 0 5 #x04)             ; IF clear bit 12
    (emit-lit 8 shared)             ; r8 = #x1FF81000 (shared AXI WRAM)
    (emit-ldrb 2 4 #x00)            ; PXI_SYNC9 byte 0 (#x91)
    (emit-ldr 3 4 #x0C)             ; PXI_RECV9 (#x914C000F)
    (emit-ldr 6 8 #x00)             ; barrier_count (4)
    (emit-ldr 7 8 #x04)             ; core_mask (#xF)
    (emit-str 6 8 #x60)             ; [shared+0x60] = 4
    (emit-str 7 8 #x64)             ; [shared+0x64] = #xF
    (emit-lit 0 #xA9910000)
    (emit-orr-reg 0 0 6)            ; #xA9910004
    (emit-str 0 8 #x68)             ; [shared+0x68] = #xA9910004
    (emit-lit 1 a9-log)             ; r1 = #x08000300 (ARM9 WRAM log)
    (emit-str 2 1 #x00)             ; [a9-log+0x00] = #x91
    (emit-str 3 1 #x04)             ; [a9-log+0x04] = #x914C000F
    ;; 3) Send ACK (#xA9910000 | core_mask) back to Core 0 over PXI9->11 + PXI_SYNC9 (#xA9, SPI #x50)
    (emit-lit 0 #xA9910000)
    (emit-orr-reg 0 0 7)            ; #xA991000F
    (emit-str 0 4 #x08)             ; PXI_SEND9
    (emit-lit 0 #xA000A900)         ; bit 31 IRQ_EN | bit 29 SPI #x50 | sync byte #xA9
    (emit-str 0 4 #x00)             ; PXI_SYNC9
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Initialize all 5 CPUs: all 4 ARM11 cores + ARM9 live ----
    (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #x1FF80400 (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) #x1FF80600 (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) #x1FF80800 (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    #x08000000 (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    0)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; Phase 1 (2 steps): Cores 1..3 execute live WFI on step 1 and halt; Core 0 is actively running
    (dotimes (i 2) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 0)
    (check-eq 2 (arm-halted *arm11-1*) 1)
    (check-eq 3 (arm-halted *arm11-2*) 1)
    (check-eq 4 (arm-halted *arm11-3*) 1)

    ;; Phase 2 (+48 steps = 50 total): Core 0's Private Timer PPI #x1D has fired & woken Core 0,
    ;; Core 0 has broadcast GICD_SGIR #3 waking Cores 1..3 from WFI, and ARM9 is halted in WFI
    (dotimes (i 48) (lle-step))
    (check-eq 5 (lle-phys-read32 0 (+ shared #x40)) #x0000001D)
    (check-eq 6 (arm-halted *arm11-1*) 0)
    (check-eq 7 (arm-halted *arm11-2*) 0)
    (check-eq 8 (arm-halted *arm11-3*) 0)
    (check-eq 9 (arm-halted *arm9*) 1)

    ;; Phase 3 (+350 steps = 400 total): all 4 ARM11 cores + ARM9 finish timers, barrier, SGIs, PXI, and park
    (dotimes (i 350) (lle-step))

    ;; 1) All 5 CPUs cleanly parked and unhalted
    (check-eq 10 (arm-pc *arm11-0*) c0-park)
    (check-eq 11 (arm-pc *arm11-1*) c1-park)
    (check-eq 12 (arm-pc *arm11-2*) c2-park)
    (check-eq 13 (arm-pc *arm11-3*) c3-park)
    (check-eq 14 (arm-pc *arm9*)    a9-park)
    (check-eq 15 (arm-halted *arm11-0*) 0)
    (check-eq 16 (arm-halted *arm11-1*) 0)
    (check-eq 17 (arm-halted *arm11-2*) 0)
    (check-eq 18 (arm-halted *arm11-3*) 0)
    (check-eq 19 (arm-halted *arm9*)    0)

    ;; 2) SCU & PDN_LGR_CPU_CNT2/3 state
    (check-eq 20 (lle-phys-read32 0 (+ shared #x08)) #x00000003) ; SCU_CONFIG == 3 (4 CPUs)
    (check-eq 21 (lle-phys-read32 0 (+ shared #x0C)) #x00000001) ; SCU_CTRL == 1
    (check-eq 22 (lle-phys-read8  0 #x10141312) #x31)            ; PDN_LGR_CPU_CNT2 ready
    (check-eq 23 (lle-phys-read8  0 #x10141313) #x31)            ; PDN_LGR_CPU_CNT3 ready

    ;; 3) Per-core stacks & push/pop tags in AXI WRAM
    (check-eq 24 (lle-phys-read32 0 (+ shared #x20)) #x1FF82000) ; Core 0 SP
    (check-eq 25 (lle-phys-read32 0 (+ shared #x24)) #x1FF82400) ; Core 1 SP
    (check-eq 26 (lle-phys-read32 0 (+ shared #x28)) #x1FF82800) ; Core 2 SP
    (check-eq 27 (lle-phys-read32 0 (+ shared #x2C)) #x1FF82C00) ; Core 3 SP
    (check-eq 28 (lle-phys-read32 0 (+ shared #x30)) #x57AC0000) ; Core 0 stack roundtrip tag
    (check-eq 29 (lle-phys-read32 0 (+ shared #x34)) #x57AC0001) ; Core 1 stack roundtrip tag
    (check-eq 30 (lle-phys-read32 0 (+ shared #x38)) #x57AC0002) ; Core 2 stack roundtrip tag
    (check-eq 31 (lle-phys-read32 0 (+ shared #x3C)) #x57AC0003) ; Core 3 stack roundtrip tag
    (check-eq 32 (lle-phys-read32 0 #x1FF81FFC)      #x57AC0000) ; Core 0 stack slot in AXI WRAM
    (check-eq 33 (lle-phys-read32 0 #x1FF823FC)      #x57AC0001) ; Core 1 stack slot in AXI WRAM
    (check-eq 34 (lle-phys-read32 0 #x1FF827FC)      #x57AC0002) ; Core 2 stack slot in AXI WRAM
    (check-eq 35 (lle-phys-read32 0 #x1FF82BFC)      #x57AC0003) ; Core 3 stack slot in AXI WRAM

    ;; 4) Per-core MPCore Private Timer PPI #x1D wakeups on all 4 cores
    (check-eq 36 (lle-phys-read32 0 (+ shared #x40)) #x0000001D) ; Core 0 PPI #x1D
    (check-eq 37 (lle-phys-read32 0 (+ shared #x44)) #x0000001D) ; Core 1 PPI #x1D
    (check-eq 38 (lle-phys-read32 0 (+ shared #x48)) #x0000001D) ; Core 2 PPI #x1D
    (check-eq 39 (lle-phys-read32 0 (+ shared #x4C)) #x0000001D) ; Core 3 PPI #x1D

    ;; 5) 4-core LDREX/STREX atomic barrier, bitmask, per-core signatures, and completion SGIs
    (check-eq 40 (lle-phys-read32 0 (+ shared #x00)) 4)          ; barrier_count == 4
    (check-eq 41 (lle-phys-read32 0 (+ shared #x04)) #x0000000F) ; core_mask == 0xF (Cores 0..3)
    (check-eq 42 (lle-phys-read32 0 (+ shared #x10)) #x91C0001D) ; Core 0 sig (MPIDR=0, PPI #x1D)
    (check-eq 43 (lle-phys-read32 0 (+ shared #x14)) #x91C10003) ; Core 1 sig (MPIDR=1, SGI #3)
    (check-eq 44 (lle-phys-read32 0 (+ shared #x18)) #x91C20003) ; Core 2 sig (MPIDR=2, SGI #3)
    (check-eq 45 (lle-phys-read32 0 (+ shared #x1C)) #x91C30003) ; Core 3 sig (MPIDR=3, SGI #3)
    (check-eq 46 (lle-phys-read32 0 (+ shared #x50)) #x00000404) ; Core 0 received SGI #4 from CPU 1
    (check-eq 47 (lle-phys-read32 0 (+ shared #x54)) #x00000805) ; Core 0 received SGI #5 from CPU 2
    (check-eq 48 (lle-phys-read32 0 (+ shared #x58)) #x00000C06) ; Core 0 received SGI #6 from CPU 3

    ;; 6) ARM9 PXI coordination telemetry
    (check-eq 49 (lle-phys-read32 1 (+ a9-log #x00)) #x00000091) ; ARM9 saw PXI_SYNC9 byte 0 == #x91
    (check-eq 50 (lle-phys-read32 1 (+ a9-log #x04)) #x914C000F) ; ARM9 received Core 0 summary
    (check-eq 51 (lle-phys-read32 0 (+ shared #x60)) 4)          ; ARM9 verified barrier_count == 4
    (check-eq 52 (lle-phys-read32 0 (+ shared #x64)) #x0000000F) ; ARM9 verified core_mask == 0xF
    (check-eq 53 (lle-phys-read32 0 (+ shared #x68)) #xA9910004) ; ARM9 stamp in shared AXI WRAM
    (check-eq 54 (lle-phys-read32 0 (+ shared #x6C)) #x00000050) ; Core 0 woke on GIC SPI #x50
    (check-eq 55 (lle-phys-read32 0 (+ shared #x70)) #x000000A9) ; Core 0 saw PXI_SYNC11 byte 0 == #xA9
    (check-eq 56 (lle-phys-read32 0 (+ shared #x74)) #xA991000F) ; Core 0 received ARM9 PXI ACK

    ;; 7) Clean final state: zero faults, zero IRQ lines, GICC_IAR == 1023 on all 4 cores, zero unmapped
    (check-eq 57 *lle-fault* 0)
    (check-eq 58 (arm-irq-line *arm11-0*) 0)
    (check-eq 59 (arm-irq-line *arm11-1*) 0)
    (check-eq 60 (arm-irq-line *arm11-2*) 0)
    (check-eq 61 (arm-irq-line *arm11-3*) 0)
    (check-eq 62 (arm-irq-line *arm9*)    0)
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 63 c) (lle-phys-read32 0 #x17E0010C) 1023))
    (setq *bus-master* 0)
    (check-eq 67 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-smp4-arm11-mpcore-sgi-timer-batch91)
  (when (/= *fail* 0)
    (error "ctr_lle_live_smp4_arm11_mpcore_sgi_timer_batch91 failed"))
  (say 0 "ctr_lle_live_smp4_arm11_mpcore_sgi_timer_batch91: PASS")
  nil)

(main)
