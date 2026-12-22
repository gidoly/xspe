;;;; live_quad_arm11_spinlock_tpidr_ptimer_arm9_pxi_batch107.lisp - 3DS (CTR) LLE Batch 107:
;;;;   Live Quad-Core ARM11 MPCore Per-Core TPIDR*, Banked Private Timer (PPI #x1D),
;;;;   4-Core Contended LDREX/STREX Spinlock + CLREX Cancellation, and ARM9 PXI Handshake:
;;;;   - All 4 ARM11 MPCore CPUs (*arm11-0*..*arm11-3*) + ARM946E-S execute live machine code
;;;;     concurrently via lle-step:
;;;;     1) Quad-Core Per-Core CP15 TPIDRURW/TPIDRURO/TPIDRPRW (c13, c0, 2/3/4):
;;;;        * Each core writes distinct core-tagged values (#x10710000|c, #x10720000|c, #x10730000|c)
;;;;          to TPIDRURW, TPIDRURO, and TPIDRPRW, synchronizes at a 4-core LDREX/STREX barrier,
;;;;          reads all three back, verifies exact per-core banking on-CPU (XOR diff == 0), and
;;;;          logs all readbacks to shared AXI WRAM.
;;;;     2) Quad-Core Banked MPCore Private Timer (#x17E00600, PPI #x1D):
;;;;        * Each core programs LOAD = #x40 + core_id * #x20 and CTL = 5 (one-shot + IRQ),
;;;;          halts in WFI, wakes on PPI #x1D, verifies GICC_IAR == #x1D, clears PTIMER_ISR,
;;;;          disables PTIMER_CTL (0), writes GICC_EOIR, and logs IAR + post-disable CTL.
;;;;     3) 4-Core Contended LDREX/STREX Spinlock + Atomic Counter Stress + CLREX Cancellation:
;;;;        * All 4 cores execute 8 iterations each of acquiring a shared AXI WRAM spinlock
;;;;          (LDREX/STREX + ARMv6K CP15DMB + STR 0 release) to increment lock_cnt and add
;;;;          (core_id + 1) to sum -> exact deterministic totals lock_cnt == 32, sum == 80.
;;;;        * All 4 cores execute LDREX -> CLREX (#xF57FF01F) -> STREX on per-core AXI WRAM
;;;;          words and verify cancellation (rd == 1, original sentinel untouched).
;;;;     4) ARM11 Core 0 <-> ARM946E-S PXI Handshake & Clean Final State:
;;;;        * Core 0 waits for all 4 cores to finish, sends (lock_cnt, sum) over PXI11->9 +
;;;;          PXI_SYNC11 (ARM9 IRQ 12), halts in WFI, wakes on GIC SPI #x50, and logs ACK.
;;;;        * ARM9 wakes on IRQ 12, verifies (32, 80) on-CPU, returns ACK #x1070ACE9 (XOR diff)
;;;;          over PXI9->11 + PXI_SYNC9 (SPI #x50), and parks cleanly.
;;;;        * Verifies all 5 CPUs parked & unhalted, *lle-fault* == 0, arm-irq-line == 0,
;;;;          IRQ9_IF == 0, GICC_IAR == 1023 on all 4 ARM11 cores, and *lle-unmapped* == u0.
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

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-add-reg-lsl (rd rn rm imm5)
  (declare (type u32 rd rn rm imm5))
  (emit-w (logior #xE0800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand imm5 #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-orr-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-eor-reg (rd rn rm)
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

(defun emit-clrex ()
  ;; ARMv6K CLREX (clrex-a1)
  (emit-w #xF57FF01F)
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

(defun emit-quad-worker-body (shared)
  "Emit per-core ARM11 worker: MPIDR -> TPIDR* banking -> Private Timer PPI #x1D -> 8x spinlock -> CLREX -> done_cnt."
  (declare (type u32 shared))
  (emit-lit 8  shared)              ; r8  = shared AXI WRAM base
  (emit-lit 10 #x17E00100)          ; r10 = GICC base
  ;; Read MPIDR (MRC p15, 0, r1, c0, c0, 5 -> 0..3) and log to [shared + 0x94 + core*4]
  (emit-mrc-p15 1 0 0 5)
  (emit-add-imm 9 8 #x94)
  (emit-str-idx4 1 9 1)

  ;; 1) Per-core CP15 TPIDRURW (c13,c0,2), TPIDRURO (c13,c0,3), TPIDRPRW (c13,c0,4)
  (emit-lit 2 #x10710000)
  (emit-orr-reg 2 2 1)              ; r2 = #x10710000 | core_id (TPIDRURW)
  (emit-lit 3 #x10720000)
  (emit-orr-reg 3 3 1)              ; r3 = #x10720000 | core_id (TPIDRURO)
  (emit-lit 4 #x10730000)
  (emit-orr-reg 4 4 1)              ; r4 = #x10730000 | core_id (TPIDRPRW)
  (emit-mcr-p15 2 13 0 2)           ; Write TPIDRURW
  (emit-mcr-p15 3 13 0 3)           ; Write TPIDRURO
  (emit-mcr-p15 4 13 0 4)           ; Write TPIDRPRW
  ;; Synchronize all 4 cores at [shared + 0x0C] before reading TPIDR* back (proves strict per-core banking)
  (emit-add-imm 9 8 #x0C)
  (let ((bar-inc *emit-pc*))
    (declare (type u32 bar-inc))
    (emit-ldrex 0 9)
    (emit-add-imm 0 0 1)
    (emit-strex 5 0 9)
    (emit-cmp-imm 5 0)
    (emit-bne bar-inc))
  (let ((bar-wait *emit-pc*))
    (declare (type u32 bar-wait))
    (emit-ldr 0 8 #x0C)
    (emit-cmp-imm 0 4)
    (emit-bne bar-wait))
  (emit-dmb)
  ;; Read back TPIDRURW/TPIDRURO/TPIDRPRW, log to shared AXI WRAM, and compute on-CPU XOR diff -> r6
  (emit-mrc-p15 5 13 0 2)           ; Read TPIDRURW
  (emit-add-imm 9 8 #x54)
  (emit-str-idx4 5 9 1)
  (emit-eor-reg 6 5 2)              ; r6 = diff(TPIDRURW)
  (emit-mrc-p15 5 13 0 3)           ; Read TPIDRURO
  (emit-add-imm 9 8 #x64)
  (emit-str-idx4 5 9 1)
  (emit-eor-reg 5 5 3)
  (emit-orr-reg 6 6 5)              ; r6 |= diff(TPIDRURO)
  (emit-mrc-p15 5 13 0 4)           ; Read TPIDRPRW
  (emit-add-imm 9 8 #x74)
  (emit-str-idx4 5 9 1)
  (emit-eor-reg 5 5 4)
  (emit-orr-reg 6 6 5)              ; r6 |= diff(TPIDRPRW)
  (emit-add-imm 9 8 #x84)
  (emit-str-idx4 6 9 1)             ; [shared + 0x84 + core*4] = tpidr_diff (0)

  ;; 2) Banked MPCore Private Timer (#x17E00600, PPI #x1D): LOAD = #x40 + core_id * #x20, CTL = 5
  (emit-lit 5 #x17E00600)
  (emit-mov 0 #x40)
  (emit-add-reg-lsl 0 0 1 5)        ; r0 = #x40 + (core_id << 5) = #x40/#x60/#x80/#xA0
  (emit-str 0 5 #x00)               ; PTIMER_LOAD
  (emit-mov 0 1)
  (emit-str 0 5 #x0C)               ; PTIMER_ISR W1C clear
  (emit-mov 0 5)                    ; CTL = 5 (enable | IRQ, one-shot)
  (emit-str 0 5 #x08)               ; PTIMER_CTL
  (emit-wfi)                        ; Halt until per-core PPI #x1D wakes this CPU
  (emit-ldr 4 10 #x0C)              ; r4 = GICC_IAR (#x0000001D)
  (emit-mov 0 1)
  (emit-str 0 5 #x0C)               ; PTIMER_ISR W1C clear
  (emit-mov 0 0)
  (emit-str 0 5 #x08)               ; PTIMER_CTL = 0 (disable timer)
  (emit-str 4 10 #x10)              ; GICC_EOIR = r4
  (emit-add-imm 9 8 #x34)
  (emit-str-idx4 4 9 1)             ; [shared + 0x34 + core*4] = #x1D
  (emit-ldr 0 5 #x08)               ; Read back PTIMER_CTL (0)
  (emit-add-imm 9 8 #x44)
  (emit-str-idx4 0 9 1)             ; [shared + 0x44 + core*4] = 0

  ;; 3) 4-Core Contended LDREX/STREX Spinlock + Atomic Counter Stress (8 iterations per core)
  ;;    Each iteration acquires [shared+0], increments lock_cnt [shared+4], adds (core_id+1) to sum [shared+8],
  ;;    and releases [shared+0] = 0 with ARMv6K DMB barriers.
  (emit-mov 6 8)                    ; r6 = 8 iterations
  (emit-add-imm 7 1 1)              ; r7 = core_id + 1 (1..4)
  (let ((iter-pc *emit-pc*))
    (declare (type u32 iter-pc))
    (let ((lock-pc *emit-pc*))
      (declare (type u32 lock-pc))
      (emit-ldrex 0 8)              ; load spinlock [shared+0]
      (emit-cmp-imm 0 0)
      (emit-bne lock-pc)            ; busy-wait while locked
      (emit-mov 2 1)
      (emit-strex 3 2 8)            ; attempt to acquire spinlock = 1
      (emit-cmp-imm 3 0)
      (emit-bne lock-pc))           ; retry if STREX failed
    (emit-dmb)
    (emit-ldr 0 8 #x04)             ; lock_cnt += 1
    (emit-add-imm 0 0 1)
    (emit-str 0 8 #x04)
    (emit-ldr 0 8 #x08)             ; sum += (core_id + 1)
    (emit-add-reg 0 0 7)
    (emit-str 0 8 #x08)
    (emit-dmb)                      ; DMB also sets r0 = 0
    (emit-str 0 8 #x00)             ; release spinlock = 0
    (emit-sub-imm 6 6 1)
    (emit-cmp-imm 6 0)
    (emit-bne iter-pc))

  ;; 4) LDREX / CLREX / STREX cancellation check on per-core AXI WRAM word [shared + 0x14 + core*4]
  (emit-add-imm 9 8 #x14)
  (emit-add-reg-lsl 9 9 1 2)        ; r9 = shared + 0x14 + core_id*4
  (emit-lit 0 #xC1E00000)
  (emit-orr-reg 0 0 1)              ; sentinel = #xC1E00000 | core_id
  (emit-str 0 9 #x00)
  (emit-ldrex 2 9)                  ; arm exclusive monitor
  (emit-clrex)                      ; cancel exclusive monitor
  (emit-lit 4 #xBAD00000)
  (emit-orr-reg 4 4 1)              ; poison value that must NOT be stored
  (emit-strex 3 4 9)                ; must fail -> r3 == 1, memory untouched
  (emit-add-imm 9 8 #x24)
  (emit-str-idx4 3 9 1)             ; [shared + 0x24 + core*4] = 1

  ;; 5) Signal completion via atomic LDREX/STREX increment on done_cnt [shared + 0x10]
  (emit-add-imm 9 8 #x10)
  (let ((done-inc *emit-pc*))
    (declare (type u32 done-inc))
    (emit-ldrex 0 9)
    (emit-add-imm 0 0 1)
    (emit-strex 5 0 9)
    (emit-cmp-imm 5 0)
    (emit-bne done-inc))
  (emit-dmb)
  nil)

(defun emit-secondary-core (code-pc lit-pc shared)
  (declare (type u32 code-pc lit-pc shared))
  (setq *emit-arm9* 0 *emit-pc* code-pc *emit-lit* lit-pc)
  (emit-quad-worker-body shared)
  (let ((park-pc *emit-pc*))
    (declare (type u32 park-pc))
    (emit-park)
    park-pc))

(defun test-live-quad-arm11-spinlock-tpidr-ptimer-arm9-pxi-batch107 ()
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
    ;;   All 4 ARM11 cores: PPI #x1D (29, MPCore Private Timer)
    ;;   Core 0: SPI #x50 (PXI_SYNC9 from ARM9)
    (gic-enable-core-id 29 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 29 1)
    (gic-enable-core-id 29 2)
    (gic-enable-core-id 29 3)

    ;; ---- Assemble ARM11 Cores 1, 2, 3 in AXI WRAM ----
    (setq c1-park (emit-secondary-core #x1FF80400 #x1FF80680 shared))
    (setq c2-park (emit-secondary-core #x1FF80700 #x1FF80980 shared))
    (setq c3-park (emit-secondary-core #x1FF80A00 #x1FF80C80 shared))

    ;; ---- Assemble ARM11 Core 0 at #x1FF80000 (literal pool #x1FF80300) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80300)
    (emit-quad-worker-body shared)
    ;; Wait until all 4 ARM11 cores have completed (done_cnt == 4)
    (let ((wait-done *emit-pc*))
      (declare (type u32 wait-done))
      (emit-ldr 0 8 #x10)
      (emit-cmp-imm 0 4)
      (emit-bne wait-done))
    (emit-dmb)
    ;; Send lock_cnt (32) + sum (80) to ARM9 over PXI11->9 + PXI_SYNC11 (IRQ9 #12)
    (emit-lit 4 #x10163000)         ; PXI11 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)             ; PXI_CNT11 FIFO enable
    (emit-ldr 0 8 #x04)             ; lock_cnt (32)
    (emit-str 0 4 #x08)             ; PXI_SEND11 word 0
    (emit-ldr 0 8 #x08)             ; sum (80)
    (emit-str 0 4 #x08)             ; PXI_SEND11 word 1
    (emit-lit 0 #xA000B700)         ; bit 31 IRQ_EN | bit 29 ARM9 IRQ 12 | sync byte #xB7
    (emit-str 0 4 #x00)             ; PXI_SYNC11
    ;; Halt in WFI until ARM9 replies with PXI_SYNC9 -> GIC SPI #x50
    (emit-wfi)
    (emit-ldr 3 10 #x0C)            ; GICC_IAR -> #x50
    (emit-str 3 10 #x10)            ; GICC_EOIR
    (emit-str 3 8 #xA4)             ; [shared+0xA4] = #x50
    (emit-ldrb 0 4 #x00)            ; PXI_SYNC11 byte 0 -> #xA7
    (emit-str 0 8 #xA8)             ; [shared+0xA8] = #xA7
    (emit-ldr 0 4 #x0C)             ; PXI_RECV11 -> #x1070ACE9
    (emit-str 0 8 #xAC)             ; [shared+0xAC] = ACK
    (setq c0-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM946E-S Program in ARM9 WRAM (#x08000000, literal pool #x08000200) ----
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000200)
    ;; Enable ARM9 IRQ 12 (PXI_SYNC11) & PXI9, then halt in WFI
    (emit-lit 5 #x10001000)         ; ARM9 IRQ controller base (IE=+0, IF=+4)
    (emit-lit 0 #x00001000)         ; bit 12 = PXI_SYNC11
    (emit-str 0 5 #x00)             ; IE = #x1000
    (emit-lit 4 #x10008000)         ; PXI9 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)             ; PXI_CNT9 FIFO enable
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)             ; PXI_SYNC9 IRQ_EN
    (emit-wfi)                      ; Halt until Core 0 rings PXI_SYNC11
    ;; Woke on IRQ 12: ack IF bit 12, pop (lock_cnt, sum), verify (32, 80) on-CPU
    (emit-lit 0 #x00001000)
    (emit-str 0 5 #x04)             ; IF clear bit 12
    (emit-lit 1 a9-log)             ; r1 = #x08000300 (ARM9 WRAM log)
    (emit-ldrb 0 4 #x00)            ; PXI_SYNC9 byte 0 -> #xB7
    (emit-str 0 1 #x00)             ; [a9-log+0x00] = #xB7
    (emit-ldr 2 4 #x0C)             ; r2 = PXI_RECV9 (lock_cnt == 32)
    (emit-str 2 1 #x04)             ; [a9-log+0x04] = 32
    (emit-ldr 3 4 #x0C)             ; r3 = PXI_RECV9 (sum == 80)
    (emit-str 3 1 #x08)             ; [a9-log+0x08] = 80
    (emit-mov 6 32)
    (emit-eor-reg 6 2 6)            ; r6 = lock_cnt ^ 32
    (emit-mov 7 80)
    (emit-eor-reg 7 3 7)            ; r7 = sum ^ 80
    (emit-orr-reg 6 6 7)            ; r6 = combined verify diff (0 iff exact match)
    (emit-str 6 1 #x0C)             ; [a9-log+0x0C] = 0
    ;; Return ACK (#x1070ACE9 ^ diff) over PXI9->11 + PXI_SYNC9 (#xA7, SPI #x50)
    (emit-lit 0 #x1070ACE9)
    (emit-eor-reg 0 0 6)
    (emit-str 0 4 #x08)             ; PXI_SEND9
    (emit-lit 0 #xA000A700)         ; bit 31 IRQ_EN | bit 29 SPI #x50 | sync byte #xA7
    (emit-str 0 4 #x00)             ; PXI_SYNC9
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Initialize all 5 CPUs: all 4 ARM11 cores + ARM9 live ----
    (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #x1FF80400 (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) #x1FF80700 (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) #x1FF80A00 (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    #x08000000 (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    0)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; Generous step budget so all 4 ARM11 cores + ARM9 finish TPIDR*, PTIMER, spinlock, CLREX, PXI, and park
    (dotimes (i 2400) (lle-step))

    ;; 1) All 5 CPUs cleanly parked and unhalted
    (check-eq 1  (arm-pc *arm11-0*) c0-park)
    (check-eq 2  (arm-pc *arm11-1*) c1-park)
    (check-eq 3  (arm-pc *arm11-2*) c2-park)
    (check-eq 4  (arm-pc *arm11-3*) c3-park)
    (check-eq 5  (arm-pc *arm9*)    a9-park)
    (check-eq 6  (arm-halted *arm11-0*) 0)
    (check-eq 7  (arm-halted *arm11-1*) 0)
    (check-eq 8  (arm-halted *arm11-2*) 0)
    (check-eq 9  (arm-halted *arm11-3*) 0)
    (check-eq 10 (arm-halted *arm9*)    0)

    ;; 2) Per-core MPIDR and CP15 TPIDRURW/TPIDRURO/TPIDRPRW banking
    (check-eq 11 (lle-phys-read32 0 (+ shared #x0C)) 4)           ; tpidr_barrier == 4
    (dotimes (c 4)
      (let ((off (* c 4)))
        (declare (type u32 off))
        (check-eq (+ 12 c) (lle-phys-read32 0 (+ shared #x94 off)) c)
        (check-eq (+ 16 c) (lle-phys-read32 0 (+ shared #x54 off)) (logior #x10710000 c))
        (check-eq (+ 20 c) (lle-phys-read32 0 (+ shared #x64 off)) (logior #x10720000 c))
        (check-eq (+ 24 c) (lle-phys-read32 0 (+ shared #x74 off)) (logior #x10730000 c))
        (check-eq (+ 28 c) (lle-phys-read32 0 (+ shared #x84 off)) 0)))
    ;; Also verify live per-core CPU state directly on *arm11-0*..*arm11-3*
    (check-eq 32 (arm-tpidrurw *arm11-0*) #x10710000)
    (check-eq 33 (arm-tpidrurw *arm11-1*) #x10710001)
    (check-eq 34 (arm-tpidrurw *arm11-2*) #x10710002)
    (check-eq 35 (arm-tpidrurw *arm11-3*) #x10710003)
    (check-eq 36 (arm-tpidruro *arm11-0*) #x10720000)
    (check-eq 37 (arm-tpidruro *arm11-1*) #x10720001)
    (check-eq 38 (arm-tpidruro *arm11-2*) #x10720002)
    (check-eq 39 (arm-tpidruro *arm11-3*) #x10720003)

    ;; 3) Per-core Banked MPCore Private Timer (PPI #x1D) wakeups & post-disable CTL == 0
    (dotimes (c 4)
      (let ((off (* c 4)))
        (declare (type u32 off))
        (check-eq (+ 40 c) (lle-phys-read32 0 (+ shared #x34 off)) #x0000001D)
        (check-eq (+ 44 c) (lle-phys-read32 0 (+ shared #x44 off)) 0)))

    ;; 4) 4-Core Contended LDREX/STREX Spinlock + Atomic Counter Stress & CLREX Cancellation
    (check-eq 48 (lle-phys-read32 0 (+ shared #x00)) 0)           ; spinlock released (0)
    (check-eq 49 (lle-phys-read32 0 (+ shared #x04)) 32)          ; lock_cnt == 4 * 8 == 32
    (check-eq 50 (lle-phys-read32 0 (+ shared #x08)) 80)          ; sum == 8 * (1+2+3+4) == 80
    (check-eq 51 (lle-phys-read32 0 (+ shared #x10)) 4)           ; done_cnt == 4
    (dotimes (c 4)
      (let ((off (* c 4)))
        (declare (type u32 off))
        (check-eq (+ 52 c) (lle-phys-read32 0 (+ shared #x14 off)) (logior #xC1E00000 c))
        (check-eq (+ 56 c) (lle-phys-read32 0 (+ shared #x24 off)) 1)))

    ;; 5) ARM11 Core 0 <-> ARM9 PXI Handshake
    (check-eq 60 (lle-phys-read32 1 (+ a9-log #x00)) #x000000B7)  ; ARM9 PXI_SYNC9 byte 0
    (check-eq 61 (lle-phys-read32 1 (+ a9-log #x04)) 32)          ; ARM9 received lock_cnt == 32
    (check-eq 62 (lle-phys-read32 1 (+ a9-log #x08)) 80)          ; ARM9 received sum == 80
    (check-eq 63 (lle-phys-read32 1 (+ a9-log #x0C)) 0)           ; ARM9 on-CPU verify diff == 0
    (check-eq 64 (lle-phys-read32 0 (+ shared #xA4)) #x00000050)  ; Core 0 woke on GIC SPI #x50
    (check-eq 65 (lle-phys-read32 0 (+ shared #xA8)) #x000000A7)  ; Core 0 PXI_SYNC11 byte 0
    (check-eq 66 (lle-phys-read32 0 (+ shared #xAC)) #x1070ACE9)  ; Core 0 received ARM9 ACK

    ;; 6) Clean final state: zero faults, zero IRQ lines, IRQ9_IF == 0, GICC_IAR == 1023, zero unmapped
    (check-eq 67 *lle-fault* 0)
    (check-eq 68 (arm-irq-line *arm11-0*) 0)
    (check-eq 69 (arm-irq-line *arm11-1*) 0)
    (check-eq 70 (arm-irq-line *arm11-2*) 0)
    (check-eq 71 (arm-irq-line *arm11-3*) 0)
    (check-eq 72 (arm-irq-line *arm9*)    0)
    (check-eq 73 (lle-phys-read32 1 #x10001004) 0)
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 74 c) (lle-phys-read32 0 #x17E0010C) 1023))
    (setq *bus-master* 0)
    (check-eq 78 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-quad-arm11-spinlock-tpidr-ptimer-arm9-pxi-batch107)
  (when (/= *fail* 0)
    (error "ctr_lle_live_quad_arm11_spinlock_tpidr_ptimer_arm9_pxi_batch107 failed"))
  (say 0 "ctr_lle_live_quad_arm11_spinlock_tpidr_ptimer_arm9_pxi_batch107: PASS")
  nil)

(main)
