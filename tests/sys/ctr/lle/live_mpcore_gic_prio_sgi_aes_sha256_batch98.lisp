;;;; live_mpcore_gic_prio_sgi_aes_sha256_batch98.lisp - 3DS (CTR) LLE Batch 98:
;;;;   Live Quad-Core ARM11 MPCore GIC Priority/PMR Masking, SGI Target-List Filters,
;;;;   and Live ARM946E-S Hardware AES-128-CBC + SHA-256 + PXI Integration via lle-step:
;;;;   - All 4 ARM11 MPCore CPUs (Cores 0..3) + ARM946E-S execute live machine code concurrently:
;;;;     1) Core 0 (#x1FF80000):
;;;;        * Configures GICD_IPRIORITYR for SGI #3 (#x17E01403 = #x20 high prio) and
;;;;          SGI #4 (#x17E01404 = #x80 low prio), verifies readback.
;;;;        * Sets GICC_PMR (#x17E00104) = #x40, fires both SGI #4 (self, #x02000004) and
;;;;          SGI #3 (self, #x02000003): verifies only SGI #3 fires while PMR = #x40
;;;;          (1st GICC_IAR == #x00000003, 2nd GICC_IAR == 1023 with SGI #4 masked).
;;;;        * Raises GICC_PMR = #xFF (#xF8 stored) and verifies SGI #4 fires immediately
;;;;          (GICC_IAR == #x00000004), then EOIRs it.
;;;;        * Fires SGI #5 with TargetListFilter = 1 (all other CPUs, GICD_SGIR = #x01000005),
;;;;          waking Cores 1..3 from WFI while Core 0's own GICC_IAR == 1023 (not delivered to self).
;;;;        * Waits for Core 3 -> Core 1 targeted SGI #6 (TargetListFilter = 0, TargetList = #x02)
;;;;          and Core 2's negative check, verifies Core 0's own GICC_IAR == 1023 (not delivered).
;;;;        * Sends request token (#x9800CAFE) + FCRAM base (#x2000A000) to ARM9 over PXI11->9
;;;;          (#x10163000 + PXI_SYNC11 IRQ9 #12), halts in WFI, wakes on GIC SPI #x50, receives
;;;;          SHA-256 H0 (#x6AD96146) + ACK (#x9800ACE9), verifies against FCRAM on-CPU, and parks.
;;;;     2) Cores 1, 2, 3 (#x1FF80400, #x1FF80600, #x1FF80800):
;;;;        * Enter live WFI on step 1; woken simultaneously by Core 0's SGI #5 (filter=1).
;;;;        * Each acknowledges SGI #5 (GICC_IAR == #x00000005) and logs it to shared AXI WRAM.
;;;;        * Core 1 signals ready and polls for Core 3's targeted SGI #6 (filter=0, target=#x02),
;;;;          acknowledges GICC_IAR == #x00000C06 (CPU 3 << 10 | 6), EOIRs, and parks.
;;;;        * Core 3 fires SGI #6 (#x00020006 -> Core 1 only), verifies its own GICC_IAR == 1023,
;;;;          signals Core 2, and parks.
;;;;        * Core 2 verifies its own GICC_IAR == 1023 after Core 3 fires SGI #6, signals Core 0,
;;;;          and parks.
;;;;     3) ARM946E-S (#x08000000):
;;;;        * Enables ARM9 IRQ 12 (PXI_SYNC11) + PXI9 and halts in WFI.
;;;;        * Wakes on IRQ9 #12, acks IF bit 12, pops request token & FCRAM base (#x2000A000).
;;;;        * Runs live hardware AES-128-CBC 2-block encrypt (#x10009000, NIST SP 800-38A F.2.1),
;;;;          acks IRQ9 #15, saves C1/C2 to FCRAM +0x40..+0x5C and chained IV AES_CTR[0] == C2[0].
;;;;        * Runs live hardware AES-128-CBC 2-block decrypt (mode 4) over C1/C2 with original IV,
;;;;          acks IRQ9 #15, saves recovered P1/P2 to FCRAM +0x60..+0x7C, and verifies exact
;;;;          plaintext recovery on-CPU (XOR diff == 0).
;;;;        * Runs live hardware SHA-256 (#x1000A000, mode 0) over the 64-byte message block in
;;;;          FCRAM +0x00..+0x3F, acks IRQ9 #21, stores all 8 digest words to FCRAM +0x80..+0x9C.
;;;;        * Sends SHA-256 H0 + ACK (#x9800ACE9) to ARM11 Core 0 via PXI9->11 + PXI_SYNC9
;;;;          (GIC SPI #x50) and parks cleanly.
;;;;   - Verifies clean final state: all 5 CPUs parked & unhalted, *lle-fault* == 0,
;;;;     arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0, GICC_IAR == 1023 on all 4 ARM11 cores,
;;;;     and *lle-unmapped* == u0.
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

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (emit-w (logior #xE1500000 (ash (logand rn #xF) 16) (logand rm #xF)))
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

(defun emit-mrc-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE100F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-wfi ()
  ;; MCR p15, 0, r0, c7, c0, 4
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  ;; B .
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-mpcore-gic-prio-sgi-aes-sha256-batch98 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (shared #x1FF81000)
        (fcram  #x2000A000)
        (a9-log #x08001000)
        (c0-park 0)
        (c1-park 0)
        (c2-park 0)
        (c3-park 0)
        (a9-park 0))
    (declare (type u64 u0)
             (type u32 shared fcram a9-log c0-park c1-park c2-park c3-park a9-park))

    ;; Stage 64-byte SHA-256 input message in FCRAM (#x2000A000..#x2000A03F):
    ;; "CTR-LLE-BATCH98-MPCORE-GIC-PRIO-SGI-AES128CBC-SHA256-VERIFY-0001"
    (lle-phys-write32 0 (+ fcram #x00) #x2D525443)
    (lle-phys-write32 0 (+ fcram #x04) #x2D454C4C)
    (lle-phys-write32 0 (+ fcram #x08) #x43544142)
    (lle-phys-write32 0 (+ fcram #x0C) #x2D383948)
    (lle-phys-write32 0 (+ fcram #x10) #x4F43504D)
    (lle-phys-write32 0 (+ fcram #x14) #x472D4552)
    (lle-phys-write32 0 (+ fcram #x18) #x502D4349)
    (lle-phys-write32 0 (+ fcram #x1C) #x2D4F4952)
    (lle-phys-write32 0 (+ fcram #x20) #x2D494753)
    (lle-phys-write32 0 (+ fcram #x24) #x31534541)
    (lle-phys-write32 0 (+ fcram #x28) #x42433832)
    (lle-phys-write32 0 (+ fcram #x2C) #x48532D43)
    (lle-phys-write32 0 (+ fcram #x30) #x36353241)
    (lle-phys-write32 0 (+ fcram #x34) #x5245562D)
    (lle-phys-write32 0 (+ fcram #x38) #x2D594649)
    (lle-phys-write32 0 (+ fcram #x3C) #x31303030)

    ;; Enable GIC interrupts across all 4 ARM11 MPCore CPUs:
    ;;   Core 0: SGIs 3, 4, 5, 6 + SPI #x50 (PXI_SYNC9)
    ;;   Cores 1..3: SGIs 5, 6
    (gic-enable-core-id 3 0)
    (gic-enable-core-id 4 0)
    (gic-enable-core-id 5 0)
    (gic-enable-core-id 6 0)
    (gic-enable-core-id #x50 0)
    (dotimes (c 3)
      (gic-enable-core-id 5 (+ c 1))
      (gic-enable-core-id 6 (+ c 1)))

    ;; ---- Assemble ARM11 Core 0 (#x1FF80000, literal pool #x1FF80300) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80300)
    (emit-lit 8  shared)             ; r8  = #x1FF81000 (shared AXI WRAM)
    (emit-lit 9  #x17E01400)         ; r9  = GICD_IPRIORITYR base
    (emit-lit 10 #x17E00100)         ; r10 = GICC base
    (emit-lit 11 #x17E01F00)         ; r11 = GICD_SGIR

    ;; Read MPIDR (0) -> [shared+0x20]
    (emit-mrc-p15 1 0 0 5)
    (emit-str 1 8 #x20)

    ;; 1) Configure GICD_IPRIORITYR: SGI #3 = #x20 (high), SGI #4 = #x80 (low)
    (emit-mov 0 #x20)
    (emit-strb 0 9 3)                ; GICD_IPRIORITYR[3] = #x20
    (emit-mov 0 #x80)
    (emit-strb 0 9 4)                ; GICD_IPRIORITYR[4] = #x80
    (emit-ldrb 0 9 3)
    (emit-str 0 8 #x00)              ; [shared+0x00] = #x20
    (emit-ldrb 0 9 4)
    (emit-str 0 8 #x04)              ; [shared+0x04] = #x80

    ;; 2) Set GICC_PMR = #x40, fire SGI #4 (self, low prio) then SGI #3 (self, high prio)
    (emit-mov 0 #x40)
    (emit-str 0 10 #x04)             ; GICC_PMR = #x40
    (emit-ldr 0 10 #x04)
    (emit-str 0 8 #x08)              ; [shared+0x08] = #x40
    (emit-lit 0 #x02000004)          ; TargetListFilter=2 (self), SGI #4 (#x80 masked)
    (emit-str 0 11 0)
    (emit-lit 0 #x02000003)          ; TargetListFilter=2 (self), SGI #3 (#x20 unmasked)
    (emit-str 0 11 0)

    ;; Verify only SGI #3 fires while PMR = #x40
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x00000003
    (emit-str 3 8 #x0C)              ; [shared+0x0C] = #x00000003
    (emit-str 3 10 #x10)             ; GICC_EOIR = #x00000003
    (emit-ldr 3 10 #x0C)             ; 2nd GICC_IAR while PMR=#x40 -> 1023 (SGI #4 still masked)
    (emit-str 3 8 #x10)              ; [shared+0x10] = 1023

    ;; 3) Raise GICC_PMR = #xFF (#xF8 stored) and verify SGI #4 fires immediately
    (emit-mov 0 #xFF)
    (emit-str 0 10 #x04)             ; GICC_PMR = #xFF -> #xF8
    (emit-ldr 0 10 #x04)
    (emit-str 0 8 #x14)              ; [shared+0x14] = #xF8
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x00000004
    (emit-str 3 8 #x18)              ; [shared+0x18] = #x00000004
    (emit-str 3 10 #x10)             ; GICC_EOIR = #x00000004

    ;; 4) Fire SGI #5 with TargetListFilter = 1 (all other CPUs: Cores 1, 2, 3)
    (emit-lit 0 #x01000005)
    (emit-str 0 11 0)                ; GICD_SGIR = #x01000005
    (emit-ldr 3 10 #x0C)             ; Core 0 GICC_IAR -> 1023 (must NOT receive SGI #5)
    (emit-str 3 8 #x1C)              ; [shared+0x1C] = 1023

    ;; 5) Wait for Core 1 to receive Core 3's SGI #6 and Core 2 to finish its negative check
    (let ((w1 *emit-pc*))
      (declare (type u32 w1))
      (emit-ldr 0 8 #x38)            ; [shared+0x38] == 1 (Core 1 done)
      (emit-cmp-imm 0 1)
      (emit-bne w1))
    (let ((w2 *emit-pc*))
      (declare (type u32 w2))
      (emit-ldr 0 8 #x48)            ; [shared+0x48] == 1 (Core 2 done)
      (emit-cmp-imm 0 1)
      (emit-bne w2))
    (emit-ldr 3 10 #x0C)             ; Core 0 GICC_IAR -> 1023 (must NOT receive SGI #6)
    (emit-str 3 8 #x4C)              ; [shared+0x4C] = 1023

    ;; 6) Send request (#x9800CAFE, FCRAM #x2000A000) to ARM9 via PXI11->9 + PXI_SYNC11 (IRQ9 #12)
    (emit-lit 4 #x10163000)          ; PXI11 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)              ; PXI_CNT11 FIFO enable
    (emit-lit 0 #x9800CAFE)
    (emit-str 0 4 #x08)              ; PXI_SEND11 word 0
    (emit-lit 0 fcram)
    (emit-str 0 4 #x08)              ; PXI_SEND11 word 1
    (emit-lit 0 #xA0009800)          ; bit 31 IRQ_EN | bit 29 ARM9 IRQ 12 | sync byte #x98
    (emit-str 0 4 #x00)              ; PXI_SYNC11

    ;; 7) Halt in WFI for ARM9's PXI_SYNC9 (GIC SPI #x50) completion reply
    (emit-wfi)
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x00000050
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-str 3 8 #x50)              ; [shared+0x50] = #x50
    (emit-ldrb 0 4 #x00)             ; PXI_SYNC11 byte 0 -> #x98
    (emit-str 0 8 #x54)              ; [shared+0x54] = #x98
    (emit-ldr 5 4 #x0C)              ; PXI_RECV11 word 0 = SHA-256 H0 (#x6AD96146)
    (emit-str 5 8 #x58)              ; [shared+0x58] = H0
    (emit-ldr 6 4 #x0C)              ; PXI_RECV11 word 1 = ACK (#x9800ACE9)
    (emit-str 6 8 #x5C)              ; [shared+0x5C] = ACK

    ;; On-CPU verification: PXI H0 == FCRAM H0 == #x6AD96146 and ACK == #x9800ACE9
    (emit-lit 7 fcram)
    (emit-ldr 1 7 #x80)              ; FCRAM SHA-256 H0
    (emit-eor 2 1 5)                 ; diff = FCRAM_H0 ^ PXI_H0
    (emit-lit 0 #x6AD96146)
    (emit-eor 1 1 0)
    (emit-orr 2 2 1)
    (emit-lit 0 #x9800ACE9)
    (emit-eor 1 6 0)
    (emit-orr 2 2 1)
    (emit-str 2 8 #x60)              ; [shared+0x60] = 0 on exact match
    (setq c0-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM11 Core 1 (#x1FF80400, literal pool #x1FF80500) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80400 *emit-lit* #x1FF80500)
    (emit-wfi)                       ; Halt on step 1 until Core 0 broadcasts SGI #5
    (emit-lit 8  shared)
    (emit-lit 10 #x17E00100)
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x00000005 (SGI #5 from CPU 0)
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-str 3 8 #x24)              ; [shared+0x24] = #x00000005
    (emit-mov 0 1)
    (emit-str 0 8 #x30)              ; [shared+0x30] = 1 (ready for Core 3's SGI #6)
    (emit-lit 7 1023)
    (let ((wait-sgi6 *emit-pc*))
      (declare (type u32 wait-sgi6))
      (emit-ldr 3 10 #x0C)           ; Poll GICC_IAR for SGI #6 from CPU 3 (#x00000C06)
      (emit-cmp-reg 3 7)
      (emit-beq wait-sgi6))
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-str 3 8 #x34)              ; [shared+0x34] = #x00000C06
    (emit-mov 0 1)
    (emit-str 0 8 #x38)              ; [shared+0x38] = 1 (Core 1 done)
    (setq c1-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM11 Core 2 (#x1FF80600, literal pool #x1FF80700) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80600 *emit-lit* #x1FF80700)
    (emit-wfi)                       ; Halt on step 1 until Core 0 broadcasts SGI #5
    (emit-lit 8  shared)
    (emit-lit 10 #x17E00100)
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x00000005 (SGI #5 from CPU 0)
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-str 3 8 #x28)              ; [shared+0x28] = #x00000005
    (let ((wait-c3 *emit-pc*))
      (declare (type u32 wait-c3))
      (emit-ldr 0 8 #x40)            ; Wait until Core 3 has fired SGI #6 -> Core 1
      (emit-cmp-imm 0 1)
      (emit-bne wait-c3))
    (emit-ldr 3 10 #x0C)             ; Core 2 GICC_IAR -> 1023 (must NOT receive SGI #6)
    (emit-str 3 8 #x44)              ; [shared+0x44] = 1023
    (emit-mov 0 1)
    (emit-str 0 8 #x48)              ; [shared+0x48] = 1 (Core 2 done)
    (setq c2-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM11 Core 3 (#x1FF80800, literal pool #x1FF80900) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80800 *emit-lit* #x1FF80900)
    (emit-wfi)                       ; Halt on step 1 until Core 0 broadcasts SGI #5
    (emit-lit 8  shared)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 #x17E01F00)
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x00000005 (SGI #5 from CPU 0)
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-str 3 8 #x2C)              ; [shared+0x2C] = #x00000005
    (let ((wait-c1 *emit-pc*))
      (declare (type u32 wait-c1))
      (emit-ldr 0 8 #x30)            ; Wait until Core 1 is ready for SGI #6
      (emit-cmp-imm 0 1)
      (emit-bne wait-c1))
    (emit-lit 0 #x00020006)          ; TargetListFilter=0, TargetList=0x02 (Core 1 only), SGI #6
    (emit-str 0 11 0)                ; GICD_SGIR
    (emit-ldr 3 10 #x0C)             ; Core 3 GICC_IAR -> 1023 (must NOT receive SGI #6)
    (emit-str 3 8 #x3C)              ; [shared+0x3C] = 1023
    (emit-mov 0 1)
    (emit-str 0 8 #x40)              ; [shared+0x40] = 1 (Core 3 fired SGI #6)
    (setq c3-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM946E-S Program (#x08000000, literal pool #x08000600) ----
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000600)
    ;; r0 = PXI9 (#x10008000), r10 = IRQ9 (#x10001000), r11 = a9-log (#x08001000)
    (emit-lit 0  #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 a9-log)

    ;; 1) Enable ARM9 IRQ 12 (PXI_SYNC11) + PXI9, then halt in WFI
    (emit-lit 1 #x00001000)
    (emit-str 1 10 #x00)             ; IRQ9_IE = bit 12
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x04)              ; PXI_CNT9 FIFO enable
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x00)              ; PXI_SYNC9 IRQ_EN
    (emit-wfi)

    ;; 2) Woke on IRQ9 #12: ack IF bit 12, read PXI_SYNC9 & pop request token + FCRAM base
    (emit-ldr 3 10 #x04)             ; IRQ9_IF -> #x00001000
    (emit-str 3 11 #x00)             ; a9-log[0]
    (emit-str 3 10 #x04)             ; W1C ack
    (emit-ldrb 2 0 #x00)             ; PXI_SYNC9 byte 0 -> #x98
    (emit-str 2 11 #x04)             ; a9-log[1]
    (emit-ldr 2 0 #x0C)              ; PXI_RECV9 word 0 = #x9800CAFE
    (emit-str 2 11 #x08)             ; a9-log[2]
    (emit-ldr 9 0 #x0C)              ; r9 = FCRAM base (#x2000A000)
    (emit-str 9 11 #x0C)             ; a9-log[3]

    ;; 3) Live ARM9 Hardware AES-128-CBC 2-Block Encrypt (NIST SP 800-38A F.2.1)
    (emit-lit 4 #x10009000)          ; r4 = AES base
    (emit-mov 2 #x92)                ; AES_KEYCNT = slot #x12 | FIFO flush
    (emit-strb 2 4 #x011)
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100) ; KEY[0]
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100) ; KEY[1]
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100) ; KEY[2]
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100) ; KEY[3]
    (emit-mov 2 #x12)
    (emit-strb 2 4 #x010)            ; AES_KEYSEL = slot #x12
    (emit-lit 2 #x00010203) (emit-str 2 4 #x020) ; IV[0]
    (emit-lit 2 #x04050607) (emit-str 2 4 #x024) ; IV[1]
    (emit-lit 2 #x08090A0B) (emit-str 2 4 #x028) ; IV[2]
    (emit-lit 2 #x0C0D0E0F) (emit-str 2 4 #x02C) ; IV[3]
    (emit-lit 2 #x00020000)
    (emit-str 2 4 #x004)             ; AES_BLKCNT = 2 blocks
    (emit-lit 2 #xE8C00C00)          ; START | IRQ_EN | MODE=5 (CBC-ENC) | IN_BE | OUT_BE | FLUSH_R | FLUSH_W
    (emit-str 2 4 #x000)
    ;; Plaintext Block 1 (P1)
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 4 #x008)
    (emit-lit 2 #x2E409F96) (emit-str 2 4 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 4 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 4 #x008)
    ;; Plaintext Block 2 (P2)
    (emit-lit 2 #xAE2D8A57) (emit-str 2 4 #x008)
    (emit-lit 2 #x1E03AC9C) (emit-str 2 4 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 4 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 4 #x008)
    ;; Observe & ack AES encrypt IRQ9 #15 (#x00008000) and log chained IV AES_CTR[0] (== C2[0])
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 #x10)             ; a9-log[4] = #x00008000
    (emit-str 3 10 #x04)             ; W1C ack
    (emit-ldr 2 4 #x020)
    (emit-str 2 11 #x14)             ; a9-log[5] = #x5086CB9B (C2[0])
    ;; Pop 8 ciphertext words (C1, C2) -> FCRAM +0x40..+0x5C
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)
      (emit-str 2 9 (+ #x40 (* i 4))))

    ;; 4) Live ARM9 Hardware AES-128-CBC 2-Block Decrypt (mode 4) -> Verify Plaintext Recovery
    (emit-lit 2 #x00010203) (emit-str 2 4 #x020) ; Reload original IV[0]
    (emit-lit 2 #x04050607) (emit-str 2 4 #x024) ; IV[1]
    (emit-lit 2 #x08090A0B) (emit-str 2 4 #x028) ; IV[2]
    (emit-lit 2 #x0C0D0E0F) (emit-str 2 4 #x02C) ; IV[3]
    (emit-lit 2 #x00020000)
    (emit-str 2 4 #x004)             ; AES_BLKCNT = 2 blocks
    (emit-lit 2 #xE0C00C00)          ; START | IRQ_EN | MODE=4 (CBC-DEC) | IN_BE | OUT_BE | FLUSH_R | FLUSH_W
    (emit-str 2 4 #x000)
    ;; Feed 8 ciphertext words from FCRAM +0x40..+0x5C
    (dotimes (i 8)
      (emit-ldr 2 9 (+ #x40 (* i 4)))
      (emit-str 2 4 #x008))
    ;; Observe & ack AES decrypt IRQ9 #15 (#x00008000)
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 #x18)             ; a9-log[6] = #x00008000
    (emit-str 3 10 #x04)             ; W1C ack
    ;; Pop 8 decrypted words -> FCRAM +0x60..+0x7C and verify bit-for-bit against P1/P2 on-CPU
    (emit-mov 8 0)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x60) (emit-lit 3 #x6BC1BEE2) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x64) (emit-lit 3 #x2E409F96) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x68) (emit-lit 3 #xE93D7E11) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x6C) (emit-lit 3 #x7393172A) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x70) (emit-lit 3 #xAE2D8A57) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x74) (emit-lit 3 #x1E03AC9C) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x78) (emit-lit 3 #x9EB76FAC) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x7C) (emit-lit 3 #x45AF8E51) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-str 8 11 #x1C)             ; a9-log[7] = 0 on exact plaintext recovery

    ;; 5) Live ARM9 Hardware SHA-256 (#x1000A000, mode 0) over 64-byte FCRAM message (+0x00..+0x3F)
    (emit-lit 5 #x1000A000)          ; r5 = ARM9 SHA base
    (emit-mov 1 #x0D)                ; INIT | IRQ_EN | OUT_BE | MODE=0 (SHA-256)
    (emit-str 1 5 #x000)
    (dotimes (i 16)
      (emit-ldr 2 9 (* i 4))         ; load message word i from FCRAM +0x00..+0x3C
      (emit-str 2 5 #x080))          ; write to SHA_INFIFO
    (emit-mov 1 #x0E)                ; FINAL | IRQ_EN | OUT_BE | MODE=0 (SHA-256) -> IRQ9 #21
    (emit-str 1 5 #x000)
    ;; Observe & ack SHA IRQ9 #21 (#x00200000)
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 #x20)             ; a9-log[8] = #x00200000
    (emit-str 3 10 #x04)             ; W1C ack
    ;; Store all 8 SHA-256 digest words (#x1000A040..#x1000A05C) to FCRAM +0x80..+0x9C, keep H0 in r7
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (when (= i 0)
        (emit-orr 7 2 2))
      (emit-str 2 9 (+ #x80 (* i 4))))

    ;; 6) Send SHA-256 H0 + ACK token to ARM11 Core 0 via PXI9->11 + PXI_SYNC9 (GIC SPI #x50)
    (emit-str 7 0 #x08)              ; PXI_SEND9 word 0 = SHA-256 H0 (#x6AD96146)
    (emit-lit 1 #x9800ACE9)
    (emit-str 1 0 #x08)              ; PXI_SEND9 word 1 = ACK token
    (emit-lit 1 #xA0009800)          ; bit 31 IRQ_EN | bit 29 SPI #x50 | sync byte #x98
    (emit-str 1 0 #x00)              ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Launch all 5 CPUs live: 4x ARM11 MPCore + ARM946E-S ----
    (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #x1FF80400 (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) #x1FF80600 (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) #x1FF80800 (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    #x08000000 (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    0)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; Phase 1 (2 steps): Cores 1..3 execute WFI on step 1 and halt; Core 0 runs priority/PMR test
    (dotimes (i 2) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 0)
    (check-eq 2 (arm-halted *arm11-1*) 1)
    (check-eq 3 (arm-halted *arm11-2*) 1)
    (check-eq 4 (arm-halted *arm11-3*) 1)

    ;; Phase 2 (+798 steps = 800 total): full GIC prio/PMR + SGI filters + ARM9 AES-CBC/SHA-256 + PXI
    (dotimes (i 798) (lle-step))

    ;; 1) All 5 CPUs parked cleanly & unhalted
    (check-eq 5  (arm-pc *arm11-0*) c0-park)
    (check-eq 6  (arm-pc *arm11-1*) c1-park)
    (check-eq 7  (arm-pc *arm11-2*) c2-park)
    (check-eq 8  (arm-pc *arm11-3*) c3-park)
    (check-eq 9  (arm-pc *arm9*)    a9-park)
    (check-eq 10 (arm-halted *arm11-0*) 0)
    (check-eq 11 (arm-halted *arm11-1*) 0)
    (check-eq 12 (arm-halted *arm11-2*) 0)
    (check-eq 13 (arm-halted *arm11-3*) 0)
    (check-eq 14 (arm-halted *arm9*)    0)

    ;; 2) Core 0 GIC Priority / PMR Masking checks
    (check-eq 15 (lle-phys-read32 0 (+ shared #x00)) #x00000020) ; GICD_IPRIORITYR[3] == #x20
    (check-eq 16 (lle-phys-read32 0 (+ shared #x04)) #x00000080) ; GICD_IPRIORITYR[4] == #x80
    (check-eq 17 (lle-phys-read32 0 (+ shared #x08)) #x00000040) ; GICC_PMR == #x40
    (check-eq 18 (lle-phys-read32 0 (+ shared #x0C)) #x00000003) ; SGI #3 fires under PMR=#x40
    (check-eq 19 (lle-phys-read32 0 (+ shared #x10)) 1023)       ; SGI #4 still masked under PMR=#x40
    (check-eq 20 (lle-phys-read32 0 (+ shared #x14)) #x000000F8) ; GICC_PMR raised to #xFF -> #xF8
    (check-eq 21 (lle-phys-read32 0 (+ shared #x18)) #x00000004) ; SGI #4 fires immediately after PMR raise

    ;; 3) SGI TargetListFilter = 1 (all other CPUs) & TargetListFilter = 0 (Core 1 only)
    (check-eq 22 (lle-phys-read32 0 (+ shared #x1C)) 1023)       ; Core 0 did NOT receive SGI #5 (filter=1)
    (check-eq 23 (lle-phys-read32 0 (+ shared #x20)) 0)          ; Core 0 MPIDR == 0
    (check-eq 24 (lle-phys-read32 0 (+ shared #x24)) #x00000005) ; Core 1 received SGI #5 from CPU 0
    (check-eq 25 (lle-phys-read32 0 (+ shared #x28)) #x00000005) ; Core 2 received SGI #5 from CPU 0
    (check-eq 26 (lle-phys-read32 0 (+ shared #x2C)) #x00000005) ; Core 3 received SGI #5 from CPU 0
    (check-eq 27 (lle-phys-read32 0 (+ shared #x34)) #x00000C06) ; Core 1 received SGI #6 from CPU 3
    (check-eq 28 (lle-phys-read32 0 (+ shared #x3C)) 1023)       ; Core 3 did NOT receive SGI #6
    (check-eq 29 (lle-phys-read32 0 (+ shared #x44)) 1023)       ; Core 2 did NOT receive SGI #6
    (check-eq 30 (lle-phys-read32 0 (+ shared #x4C)) 1023)       ; Core 0 did NOT receive SGI #6

    ;; 4) ARM9 PXI wakeup & AES-128-CBC 2-block Encrypt/Decrypt + SHA-256 IRQ logs
    (check-eq 31 (lle-phys-read32 1 (+ a9-log #x00)) #x00001000) ; ARM9 IRQ9 #12 (PXI_SYNC11)
    (check-eq 32 (lle-phys-read32 1 (+ a9-log #x04)) #x00000098) ; ARM9 PXI_SYNC9 byte 0
    (check-eq 33 (lle-phys-read32 1 (+ a9-log #x08)) #x9800CAFE) ; ARM9 PXI request token
    (check-eq 34 (lle-phys-read32 1 (+ a9-log #x0C)) fcram)      ; ARM9 FCRAM base
    (check-eq 35 (lle-phys-read32 1 (+ a9-log #x10)) #x00008000) ; AES-CBC encrypt IRQ9 #15
    (check-eq 36 (lle-phys-read32 1 (+ a9-log #x14)) #x5086CB9B) ; Chained IV AES_CTR[0] == C2[0]
    (check-eq 37 (lle-phys-read32 1 (+ a9-log #x18)) #x00008000) ; AES-CBC decrypt IRQ9 #15
    (check-eq 38 (lle-phys-read32 1 (+ a9-log #x1C)) 0)          ; On-CPU plaintext recovery diff == 0
    (check-eq 39 (lle-phys-read32 1 (+ a9-log #x20)) #x00200000) ; SHA-256 IRQ9 #21

    ;; 5) Exact NIST SP 800-38A F.2.1 AES-128-CBC ciphertext (C1, C2) & recovered plaintext (P1, P2)
    (check-eq 40 (lle-phys-read32 0 (+ fcram #x40)) #x7649ABAC)  ; C1[0]
    (check-eq 41 (lle-phys-read32 0 (+ fcram #x44)) #x8119B246)  ; C1[1]
    (check-eq 42 (lle-phys-read32 0 (+ fcram #x48)) #xCEE98E9B)  ; C1[2]
    (check-eq 43 (lle-phys-read32 0 (+ fcram #x4C)) #x12E9197D)  ; C1[3]
    (check-eq 44 (lle-phys-read32 0 (+ fcram #x50)) #x5086CB9B)  ; C2[0]
    (check-eq 45 (lle-phys-read32 0 (+ fcram #x54)) #x507219EE)  ; C2[1]
    (check-eq 46 (lle-phys-read32 0 (+ fcram #x58)) #x95DB113A)  ; C2[2]
    (check-eq 47 (lle-phys-read32 0 (+ fcram #x5C)) #x917678B2)  ; C2[3]
    (check-eq 48 (lle-phys-read32 0 (+ fcram #x60)) #x6BC1BEE2)  ; P1[0] recovered
    (check-eq 49 (lle-phys-read32 0 (+ fcram #x64)) #x2E409F96)  ; P1[1] recovered
    (check-eq 50 (lle-phys-read32 0 (+ fcram #x68)) #xE93D7E11)  ; P1[2] recovered
    (check-eq 51 (lle-phys-read32 0 (+ fcram #x6C)) #x7393172A)  ; P1[3] recovered
    (check-eq 52 (lle-phys-read32 0 (+ fcram #x70)) #xAE2D8A57)  ; P2[0] recovered
    (check-eq 53 (lle-phys-read32 0 (+ fcram #x74)) #x1E03AC9C)  ; P2[1] recovered
    (check-eq 54 (lle-phys-read32 0 (+ fcram #x78)) #x9EB76FAC)  ; P2[2] recovered
    (check-eq 55 (lle-phys-read32 0 (+ fcram #x7C)) #x45AF8E51)  ; P2[3] recovered

    ;; 6) Exact SHA-256 8-word digest (verified against Python hashlib.sha256)
    (check-eq 56 (lle-phys-read32 0 (+ fcram #x80)) #x6AD96146)  ; H0
    (check-eq 57 (lle-phys-read32 0 (+ fcram #x84)) #x0ED6B9FE)  ; H1
    (check-eq 58 (lle-phys-read32 0 (+ fcram #x88)) #x9892785B)  ; H2
    (check-eq 59 (lle-phys-read32 0 (+ fcram #x8C)) #x474CC763)  ; H3
    (check-eq 60 (lle-phys-read32 0 (+ fcram #x90)) #x2967435D)  ; H4
    (check-eq 61 (lle-phys-read32 0 (+ fcram #x94)) #x4AAD1B42)  ; H5
    (check-eq 62 (lle-phys-read32 0 (+ fcram #x98)) #x43A7BD52)  ; H6
    (check-eq 63 (lle-phys-read32 0 (+ fcram #x9C)) #x6E6A76C7)  ; H7

    ;; 7) ARM9 -> ARM11 Core 0 PXI completion & on-CPU verification
    (check-eq 64 (lle-phys-read32 0 (+ shared #x50)) #x00000050) ; Core 0 woke on GIC SPI #x50
    (check-eq 65 (lle-phys-read32 0 (+ shared #x54)) #x00000098) ; Core 0 PXI_SYNC11 byte 0
    (check-eq 66 (lle-phys-read32 0 (+ shared #x58)) #x6AD96146) ; Core 0 received SHA-256 H0 via PXI
    (check-eq 67 (lle-phys-read32 0 (+ shared #x5C)) #x9800ACE9) ; Core 0 received ARM9 ACK token
    (check-eq 68 (lle-phys-read32 0 (+ shared #x60)) 0)          ; Core 0 on-CPU verify diff == 0

    ;; 8) Clean final state: zero faults, zero IRQ lines, IRQ9_IF == 0, GICC_IAR == 1023, zero unmapped
    (check-eq 69 *lle-fault* 0)
    (check-eq 70 (arm-irq-line *arm11-0*) 0)
    (check-eq 71 (arm-irq-line *arm11-1*) 0)
    (check-eq 72 (arm-irq-line *arm11-2*) 0)
    (check-eq 73 (arm-irq-line *arm11-3*) 0)
    (check-eq 74 (arm-irq-line *arm9*)    0)
    (check-eq 75 (lle-phys-read32 1 #x10001004) 0)
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 76 c) (lle-phys-read32 0 #x17E0010C) 1023))
    (setq *bus-master* 0)
    (check-eq 80 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-mpcore-gic-prio-sgi-aes-sha256-batch98)
  (when (/= *fail* 0)
    (error "ctr_lle_live_mpcore_gic_prio_sgi_aes_sha256_batch98 failed"))
  (say 0 "ctr_lle_live_mpcore_gic_prio_sgi_aes_sha256_batch98: PASS")
  nil)

(main)
