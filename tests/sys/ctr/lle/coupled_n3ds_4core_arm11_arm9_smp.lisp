;;;; coupled_n3ds_4core_arm11_arm9_smp.lisp - Batch 59 live coupled New3DS Quad-Core ARM11 MPCore SMP
;;;;   (Cores 0..3 wake + GIC SGI broadcast + LDREX/STREX 4-core barrier + PDN_LGR_SOCMODE / 256 MiB FCRAM
;;;;   / L2C-310) + Live ARM946E-S MPU/Boot9 PXI Sync integration test:
;;;;   - ARM11 Core 0 (#x1FF80000):
;;;;       * Verifies New3DS CFG11_SOCINFO (#x10140FFC == 7) & SCU_CONFIG (#x17E00004 == 3, 4 CPUs).
;;;;       * Switches PDN_LGR_SOCMODE (#x10141300) 0 -> #x05 (804 MHz + L2C), acks GIC SPI #x59.
;;;;       * Configures New3DS L2C-310 (#x17E10000: reads ID #x410000C8, sets AUX_CTRL #x02060000,
;;;;         enables CTRL=1, runs INV_WAY #xFF + CACHE_SYNC).
;;;;       * Powers on Cores 2 & 3 via PDN_LGR_CPU_CNT2/3 (#x10141312/#x10141313 -> #x31) and
;;;;         broadcasts GIC SGI #3 to all other CPUs via GICD_SGIR (#x01000003, filter=1).
;;;;       * Joins Cores 1..3 in a live 4-core LDREX/STREX atomic barrier + bitmask in New3DS extended
;;;;         FCRAM (#x28000000: count -> 4, #x28000004: mask -> #xF), writes per-core signature.
;;;;       * Collects distinct completion SGIs from Cores 1..3 (SGI #4 -> #x0404, SGI #5 -> #x0805,
;;;;         SGI #6 -> #x0C06), runs L2C CLEAN_WAY + CACHE_SYNC, and forwards #x594C000F to ARM9 via
;;;;         PXI_SEND11 + PXI_SYNC11 (#x59 + ARM9 IRQ 12), then waits in WFI for ARM9 ACK (SPI #x50).
;;;;   - ARM11 Cores 1..3 (#x1FF80400/#x1FF80600/#x1FF80800):
;;;;       * Start halted/asleep; woken simultaneously by Core 0's GICD_SGIR broadcast (#x01000003).
;;;;       * Acknowledge SGI #3 (GICC_IAR == #x0003 / EOIR), read MPIDR (1..3), execute the live 4-core
;;;;         LDREX/STREX barrier & bitmask in New3DS extended FCRAM (#x28000000), send per-core
;;;;         completion SGIs (#4/#5/#6) back to Core 0, and park cleanly.
;;;;   - ARM946E-S (running live in Boot9 #xFFFF0000 with HIVECS):
;;;;       * Configures CP15 DTCM (#xFFF00000, 16 KiB) + MPU Regions 0..4 (background deny, Boot9 RO/Exec,
;;;;         ARM9 IO RW/NX, DTCM RW/NX, New3DS 128 MiB Extended FCRAM #x28000000 RW/NX), enables MPU+DTCM.
;;;;       * Enables ARM9 IRQ 12 (PXI_SYNC11) + PXI9 and halts in WFI.
;;;;       * Wakes on Core 0's PXI_SYNC11 IRQ 12, clears IF bit 12, verifies PXI_RECV9 (#x594C000F) and
;;;;         New3DS extended FCRAM barrier/mask through its live MPU, logs to DTCM (#xFFF00000), stamps
;;;;         #xA9590004 at #x28000030, sends ACK #xA959000F + PXI_SYNC9 (#xA9, SPI #x50), and parks.
;;;;   - Verifies clean final state: all 5 CPUs parked, *lle-fault* == 0, arm-irq-line == 0 on all 5 CPUs,
;;;;     GICC_IAR == 1023 on all 4 ARM11 cores, and *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*)
         (type u8 *emit-mode*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)
;; *emit-mode*: 0 = ARM11 phys, 1 = ARM9 phys, 2 = Boot9 ROM backing (+boot9+)
(defparameter *emit-mode* 0)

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

(defun emit-put32 (addr word)
  (declare (type u32 addr word))
  (if (= *emit-mode* 2)
      (mem-write 32 (+ +boot9+ (logand addr #xFFFF)) word :le)
      (lle-phys-write32 *emit-mode* addr word))
  nil)

(defun emit-w (word)
  (declare (type u32 word))
  (emit-put32 *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (emit-put32 *emit-lit* val)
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

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun emit-4core-barrier ()
  "Emit live 4-core LDREX/STREX barrier + bitmask in New3DS extended FCRAM (r8=#x28000000, r1=mpidr, r3=iar)."
  ;; 1) Atomic increment [r8 + 0] (barrier_count)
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
  ;; 3) Store per-core signature (#x59C00000 | (mpidr << 16) | iar) at [r8 + 0x10 + mpidr*4]
  (emit-lit 0 #x59C00000)
  (emit-mov-lsl-imm 2 1 16)
  (emit-orr-reg 0 0 2)
  (emit-orr-reg 0 0 3)
  (emit-add-imm 9 8 #x10)
  (emit-str-idx4 0 9 1)
  ;; 4) Spin until all 4 cores arrive ([r8 + 0] == 4)
  (let ((wait-pc *emit-pc*))
    (declare (type u32 wait-pc))
    (emit-ldr 0 8 0)
    (emit-cmp-imm 0 4)
    (emit-bne wait-pc))
  nil)

(defun emit-secondary-core (code-pc lit-pc sgi-reply-id)
  "Assemble secondary ARM11 core (1..3): ack broadcast SGI #3, join 4-core barrier, send completion SGI to Core 0, park."
  (declare (type u32 code-pc lit-pc sgi-reply-id))
  (setq *emit-mode* 0 *emit-pc* code-pc *emit-lit* lit-pc)
  (emit-lit 8  #x28000000)          ; New3DS extended FCRAM shared block
  (emit-lit 10 #x17E00100)          ; GICC base
  (emit-lit 11 #x17E01F00)          ; GICD_SGIR
  ;; Acknowledge broadcast SGI #3 from Core 0
  (emit-ldr 3 10 #x0C)              ; r3 = GICC_IAR (#x00000003)
  (emit-str 3 10 #x10)              ; GICC_EOIR
  ;; Read MPIDR (c0,c0,5 -> 1, 2, or 3)
  (emit-mrc-p15 1 0 0 5)
  ;; Join 4-core LDREX/STREX barrier in New3DS extended FCRAM
  (emit-4core-barrier)
  ;; Send per-core completion SGI (filter=0, target=bit 0 [Core 0])
  (emit-lit 0 (logior #x00010000 (logand sgi-reply-id #xF)))
  (emit-str 0 11 0)                 ; GICD_SGIR
  (let ((park-pc *emit-pc*))
    (declare (type u32 park-pc))
    (emit-park)
    park-pc))

(defun test-coupled-n3ds-4core-arm11-arm9-smp ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (ext-fcram #x28000000)
        (dtcm-log  #xFFF00000)
        (c0-park 0)
        (c1-park 0)
        (c2-park 0)
        (c3-park 0)
        (a9-park 0))
    (declare (type u64 u0)
             (type u32 ext-fcram dtcm-log c0-park c1-park c2-park c3-park a9-park))

    ;; Zero New3DS extended FCRAM shared region (#x28000000..#x280000FF)
    (lle-zero-range ext-fcram #x100)

    ;; Enable GIC interrupts:
    ;;   Core 0: SPI #x59 (PDN_LGR_SOCMODE), SPI #x50 (PXI_SYNC9), SGIs 4/5/6 (Cores 1/2/3 completion)
    ;;   Cores 1, 2, 3: SGI #3 (Core 0 broadcast wake)
    (gic-enable-core-id #x59 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 4 0)
    (gic-enable-core-id 5 0)
    (gic-enable-core-id 6 0)
    (gic-enable-core-id 3 1)
    (gic-enable-core-id 3 2)
    (gic-enable-core-id 3 3)

    ;; ---- Assemble ARM11 Cores 1, 2, 3 in AXI WRAM ----
    (setq c1-park (emit-secondary-core #x1FF80400 #x1FF80500 4))
    (setq c2-park (emit-secondary-core #x1FF80600 #x1FF80700 5))
    (setq c3-park (emit-secondary-core #x1FF80800 #x1FF80900 6))

    ;; ---- Assemble ARM11 Core 0 at #x1FF80000 (literal pool #x1FF80300) ----
    (setq *emit-mode* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80300)
    (emit-lit 8  ext-fcram)         ; r8  = #x28000000 (New3DS extended FCRAM)
    (emit-lit 10 #x17E00100)        ; r10 = GICC base
    (emit-lit 11 #x17E10000)        ; r11 = New3DS L2C-310 base
    ;; 1) Log CFG11_SOCINFO (#x10140FFC == 7) & SCU_CONFIG (#x17E00004 == 3)
    (emit-lit 4 #x10140FFC)
    (emit-ldr 0 4 0)
    (emit-str 0 8 #x40)             ; [ext+0x40] = SOCINFO (7)
    (emit-lit 4 #x17E00004)
    (emit-ldr 0 4 0)
    (emit-str 0 8 #x44)             ; [ext+0x44] = SCU_CONFIG (3)
    ;; 2) Switch PDN_LGR_SOCMODE (#x10141300) 0 -> #x05 (804 MHz + L2C) -> pulses GIC SPI #x59
    (emit-lit 4 #x10141300)
    (emit-mov 0 5)
    (emit-str 0 4 0)
    (emit-ldr 3 10 #x0C)            ; r3 = GICC_IAR (#x59)
    (emit-str 3 10 #x10)            ; GICC_EOIR
    ;; 3) Configure New3DS L2C-310: read ID, set AUX_CTRL=#x02060000, enable CTRL=1, INV_WAY + CACHE_SYNC
    (emit-ldr 0 11 #x000)           ; L2C_CACHE_ID (#x410000C8)
    (emit-str 0 8 #x48)             ; [ext+0x48] = L2C_CACHE_ID
    (emit-lit 0 #x02060000)
    (emit-str 0 11 #x104)           ; L2C_AUX_CTRL
    (emit-mov 0 1)
    (emit-str 0 11 #x100)           ; L2C_CTRL = 1
    (emit-mov 0 #xFF)
    (emit-str 0 11 #x77C)           ; L2C_INV_WAY = #xFF
    (emit-mov 0 0)
    (emit-str 0 11 #x730)           ; L2C_CACHE_SYNC = 0
    ;; 4) Power on Cores 2 & 3 via PDN_LGR_CPU_CNT2/3 (#x10141312/#x10141313)
    (emit-mov 0 1)
    (emit-strb 0 4 #x12)            ; PDN_LGR_CPU_CNT2 = 1 -> #x31
    (emit-strb 0 4 #x13)            ; PDN_LGR_CPU_CNT3 = 1 -> #x31
    ;; 5) Broadcast GIC SGI #3 to ALL OTHER CPUs (Cores 1, 2, 3) via GICD_SGIR (#x01000003)
    (emit-lit 4 #x17E01F00)
    (emit-lit 0 #x01000003)         ; filter=1 (all other CPUs), SGI #3
    (emit-str 0 4 0)
    ;; 6) Read MPIDR (0) and join 4-core LDREX/STREX barrier (r3 holds #x59)
    (emit-mrc-p15 1 0 0 5)
    (emit-4core-barrier)
    ;; 7) Collect all 3 completion SGIs from Cores 1..3 (#x0404, #x0805, #x0C06)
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
      (emit-add-imm 9 8 #x1C)       ; [ext + 0x1C + src_cpu*4] -> +0x20/+0x24/+0x28
      (emit-str-idx4 3 9 0)
      (emit-add-imm 6 6 1)
      (emit-cmp-imm 6 3)
      (emit-bne sgi-loop))
    ;; 8) Clean L2C & sync before handing off to ARM9 over PXI11->9
    (emit-mov 0 #xFF)
    (emit-str 0 11 #x7BC)           ; L2C_CLEAN_WAY = #xFF
    (emit-mov 0 0)
    (emit-str 0 11 #x730)           ; L2C_CACHE_SYNC = 0
    ;; 9) Send 4-core summary (#x594C0000 | core_mask) to ARM9 via PXI_SEND11 + PXI_SYNC11 (IRQ 12)
    (emit-lit 4 #x10163000)         ; PXI11 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)             ; PXI_CNT11 FIFO enable
    (emit-ldr 1 8 #x04)             ; r1 = core_mask (#x0000000F)
    (emit-lit 0 #x594C0000)
    (emit-orr-reg 0 0 1)            ; r0 = #x594C000F
    (emit-str 0 4 #x08)             ; PXI_SEND11
    (emit-lit 0 #xA0005900)         ; bit 31 IRQ_EN | bit 29 ARM9 IRQ 12 | sync byte #x59
    (emit-str 0 4 #x00)             ; PXI_SYNC11
    ;; 10) Wait in WFI for ARM9's PXI_SYNC9 -> GIC SPI #x50 ACK
    (emit-wfi)
    (emit-ldr 3 10 #x0C)            ; GICC_IAR -> #x50
    (emit-str 3 10 #x10)            ; GICC_EOIR
    (emit-str 3 8 #x4C)             ; [ext+0x4C] = #x50
    (emit-ldrb 0 4 #x00)            ; PXI_SYNC11 byte 0 -> #xA9
    (emit-str 0 8 #x50)             ; [ext+0x50] = #xA9
    (emit-ldr 0 4 #x0C)             ; PXI_RECV11 -> #xA959000F
    (emit-str 0 8 #x54)             ; [ext+0x54] = ARM9 PXI ACK
    (setq c0-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM946E-S Program in Boot9 ROM (#xFFFF0000, literal pool #xFFFF0200) ----
    (setq *emit-mode* 2 *emit-pc* #xFFFF0000 *emit-lit* #xFFFF0200)
    ;; 1) Configure DTCM (#xFFF00000, 16 KiB) & CP15 MPU Regions 0..4
    (emit-lit 0 #xFFF0000A) (emit-mcr-p15 0 9 1 0) ; DTCM: [#xFFF00000, 16 KiB)
    (emit-lit 0 #x0000003F) (emit-mcr-p15 0 6 0 0) ; r0: 4 GiB background deny
    (emit-lit 0 #xFFFF001F) (emit-mcr-p15 0 6 1 0) ; r1: 64 KiB Boot9 (#xFFFF0000) RO/Exec
    (emit-lit 0 #x1000001F) (emit-mcr-p15 0 6 2 0) ; r2: 64 KiB ARM9 IO (#x10000000) RW/NX
    (emit-lit 0 #xFFF0001B) (emit-mcr-p15 0 6 3 0) ; r3: 16 KiB DTCM (#xFFF00000) RW/NX
    (emit-lit 0 #x28000035) (emit-mcr-p15 0 6 4 0) ; r4: 128 MiB N3DS Ext FCRAM (#x28000000) RW/NX
    (emit-lit 0 #x00033350) (emit-mcr-p15 0 5 0 2) ; Ext Data AP: r1=5 (Priv RO), r2..r4=3 (RW), r0=0
    (emit-lit 0 #x00000030) (emit-mcr-p15 0 5 0 3) ; Ext Inst AP: r1=3 (Boot9 Exec), rest NX
    (emit-lit 0 #x00012079) (emit-mcr-p15 0 1 0 0) ; SCTLR: DTCM (16) + HIVECS (13) + MPU (0)
    ;; 2) Enable ARM9 IRQ 12 (PXI_SYNC11) & PXI9, then halt in WFI
    (emit-lit 5 #x10001000)         ; ARM9 IRQ controller base (IE=+0, IF=+4)
    (emit-lit 0 #x00001000)         ; bit 12 = PXI_SYNC11
    (emit-str 0 5 #x00)             ; IE = #x1000
    (emit-lit 4 #x10008000)         ; PXI9 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)             ; PXI_CNT9 FIFO enable
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)             ; PXI_SYNC9 IRQ_EN
    (emit-wfi)                      ; Halt until Core 0 finishes 4-core SMP barrier & rings PXI_SYNC11
    ;; 3) Woke on IRQ 12: clear IF bit 12, read PXI9 & verify N3DS extended FCRAM through live MPU
    (emit-lit 0 #x00001000)
    (emit-str 0 5 #x04)             ; IF clear bit 12
    (emit-lit 1 dtcm-log)           ; r1 = #xFFF00000 (DTCM)
    (emit-lit 8 ext-fcram)          ; r8 = #x28000000 (N3DS extended FCRAM via MPU r4)
    (emit-ldrb 2 4 #x00)            ; PXI_SYNC9 byte 0 (#x59)
    (emit-ldr 3 4 #x0C)             ; PXI_RECV9 (#x594C000F)
    (emit-ldr 6 8 #x00)             ; barrier_count (4)
    (emit-ldr 7 8 #x04)             ; core_mask (#xF)
    (emit-str 2 1 #x00)             ; dtcm[0x00] = #x59
    (emit-str 3 1 #x04)             ; dtcm[0x04] = #x594C000F
    (emit-str 6 1 #x08)             ; dtcm[0x08] = 4
    (emit-str 7 1 #x0C)             ; dtcm[0x0C] = #xF
    ;; Stamp ARM9 verification word (#xA9590000 | barrier_count) into N3DS extended FCRAM
    (emit-lit 0 #xA9590000)
    (emit-orr-reg 0 0 6)            ; #xA9590004
    (emit-str 0 8 #x30)             ; [ext+0x30] = #xA9590004
    ;; Send ACK (#xA9590000 | core_mask) back to Core 0 over PXI9->11 + PXI_SYNC9 (#xA9, SPI #x50)
    (emit-lit 0 #xA9590000)
    (emit-orr-reg 0 0 7)            ; #xA959000F
    (emit-str 0 4 #x08)             ; PXI_SEND9
    (emit-lit 0 #xA000A900)         ; bit 31 IRQ_EN | bit 29 SPI #x50 | sync byte #xA9
    (emit-str 0 4 #x00)             ; PXI_SYNC9
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Initialize CPU states: Core 0 & ARM9 running; Cores 1..3 asleep/halted until SGIR broadcast ----
    (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #x1FF80400 (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 1
          (arm-pc *arm11-2*) #x1FF80600 (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 1
          (arm-pc *arm11-3*) #x1FF80800 (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 1
          (aref (arm-cp15 *arm9*) +cp15-control+) #x00002078 ; MPU/TCM off, HIVECS V=1
          (aref (arm-cp15 *arm9*) +cp15-itcm+) 0
          (aref (arm-cp15 *arm9*) +cp15-dtcm+) 0
          (arm-vbase *arm9*) #xFFFF0000
          (arm-pc *arm9*) #xFFFF0000
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 0)
    (setq *bus-master* 0
          *arm11-1-awake* 0
          *arm11-2-awake* 0
          *arm11-3-awake* 0)

    ;; Phase 1: after 60 lle-steps, ARM9 has enabled Boot9 MPU+DTCM and halted in WFI (27 insns = 54 steps),
    ;; while Core 0 has broadcast GICD_SGIR #3 waking Cores 1, 2, 3 (~30 steps), before PXI11->9 handoff (~105 steps)!
    (dotimes (i 60) (lle-step))
    (check-eq 1 *arm11-1-awake* 1)
    (check-eq 2 *arm11-2-awake* 1)
    (check-eq 3 *arm11-3-awake* 1)
    (check-eq 4 (arm-halted *arm9*) 1)

    ;; Phase 2: step until 4-core barrier + SGIs + L2C + ARM9 Boot9/MPU PXI handoff all complete and all 5 CPUs park
    (dotimes (i 300) (lle-step))

    ;; 1) All 5 CPUs cleanly parked and unhalted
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

    ;; 2) New3DS hardware state: PDN_LGR_SOCMODE, PDN_LGR_CPU_CNT2/3, L2C-310, SOCINFO, SCU_CONFIG
    (check-eq 15 (lle-phys-read32 0 (+ ext-fcram #x40)) #x00000007) ; CFG11_SOCINFO (New3DS)
    (check-eq 16 (lle-phys-read32 0 (+ ext-fcram #x44)) #x00000003) ; SCU_CONFIG (4 CPUs)
    (check-eq 17 (lle-phys-read32 0 (+ ext-fcram #x48)) #x410000C8) ; L2C_CACHE_ID
    (check-eq 18 (lle-phys-read32 0 #x10141300) #x00000005)         ; PDN_LGR_SOCMODE == 5
    (check-eq 19 (lle-phys-read8  0 #x10141312) #x31)               ; PDN_LGR_CPU_CNT2 ready
    (check-eq 20 (lle-phys-read8  0 #x10141313) #x31)               ; PDN_LGR_CPU_CNT3 ready
    (check-eq 21 (lle-phys-read32 0 #x17E10100) #x00000001)         ; L2C_CTRL enabled
    (check-eq 22 (lle-phys-read32 0 #x17E10104) #x02060000)         ; L2C_AUX_CTRL

    ;; 3) 4-core LDREX/STREX barrier, bitmask, per-core signatures, and completion SGIs in 256 MiB FCRAM
    (check-eq 23 (lle-phys-read32 0 (+ ext-fcram #x00)) 4)          ; barrier_count == 4
    (check-eq 24 (lle-phys-read32 0 (+ ext-fcram #x04)) #x0000000F) ; core_mask == 0xF (Cores 0..3)
    (check-eq 25 (lle-phys-read32 0 (+ ext-fcram #x10)) #x59C00059) ; Core 0 sig (MPIDR=0, SPI #x59)
    (check-eq 26 (lle-phys-read32 0 (+ ext-fcram #x14)) #x59C10003) ; Core 1 sig (MPIDR=1, SGI #3)
    (check-eq 27 (lle-phys-read32 0 (+ ext-fcram #x18)) #x59C20003) ; Core 2 sig (MPIDR=2, SGI #3)
    (check-eq 28 (lle-phys-read32 0 (+ ext-fcram #x1C)) #x59C30003) ; Core 3 sig (MPIDR=3, SGI #3)
    (check-eq 29 (lle-phys-read32 0 (+ ext-fcram #x20)) #x00000404) ; Core 0 received SGI #4 from CPU 1
    (check-eq 30 (lle-phys-read32 0 (+ ext-fcram #x24)) #x00000805) ; Core 0 received SGI #5 from CPU 2
    (check-eq 31 (lle-phys-read32 0 (+ ext-fcram #x28)) #x00000C06) ; Core 0 received SGI #6 from CPU 3

    ;; 4) ARM946E-S Boot9 MPU + DTCM + PXI roundtrip telemetry
    (check-eq 32 (logand (aref (arm-cp15 *arm9*) +cp15-control+) #x00012001) #x00012001) ; DTCM+HIVECS+MPU
    (check-eq 33 (lle-phys-read32 1 (+ dtcm-log #x00)) #x00000059)  ; ARM9 saw PXI_SYNC9 byte 0 == #x59
    (check-eq 34 (lle-phys-read32 1 (+ dtcm-log #x04)) #x594C000F)  ; ARM9 received Core 0 summary
    (check-eq 35 (lle-phys-read32 1 (+ dtcm-log #x08)) 4)           ; ARM9 read barrier_count via MPU r4
    (check-eq 36 (lle-phys-read32 1 (+ dtcm-log #x0C)) #x0000000F)  ; ARM9 read core_mask via MPU r4
    (check-eq 37 (lle-phys-read32 0 (+ ext-fcram #x30)) #xA9590004) ; ARM9 stamp in N3DS ext FCRAM
    (check-eq 38 (lle-phys-read32 0 (+ ext-fcram #x4C)) #x00000050) ; Core 0 woke on GIC SPI #x50
    (check-eq 39 (lle-phys-read32 0 (+ ext-fcram #x50)) #x000000A9) ; Core 0 saw PXI_SYNC11 byte 0 == #xA9
    (check-eq 40 (lle-phys-read32 0 (+ ext-fcram #x54)) #xA959000F) ; Core 0 received ARM9 PXI ACK

    ;; 5) Clean final state: zero faults, zero IRQ lines, GICC_IAR == 1023 on all 4 cores, zero unmapped
    (check-eq 41 *lle-fault* 0)
    (check-eq 42 (arm-irq-line *arm11-0*) 0)
    (check-eq 43 (arm-irq-line *arm11-1*) 0)
    (check-eq 44 (arm-irq-line *arm11-2*) 0)
    (check-eq 45 (arm-irq-line *arm11-3*) 0)
    (check-eq 46 (arm-irq-line *arm9*)    0)
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 47 c) (lle-phys-read32 0 #x17E0010C) 1023))
    (setq *bus-master* 0)
    (check-eq 51 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-coupled-n3ds-4core-arm11-arm9-smp)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_n3ds_4core_arm11_arm9_smp failed"))
  (say 0 "ctr_lle_coupled_n3ds_4core_arm11_arm9_smp: PASS")
  nil)

(main)
