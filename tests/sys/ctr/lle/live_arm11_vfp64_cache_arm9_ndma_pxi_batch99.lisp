;;;; live_arm11_vfp64_cache_arm9_ndma_pxi_batch99.lisp - 3DS (CTR) LLE Batch 99:
;;;;   Live Dual-CPU ARM11 Core 0 VFPv2 Double-Precision (F64) & Conversions + CP15 Cache/Barrier Ops +
;;;;   ARM946E-S Multi-Channel NDMA (Fill Mode + Memory-to-Memory Copy) & IRQ9 + PXI Integration via lle-step:
;;;;   - Both ARM11 Core 0 and ARM946E-S execute live machine code concurrently:
;;;;     1) ARM11 Core 0 (#x1FF80000):
;;;;        * Enables CPACR (CP10/CP11 full access = #x00F00000) and FPEXC.EN = 1 (#x40000000).
;;;;        * Executes live VFPv2 F64 & conversion suite:
;;;;          - VADD.F64: 12.5 + 3.75 = 16.25 (#x40304000_00000000)
;;;;          - VSUB.F64: 12.5 - 3.75 = 8.75  (#x40218000_00000000)
;;;;          - VMUL.F64: 12.5 * 3.75 = 46.875 (#x40477000_00000000)
;;;;          - VDIV.F64: 12.5 / 3.75 = 3.3333333333333335 (#x400AAAAA_AAAAAAAB)
;;;;          - VMLA.F64: 2.25 + (12.5 * 3.75) = 49.125 (#x40489000_00000000)
;;;;          - VSQRT.F64: sqrt(2.0) = 1.4142135623730951 (#x3FF6A09E_667F3BCD)
;;;;          - VCMP.F64 + VMRS APSR_nzcv, FPSCR for > (#x20000000), < (#x80000000), == (#x60000000)
;;;;          - VCVT.S32.F64(-42.75) = -42 (#xFFFFFFD6, round toward zero)
;;;;          - VCVT.F32.F64(12.5/3.75) = 3.3333333f (#x40555555)
;;;;          - VCVT.F64.F32(3.3333333f) = #x400AAAAA_A0000000
;;;;        * Executes ARM11 CP15 cache & barrier ops (DSB c7,c10,4; ISB c7,c5,4; DMB c7,c10,5;
;;;;          ICIALLU c7,c5,0; DCCISW c7,c14,0) with zero faults.
;;;;        * Sends FCRAM src/fill/dst addresses over PXI11->9 + PXI_SYNC11 (IRQ9 #12), halts in WFI,
;;;;          wakes on GIC SPI #x50, pops ARM9's NDMA checksum + ACK (#x9900ACE9), verifies on-CPU,
;;;;          and parks cleanly.
;;;;     2) ARM946E-S (#x08000000):
;;;;        * Enables IRQ9 bits 0, 1, 12 (NDMA0, NDMA1, PXI_SYNC11) + PXI9 and halts in WFI.
;;;;        * Wakes on IRQ9 #12, acks IF bit 12, pops fcram-src, fcram-fill, fcram-dst.
;;;;        * Runs NDMA0 in Fill Mode (64 bytes = 16 words of #x99F1115A), observes & acks IRQ9 #0.
;;;;        * Runs NDMA1 in Mem-to-Mem Copy (64 bytes = 16 words fcram-src -> fcram-dst), observes & acks IRQ9 #1.
;;;;        * Verifies every word of both 64-byte regions on-CPU (diff == 0), computes 32-bit XOR checksum
;;;;          (#xA9E1516A), sends checksum + ACK (#x9900ACE9) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50),
;;;;          and parks cleanly.
;;;;   - Verifies clean final state: both CPUs parked & unhalted, *lle-fault* == 0,
;;;;     arm-irq-line == 0 on ARM11 Core 0 & ARM9, IRQ9_IF == 0, GICC_IAR == 1023,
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

(defun gic-enable-spi (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (setq *bus-master* 0)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (let ((taddr (+ #x17E01800 tw)))
      (declare (type u32 taddr))
      (lle-write32 0 taddr (logior (lle-read32 0 taddr) (ash 1 tb))))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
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

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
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

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-mcr-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-wfi ()
  ;; MCR p15, 0, r0, c7, c0, 4
  (emit-w #xEE070F90)
  nil)

(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12)))
  nil)

(defun emit-vmrs-apsr ()
  ;; VMRS APSR_nzcv, FPSCR
  (emit-w #xEEF1FA10)
  nil)

(defun emit-vmov-r-from-s (rt sn)
  (declare (type u32 rt sn))
  (emit-w (logior #xEE100A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vmov-d-from-rr (dm rt rt2)
  (declare (type u32 dm rt rt2))
  (emit-w (logior #xEC400B10
                  (ash (logand rt2 #xF) 16)
                  (ash (logand rt #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vmov-rr-from-d (rt rt2 dm)
  (declare (type u32 rt rt2 dm))
  (emit-w (logior #xEC500B10
                  (ash (logand rt2 #xF) 16)
                  (ash (logand rt #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vadd-f64 (dd dn dm)
  (declare (type u32 dd dn dm))
  (emit-w (logior #xEE300B00
                  (ash (logand dn #xF) 16)
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vsub-f64 (dd dn dm)
  (declare (type u32 dd dn dm))
  (emit-w (logior #xEE300B40
                  (ash (logand dn #xF) 16)
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vmul-f64 (dd dn dm)
  (declare (type u32 dd dn dm))
  (emit-w (logior #xEE200B00
                  (ash (logand dn #xF) 16)
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vdiv-f64 (dd dn dm)
  (declare (type u32 dd dn dm))
  (emit-w (logior #xEE800B00
                  (ash (logand dn #xF) 16)
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vmla-f64 (dd dn dm)
  (declare (type u32 dd dn dm))
  (emit-w (logior #xEE000B00
                  (ash (logand dn #xF) 16)
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vsqrt-f64 (dd dm)
  (declare (type u32 dd dm))
  (emit-w (logior #xEEB10BC0
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vcmp-f64 (dd dm)
  (declare (type u32 dd dm))
  (emit-w (logior #xEEB40B40
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vcvt-s32-f64 (sd dm)
  (declare (type u32 sd dm))
  (emit-w (logior #xEEBD0BC0
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vcvt-f32-f64 (sd dm)
  (declare (type u32 sd dm))
  (emit-w (logior #xEEB70BC0
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vcvt-f64-f32 (dd sm)
  (declare (type u32 dd sm))
  (emit-w (logior #xEEB70AC0
                  (ash (logand dd #xF) 12)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-park ()
  ;; B .
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-arm11-vfp64-cache-arm9-ndma-pxi-batch99 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (shared     #x1FF81000)
        (fcram-src  #x2000B000)
        (fcram-fill #x2000B100)
        (fcram-dst  #x2000B200)
        (a9-log     #x08001000)
        (fill-pat   #x99F1115A)
        (exp-csum   #xA9E1516A)
        (a11-park   0)
        (a9-park    0))
    (declare (type u64 u0)
             (type u32 shared fcram-src fcram-fill fcram-dst a9-log fill-pat exp-csum a11-park a9-park))

    ;; Stage 16 distinct 32-bit source words (64 bytes) in FCRAM + guard words past fill/dst regions
    (dotimes (i 16)
      (lle-phys-write32 0 (+ fcram-src (* i 4)) (wrap 32 (+ #x99100000 (* i #x01030507)))))
    (lle-phys-write32 0 (+ fcram-fill #x40) #xDEADBEEF)
    (lle-phys-write32 0 (+ fcram-dst  #x40) #xDEADBEEF)

    ;; Enable GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-spi #x50)

    ;; ---- Assemble ARM11 Core 0 (#x1FF80000, literal pool #x1FF80400) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80400)
    (emit-lit 8  shared)             ; r8  = #x1FF81000 (shared AXI WRAM log)
    (emit-lit 10 #x17E00100)         ; r10 = GICC base

    ;; 1) Enable VFPv2: CPACR (CP10/CP11 full access = #x00F00000) + FPEXC.EN = 1 (#x40000000)
    (emit-lit 0 #x00F00000)
    (emit-mcr-p15 0 1 0 2)           ; CPACR
    (emit-lit 0 #x40000000)
    (emit-vmsr-fpexc 0)              ; FPEXC.EN = 1

    ;; 2) Live VFPv2 Double-Precision (F64) & Conversion Suite
    ;; Load d0 = 12.5 (#x40290000_00000000), d1 = 3.75 (#x400E0000_00000000)
    (emit-mov 0 0)
    (emit-lit 1 #x40290000)
    (emit-vmov-d-from-rr 0 0 1)      ; d0 = 12.5
    (emit-lit 1 #x400E0000)
    (emit-vmov-d-from-rr 1 0 1)      ; d1 = 3.75

    ;; VADD.F64: d2 = 12.5 + 3.75 = 16.25 (#x40304000_00000000)
    (emit-vadd-f64 2 0 1)
    (emit-vmov-rr-from-d 2 3 2)
    (emit-str 2 8 #x00)
    (emit-str 3 8 #x04)

    ;; VSUB.F64: d3 = 12.5 - 3.75 = 8.75 (#x40218000_00000000)
    (emit-vsub-f64 3 0 1)
    (emit-vmov-rr-from-d 2 3 3)
    (emit-str 2 8 #x08)
    (emit-str 3 8 #x0C)

    ;; VMUL.F64: d4 = 12.5 * 3.75 = 46.875 (#x40477000_00000000)
    (emit-vmul-f64 4 0 1)
    (emit-vmov-rr-from-d 2 3 4)
    (emit-str 2 8 #x10)
    (emit-str 3 8 #x14)

    ;; VDIV.F64: d5 = 12.5 / 3.75 = 3.3333333333333335 (#x400AAAAA_AAAAAAAB)
    (emit-vdiv-f64 5 0 1)
    (emit-vmov-rr-from-d 2 3 5)
    (emit-str 2 8 #x18)
    (emit-str 3 8 #x1C)

    ;; VMLA.F64: d6 = 2.25 + (12.5 * 3.75) = 49.125 (#x40489000_00000000)
    (emit-lit 1 #x40020000)          ; r0 is still 0 -> 2.25
    (emit-vmov-d-from-rr 6 0 1)
    (emit-vmla-f64 6 0 1)
    (emit-vmov-rr-from-d 2 3 6)
    (emit-str 2 8 #x20)
    (emit-str 3 8 #x24)

    ;; VSQRT.F64: d7 = sqrt(2.0) = 1.4142135623730951 (#x3FF6A09E_667F3BCD)
    (emit-lit 1 #x40000000)          ; 2.0
    (emit-vmov-d-from-rr 7 0 1)
    (emit-vsqrt-f64 7 7)
    (emit-vmov-rr-from-d 2 3 7)
    (emit-str 2 8 #x28)
    (emit-str 3 8 #x2C)

    ;; VCMP.F64 + VMRS APSR_nzcv, FPSCR: >, <, ==
    (emit-vcmp-f64 2 3)              ; 16.25 > 8.75 -> NZCV = 0010 (#x20000000)
    (emit-vmrs-apsr)
    (emit-mrs-cpsr 2)
    (emit-str 2 8 #x30)

    (emit-vcmp-f64 3 2)              ; 8.75 < 16.25 -> NZCV = 1000 (#x80000000)
    (emit-vmrs-apsr)
    (emit-mrs-cpsr 2)
    (emit-str 2 8 #x34)

    (emit-vcmp-f64 2 2)              ; 16.25 == 16.25 -> NZCV = 0110 (#x60000000)
    (emit-vmrs-apsr)
    (emit-mrs-cpsr 2)
    (emit-str 2 8 #x38)

    ;; VCVT.S32.F64: s18 = (s32)(-42.75) = -42 (#xFFFFFFD6)
    (emit-lit 1 #xC0456000)          ; -42.75 (lo=0, hi=#xC0456000)
    (emit-vmov-d-from-rr 8 0 1)      ; d8 = -42.75
    (emit-vcvt-s32-f64 18 8)         ; s18 = -42
    (emit-vmov-r-from-s 2 18)
    (emit-str 2 8 #x3C)

    ;; VCVT.F32.F64: s19 = (f32)(12.5 / 3.75) = #x40555555
    (emit-vcvt-f32-f64 19 5)
    (emit-vmov-r-from-s 2 19)
    (emit-str 2 8 #x40)

    ;; VCVT.F64.F32: d10 = (f64)(s19) = #x400AAAAA_A0000000
    (emit-vcvt-f64-f32 10 19)
    (emit-vmov-rr-from-d 2 3 10)
    (emit-str 2 8 #x44)
    (emit-str 3 8 #x48)

    ;; 3) ARM11 CP15 Cache & Barrier Ops (zero faults)
    (emit-mov 0 0)
    (emit-mcr-p15 0 7 10 4)          ; DSB     (MCR p15, 0, r0, c7, c10, 4)
    (emit-mcr-p15 0 7 5 4)           ; ISB     (MCR p15, 0, r0, c7, c5, 4)
    (emit-mcr-p15 0 7 10 5)          ; DMB     (MCR p15, 0, r0, c7, c10, 5)
    (emit-mcr-p15 0 7 5 0)           ; ICIALLU (MCR p15, 0, r0, c7, c5, 0)
    (emit-mcr-p15 0 7 14 0)          ; DCCISW  (MCR p15, 0, r0, c7, c14, 0)
    (emit-lit 2 #x99CACC3E)
    (emit-str 2 8 #x4C)              ; [shared+0x4C] = post-CP15 sentinel

    ;; 4) Send FCRAM src/fill/dst addresses to ARM9 over PXI11->9 + PXI_SYNC11 (IRQ9 #12)
    (emit-lit 4 #x10163000)          ; r4 = PXI11 base
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)              ; PXI_CNT11 FIFO enable
    (emit-lit 0 fcram-src)
    (emit-str 0 4 #x08)              ; PXI_SEND11 word 0 = fcram-src
    (emit-lit 0 fcram-fill)
    (emit-str 0 4 #x08)              ; PXI_SEND11 word 1 = fcram-fill
    (emit-lit 0 fcram-dst)
    (emit-str 0 4 #x08)              ; PXI_SEND11 word 2 = fcram-dst
    (emit-lit 0 #xA0009900)          ; bit 31 IRQ_EN | bit 29 ARM9 IRQ 12 | sync byte #x99
    (emit-str 0 4 #x00)              ; PXI_SYNC11

    ;; 5) Halt in WFI for ARM9's PXI_SYNC9 (GIC SPI #x50) completion reply
    (emit-wfi)
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x00000050
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-str 3 8 #x50)              ; [shared+0x50] = #x50
    (emit-ldrb 0 4 #x00)             ; PXI_SYNC11 byte 0 -> #x99
    (emit-str 0 8 #x54)              ; [shared+0x54] = #x99
    (emit-ldr 5 4 #x0C)              ; PXI_RECV11 word 0 = NDMA checksum (#xA9E1516A)
    (emit-str 5 8 #x58)              ; [shared+0x58] = checksum
    (emit-ldr 6 4 #x0C)              ; PXI_RECV11 word 1 = ACK (#x9900ACE9)
    (emit-str 6 8 #x5C)              ; [shared+0x5C] = ACK

    ;; On-CPU verification: checksum == #xA9E1516A and ACK == #x9900ACE9
    (emit-lit 0 exp-csum)
    (emit-eor 2 5 0)
    (emit-lit 0 #x9900ACE9)
    (emit-eor 1 6 0)
    (emit-orr 2 2 1)
    (emit-str 2 8 #x60)              ; [shared+0x60] = 0 on exact match
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM946E-S Program (#x08000000, literal pool #x08000400) ----
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000400)
    (emit-lit 0  #x10008000)         ; r0  = PXI9 base
    (emit-lit 10 #x10001000)         ; r10 = IRQ9 base
    (emit-lit 11 a9-log)             ; r11 = a9-log (#x08001000)

    ;; 1) Enable IRQ9 bits 0 (NDMA0), 1 (NDMA1), 12 (PXI_SYNC11) + PXI9, then halt in WFI
    (emit-lit 1 #x00001003)
    (emit-str 1 10 #x00)             ; IRQ9_IE
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x04)              ; PXI_CNT9 FIFO enable
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x00)              ; PXI_SYNC9 IRQ_EN
    (emit-wfi)

    ;; 2) Woke on IRQ9 #12: ack IF bit 12, read PXI_SYNC9 & pop fcram-src/fill/dst
    (emit-ldr 3 10 #x04)             ; IRQ9_IF -> #x00001000
    (emit-str 3 11 #x00)             ; a9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)             ; W1C ack
    (emit-ldrb 2 0 #x00)             ; PXI_SYNC9 byte 0 -> #x99
    (emit-str 2 11 #x04)             ; a9-log[0x04] = #x99
    (emit-ldr 5 0 #x0C)              ; r5 = fcram-src (#x2000B000)
    (emit-str 5 11 #x08)             ; a9-log[0x08]
    (emit-ldr 6 0 #x0C)              ; r6 = fcram-fill (#x2000B100)
    (emit-str 6 11 #x0C)             ; a9-log[0x0C]
    (emit-ldr 7 0 #x0C)              ; r7 = fcram-dst (#x2000B200)
    (emit-str 7 11 #x10)             ; a9-log[0x10]

    ;; 3) Enable NDMA_GCNT (#x10002000 = 1)
    (emit-lit 4 #x10002000)          ; r4 = NDMA base
    (emit-mov 1 1)
    (emit-str 1 4 #x00)              ; NDMA_GCNT = 1

    ;; 4) NDMA0 Fill Mode: fill 64 bytes (16 words) at fcram-fill with #x99F1115A + IRQ9 #0
    (emit-str 6 4 #x08)              ; NDMA0_DAD = fcram-fill
    (emit-mov 1 16)
    (emit-str 1 4 #x0C)              ; NDMA0_TCNT = 16 words
    (emit-str 1 4 #x10)              ; NDMA0_WCNT = 16 words
    (emit-lit 1 fill-pat)
    (emit-str 1 4 #x18)              ; NDMA0_FDATA = #x99F1115A
    (emit-lit 1 #xD0006000)          ; ENABLE | IRQ_EN | IMMEDIATE | SRC=FILL(3) | DST=INC(0)
    (emit-str 1 4 #x1C)              ; NDMA0_CNT -> runs immediate + raises IRQ9 #0
    (emit-ldr 3 10 #x04)             ; IRQ9_IF -> #x00000001
    (emit-str 3 11 #x14)             ; a9-log[0x14] = #x00000001
    (emit-str 3 10 #x04)             ; W1C ack IRQ9 #0
    (emit-ldr 2 4 #x1C)              ; NDMA0_CNT post-completion -> #x50006000
    (emit-str 2 11 #x18)             ; a9-log[0x18]

    ;; 5) NDMA1 Memory-to-Memory Copy: copy 64 bytes (16 words) fcram-src -> fcram-dst + IRQ9 #1
    (emit-str 5 4 #x20)              ; NDMA1_SAD = fcram-src
    (emit-str 7 4 #x24)              ; NDMA1_DAD = fcram-dst
    (emit-mov 1 16)
    (emit-str 1 4 #x28)              ; NDMA1_TCNT = 16 words
    (emit-str 1 4 #x2C)              ; NDMA1_WCNT = 16 words
    (emit-lit 1 #xD0000000)          ; ENABLE | IRQ_EN | IMMEDIATE | SRC=INC(0) | DST=INC(0)
    (emit-str 1 4 #x38)              ; NDMA1_CNT -> runs immediate + raises IRQ9 #1
    (emit-ldr 3 10 #x04)             ; IRQ9_IF -> #x00000002
    (emit-str 3 11 #x1C)             ; a9-log[0x1C] = #x00000002
    (emit-str 3 10 #x04)             ; W1C ack IRQ9 #1
    (emit-ldr 2 4 #x38)              ; NDMA1_CNT post-completion -> #x50000000
    (emit-str 2 11 #x20)             ; a9-log[0x20]

    ;; 6) Verify all 16 words of fcram-fill (== fill-pat) and fcram-dst (== fcram-src) on-CPU,
    ;;    and compute 32-bit XOR checksum: csum = fcram-fill[0] ^ XOR_{i=0..15} fcram-dst[i]
    (emit-mov 8 0)                   ; r8 = diff accumulator (expect 0)
    (emit-ldr 9 6 0)                 ; r9 = csum seed = fcram-fill[0]
    (emit-lit 12 fill-pat)           ; r12 = expected fill pattern
    (emit-mov 4 0)                   ; r4 = loop counter (0..15)
    (let ((vloop *emit-pc*))
      (declare (type u32 vloop))
      (emit-ldr 1 6 0)               ; r1 = *fcram-fill
      (emit-eor 1 1 12)
      (emit-orr 8 8 1)               ; diff |= (fill_word ^ fill_pat)
      (emit-ldr 2 5 0)               ; r2 = *fcram-src
      (emit-ldr 3 7 0)               ; r3 = *fcram-dst
      (emit-eor 9 9 3)               ; csum ^= dst_word
      (emit-eor 2 2 3)
      (emit-orr 8 8 2)               ; diff |= (src_word ^ dst_word)
      (emit-add-imm 5 5 4)
      (emit-add-imm 6 6 4)
      (emit-add-imm 7 7 4)
      (emit-add-imm 4 4 1)
      (emit-cmp-imm 4 16)
      (emit-bne vloop))
    (emit-str 8 11 #x24)             ; a9-log[0x24] = 0 on exact 32-word match
    (emit-str 9 11 #x28)             ; a9-log[0x28] = #xA9E1516A

    ;; 7) Send NDMA checksum + ACK token to ARM11 Core 0 over PXI9->11 + PXI_SYNC9 (GIC SPI #x50)
    (emit-str 9 0 #x08)              ; PXI_SEND9 word 0 = checksum (#xA9E1516A)
    (emit-lit 1 #x9900ACE9)
    (emit-str 1 0 #x08)              ; PXI_SEND9 word 1 = ACK token
    (emit-lit 1 #xA0009900)          ; bit 31 IRQ_EN | bit 29 SPI #x50 | sync byte #x99
    (emit-str 1 0 #x00)              ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Launch both CPUs live: ARM11 Core 0 + ARM946E-S ----
    (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm9*)    #x08000000 (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    0)
    (setq *bus-master* 0)

    ;; Step live dual-CPU execution until both park cleanly
    (dotimes (i 1000) (lle-step))

    ;; 1) Both CPUs cleanly parked & unhalted; VFPv2 CPACR & FPEXC enabled
    (check-eq 1  (arm-pc *arm11-0*) a11-park)
    (check-eq 2  (arm-halted *arm11-0*) 0)
    (check-eq 3  (arm-pc *arm9*) a9-park)
    (check-eq 4  (arm-halted *arm9*) 0)
    (check-eq 5  (aref (arm-cp15 *arm11-0*) +cp15-cpacr+) #x00F00000)
    (check-eq 6  (arm-fpexc *arm11-0*) #x40000000)

    ;; 2) ARM11 VFPv2 Double-Precision (F64) & Conversion exact IEEE-754 results
    (check-eq 7  (lle-phys-read32 0 (+ shared #x00)) #x00000000) ; VADD.F64 lo
    (check-eq 8  (lle-phys-read32 0 (+ shared #x04)) #x40304000) ; VADD.F64 hi (16.25)
    (check-eq 9  (lle-phys-read32 0 (+ shared #x08)) #x00000000) ; VSUB.F64 lo
    (check-eq 10 (lle-phys-read32 0 (+ shared #x0C)) #x40218000) ; VSUB.F64 hi (8.75)
    (check-eq 11 (lle-phys-read32 0 (+ shared #x10)) #x00000000) ; VMUL.F64 lo
    (check-eq 12 (lle-phys-read32 0 (+ shared #x14)) #x40477000) ; VMUL.F64 hi (46.875)
    (check-eq 13 (lle-phys-read32 0 (+ shared #x18)) #xAAAAAAAB) ; VDIV.F64 lo (12.5/3.75)
    (check-eq 14 (lle-phys-read32 0 (+ shared #x1C)) #x400AAAAA) ; VDIV.F64 hi
    (check-eq 15 (lle-phys-read32 0 (+ shared #x20)) #x00000000) ; VMLA.F64 lo
    (check-eq 16 (lle-phys-read32 0 (+ shared #x24)) #x40489000) ; VMLA.F64 hi (49.125)
    (check-eq 17 (lle-phys-read32 0 (+ shared #x28)) #x667F3BCD) ; VSQRT.F64 lo (sqrt(2.0))
    (check-eq 18 (lle-phys-read32 0 (+ shared #x2C)) #x3FF6A09E) ; VSQRT.F64 hi
    (check-eq 19 (logand (lle-phys-read32 0 (+ shared #x30)) #xF0000000) #x20000000) ; VCMP.F64 >
    (check-eq 20 (logand (lle-phys-read32 0 (+ shared #x34)) #xF0000000) #x80000000) ; VCMP.F64 <
    (check-eq 21 (logand (lle-phys-read32 0 (+ shared #x38)) #xF0000000) #x60000000) ; VCMP.F64 ==
    (check-eq 22 (lle-phys-read32 0 (+ shared #x3C)) #xFFFFFFD6) ; VCVT.S32.F64(-42.75) = -42
    (check-eq 23 (lle-phys-read32 0 (+ shared #x40)) #x40555555) ; VCVT.F32.F64(12.5/3.75)
    (check-eq 24 (lle-phys-read32 0 (+ shared #x44)) #xA0000000) ; VCVT.F64.F32 lo
    (check-eq 25 (lle-phys-read32 0 (+ shared #x48)) #x400AAAAA) ; VCVT.F64.F32 hi
    (check-eq 26 (lle-phys-read32 0 (+ shared #x4C)) #x99CACC3E) ; Post-CP15 cache/barrier sentinel

    ;; 3) ARM9 NDMA0 Fill Mode + NDMA1 Copy + IRQ9 Completion + On-CPU Checksum
    (check-eq 27 (lle-phys-read32 1 (+ a9-log #x00)) #x00001000) ; ARM9 woke on IRQ9 #12 (PXI_SYNC11)
    (check-eq 28 (lle-phys-read32 1 (+ a9-log #x04)) #x00000099) ; PXI_SYNC9 byte 0
    (check-eq 29 (lle-phys-read32 1 (+ a9-log #x08)) fcram-src)
    (check-eq 30 (lle-phys-read32 1 (+ a9-log #x0C)) fcram-fill)
    (check-eq 31 (lle-phys-read32 1 (+ a9-log #x10)) fcram-dst)
    (check-eq 32 (lle-phys-read32 1 (+ a9-log #x14)) #x00000001) ; NDMA0 IRQ9 #0 observed
    (check-eq 33 (lle-phys-read32 1 (+ a9-log #x18)) #x50006000) ; NDMA0_CNT enable cleared
    (check-eq 34 (lle-phys-read32 1 (+ a9-log #x1C)) #x00000002) ; NDMA1 IRQ9 #1 observed
    (check-eq 35 (lle-phys-read32 1 (+ a9-log #x20)) #x50000000) ; NDMA1_CNT enable cleared
    (check-eq 36 (lle-phys-read32 1 (+ a9-log #x24)) 0)          ; ARM9 32-word on-CPU verify diff == 0
    (check-eq 37 (lle-phys-read32 1 (+ a9-log #x28)) exp-csum)   ; ARM9 XOR checksum
    ;; Verify FCRAM fill/copy boundaries & guard words untouched
    (check-eq 38 (lle-phys-read32 0 (+ fcram-fill #x00)) fill-pat)
    (check-eq 39 (lle-phys-read32 0 (+ fcram-fill #x3C)) fill-pat)
    (check-eq 40 (lle-phys-read32 0 (+ fcram-fill #x40)) #xDEADBEEF)
    (check-eq 41 (lle-phys-read32 0 (+ fcram-dst  #x00)) #x99100000)
    (check-eq 42 (lle-phys-read32 0 (+ fcram-dst  #x3C)) #xA83D4B69)
    (check-eq 43 (lle-phys-read32 0 (+ fcram-dst  #x40)) #xDEADBEEF)

    ;; 4) ARM9 -> ARM11 PXI Completion & On-CPU Verification
    (check-eq 44 (lle-phys-read32 0 (+ shared #x50)) #x00000050) ; GIC SPI #x50 (PXI_SYNC9)
    (check-eq 45 (lle-phys-read32 0 (+ shared #x54)) #x00000099) ; PXI_SYNC11 byte 0
    (check-eq 46 (lle-phys-read32 0 (+ shared #x58)) exp-csum)   ; PXI checksum received
    (check-eq 47 (lle-phys-read32 0 (+ shared #x5C)) #x9900ACE9) ; PXI ACK token received
    (check-eq 48 (lle-phys-read32 0 (+ shared #x60)) 0)          ; ARM11 on-CPU verify diff == 0

    ;; 5) Clean final state: zero faults, zero IRQ lines, IRQ9_IF == 0, GICC_IAR == 1023, zero unmapped
    (check-eq 49 *lle-fault* 0)
    (check-eq 50 (arm-irq-line *arm11-0*) 0)
    (check-eq 51 (arm-irq-line *arm9*) 0)
    (check-eq 52 (lle-phys-read32 1 #x10001004) 0)                ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 53 (lle-phys-read32 0 #x17E0010C) 1023)             ; GICC_IAR == 1023
    (check-eq 54 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-vfp64-cache-arm9-ndma-pxi-batch99)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm11_vfp64_cache_arm9_ndma_pxi_batch99 failed"))
  (say 0 "ctr_lle_live_arm11_vfp64_cache_arm9_ndma_pxi_batch99: PASS")
  nil)

(main)
