;;;; live_6proc_centennial_grand_milestone_batch100.lisp - 3DS (CTR) LLE Batch 100:
;;;;   Centennial Grand Milestone — Unified Live 6-Processor New3DS LLE Integration
;;;;   combining Batches 96-99 across all 6 processors (*arm11-0*..*arm11-3*, *arm9*, *dsp*):
;;;;   1) Quad-Core ARM11 MPCore (*arm11-0*..*arm11-3*) GIC Priority/PMR + SGI Filters + Watchdog PPI #x1E:
;;;;      - Core 0 verifies GIC priority/PMR gating (SGI #3 prio #x20 passes PMR=#x40; SGI #4 prio #x80
;;;;        waits until PMR=#xFF), broadcasts SGI #5 (Filter 1 -> Cores 1..3), Core 3 targets SGI #6
;;;;        (Filter 0 -> Core 1 only), and Core 0 triggers MPCore Watchdog Timer one-shot IRQ (PPI #x1E).
;;;;   2) ARM11 Core 0 VMSA MMU + ARMv6K + Atomics + VFPv2 F64 + CP15 Barriers:
;;;;      - L2 4 KiB Domain 1 DABT recovery (DACR upgrade + TLBIALL + SUBS PC, LR, #8).
;;;;      - ARMv6K QADD / SADD16 / SSAT with CPSR.Q & CPSR.GE verification.
;;;;      - SWP + LDREX/STREX (success) + LDREX/CLREX/STREX (fail).
;;;;      - VFPv2 F64 VADD.F64 / VMUL.F64 / VSQRT.F64 / VCVT.S32.F64.
;;;;      - CP15 DSB / ISB / ICIALLU barriers.
;;;;   3) Live CEVA XpertTeak DSP APBP + Shared WRAM Compute (SPI #x4A):
;;;;      - Core 0 dispatches a 24-instruction Teak DSP program over APBP + Shared WRAM, wakes on
;;;;        GIC SPI #x4A, and verifies exact DSP_PREP0..2 & Shared WRAM outputs.
;;;;   4) Live ARM9 AES-128-CBC + SHA-256 + NDMA Fill/Copy + Bidirectional PXI:
;;;;      - Core 0 sends FCRAM work addresses over PXI11->9 + PXI_SYNC11 (IRQ9 #12).
;;;;      - ARM9 executes NIST SP 800-38A F.2.1 AES-128-CBC 2-block encrypt/decrypt, SHA-256 over a
;;;;        64-byte FCRAM block, and NDMA0 Fill + NDMA1 Copy, returning SHA-256 H0 + NDMA checksum +
;;;;        ACK (#x1000ACE9) over PXI9->11 + PXI_SYNC9 (SPI #x50).
;;;;   - Clean final state: all 5 ARM CPUs parked & unhalted, *lle-fault* == 0, arm-irq-line == 0 on all
;;;;     5 ARM CPUs, IRQ9_IF == 0, GICC_IAR == 1023 on all 4 ARM11 cores, ceva-stop == 1, *lle-unmapped* == u0.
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

;;; Live CEVA XpertTeak DSP program (24 instructions, 92 bytes = 46 halfwords):
;;;   REP0 / DMEM[#x0020] = DMEM[#x0010] + DMEM[#x0011] + CMD1 = #x1234 + #x0456 + #x0200 = #x188A
;;;   REP1 / DMEM[#x0021] = (DMEM[#x0010] - DMEM[#x0011]) ^ DMEM[#x0012] = (#x1234 - #x0456) ^ #x00A5 = #x0D7B
;;;   REP2 / DMEM[#x0022] = (CMD0 ^ CMD2) + #x20 = (#x9601 ^ #x005A) + #x20 = #x967B
(declaim (type (simple-array u8 (92)) *dsp-b100-prog*))
(defparameter *dsp-b100-prog*
  (make-array 92 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #x0010 a0)     ; a0 = DMEM[#x0010] (#x1234)
                          (alu 3 #x0011 a0)     ; a0 += DMEM[#x0011] (#x0456) -> #x168A
                          (alu 3 #xF011 a0)     ; a0 += CMD1 (#x0200) -> #x188A
                          (mov_2 a0l #x0020)    ; DMEM[#x0020] (#x1FF40040) = #x188A
                          (mov_2 a0l #xF001)    ; stage REP0 = #x188A
                          (mov_5 #x0010 a0)     ; a0 = DMEM[#x0010] (#x1234)
                          (alu_1 1 #x0011 a0)   ; a0 -= DMEM[#x0011] (#x0456) -> #x0DDE
                          (alu 2 #x0012 a0)     ; a0 ^= DMEM[#x0012] (#x00A5) -> #x0D7B
                          (mov_2 a0l #x0021)    ; DMEM[#x0021] (#x1FF40042) = #x0D7B
                          (mov_2 a0l #xF002)    ; stage REP1 = #x0D7B
                          (mov_5 #xF010 a0)     ; a0 = sext16(CMD0 = #x9601)
                          (alu 2 #xF012 a0)     ; a0 ^= CMD2 (#x005A) -> low16 #x965B
                          (add_imm8_a0 #x20)    ; a0 += #x20 -> low16 #x967B
                          (mov_2 a0l #x0022)    ; DMEM[#x0022] (#x1FF40044) = #x967B
                          (mov_2 a0l #xF003)    ; stage REP2 = #x967B
                          (mov_5 #xF013 a0)     ; read mirrored DSP_PSEM (#x0007)
                          (mov_2 a0l #xF006)    ; ack all observed PSEM bits
                          (mov_10 #x003F a0l)   ; ctl: bits 2:0=post REP0..2 | bits 5:3=consume CMD0..2
                          (mov_2 a0l #xF004)
                          (mov_10 #x0004 a0l)   ; raise DSP_SEM bit 2
                          (mov_2 a0l #xF005)
                          (mov_10 #x5A5B a0l)   ; ring selective APBP doorbell #x5A5B -> GIC SPI #x4A
                          (mov_2 a0l #xF000)
                          (trap))
                        0)))

;;; ---- A32 / ARMv6K / VFPv2 Emitters ---------------------------------------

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

(defun emit-and (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1C000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1D000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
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

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-msr-cpsr-f-zero ()
  (emit-w #xE328F000)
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

(defun emit-qadd (rd rm rn)
  (declare (type u32 rd rm rn))
  (emit-w (logior #xE1000050 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-sadd16 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE6100F10 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ssat (rd sat-imm rn sh imm5)
  (declare (type u32 rd sat-imm rn sh imm5))
  (emit-w (logior #xE6A00010
                  (ash (logand sat-imm #x1F) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand imm5 #x1F) 7)
                  (ash (logand sh 1) 6)
                  (logand rn #xF)))
  nil)

(defun emit-swp (rt rt2 rn)
  (declare (type u32 rt rt2 rn))
  (emit-w (logior #xE1000090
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

(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12)))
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

(defun emit-vmul-f64 (dd dn dm)
  (declare (type u32 dd dn dm))
  (emit-w (logior #xEE200B00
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

(defun emit-vcvt-s32-f64 (sd dm)
  (declare (type u32 sd dm))
  (emit-w (logior #xEEBD0BC0
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-wfi ()
  ;; MCR p15, 0, r0, c7, c0, 4 (works on both ARM11 MPCore and ARM946E-S)
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  ;; B .
  (emit-w #xEAFFFFFE)
  nil)

;;; ---- Main Batch 100 Centennial Grand Milestone Test ----------------------

(defun test-live-6proc-centennial-grand-milestone-batch100 ()
  (lle-reset)
  (let ((u0              *lle-unmapped*)
        (insnsdsp-0      *lle-dsp-insns*)
        (shared          #x1FF82000)
        (swp-pa          #x1FF82400)
        (ttbr0           #x20000000)
        (l2-vec          #x20004000)
        (l2-dom1         #x20005000)
        (fcram-crypto    #x2000A000)
        (fcram-ndma-src  #x2000B000)
        (fcram-ndma-fill #x2000B100)
        (fcram-ndma-dst  #x2000B200)
        (page-a-pa       #x20100000)
        (page-a-va       #xD1000000)
        (a9-log          #x08001000)
        (fill-pat        #x100F115A)
        (exp-h0          #xB70E3896)
        (exp-csum        #x101F516A)
        (c0-park         0)
        (c1-park         0)
        (c2-park         0)
        (c3-park         0)
        (a9-park         0))
    (declare (type u64 u0 insnsdsp-0)
             (type u32 shared swp-pa ttbr0 l2-vec l2-dom1 fcram-crypto
                   fcram-ndma-src fcram-ndma-fill fcram-ndma-dst
                   page-a-pa page-a-va a9-log fill-pat exp-h0 exp-csum
                   c0-park c1-park c2-park c3-park a9-park))

    ;; 1) Zero page tables, Page A, shared logs, scratchpad, and ARM9 log
    (lle-zero-range ttbr0 #x8000)
    (lle-zero-range page-a-pa #x1000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ shared (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 0 (+ swp-pa (* i 4)) 0))
    (dotimes (i 32)
      (lle-phys-write32 1 (+ a9-log (* i 4)) 0))
    (lle-phys-write32 0 (+ page-a-pa #x40) #x100AA101)

    ;; 2) Stage 64-byte SHA-256 input message in FCRAM (#x2000A000..#x2000A03F):
    ;;    "CTR-LLE-BATCH100-CENTENNIAL-6PROC-N3DS-GRAND-MILESTONE-VERIFY-00"
    (lle-phys-write32 0 (+ fcram-crypto #x00) #x2D525443)
    (lle-phys-write32 0 (+ fcram-crypto #x04) #x2D454C4C)
    (lle-phys-write32 0 (+ fcram-crypto #x08) #x43544142)
    (lle-phys-write32 0 (+ fcram-crypto #x0C) #x30303148)
    (lle-phys-write32 0 (+ fcram-crypto #x10) #x4E45432D)
    (lle-phys-write32 0 (+ fcram-crypto #x14) #x4E4E4554)
    (lle-phys-write32 0 (+ fcram-crypto #x18) #x2D4C4149)
    (lle-phys-write32 0 (+ fcram-crypto #x1C) #x4F525036)
    (lle-phys-write32 0 (+ fcram-crypto #x20) #x334E2D43)
    (lle-phys-write32 0 (+ fcram-crypto #x24) #x472D5344)
    (lle-phys-write32 0 (+ fcram-crypto #x28) #x444E4152)
    (lle-phys-write32 0 (+ fcram-crypto #x2C) #x4C494D2D)
    (lle-phys-write32 0 (+ fcram-crypto #x30) #x4F545345)
    (lle-phys-write32 0 (+ fcram-crypto #x34) #x562D454E)
    (lle-phys-write32 0 (+ fcram-crypto #x38) #x46495245)
    (lle-phys-write32 0 (+ fcram-crypto #x3C) #x30302D59)

    ;; 3) Stage 16 NDMA source words (64 bytes) & guard sentinels in FCRAM
    (dotimes (i 16)
      (lle-phys-write32 0 (+ fcram-ndma-src (* i 4)) (wrap 32 (+ #xA0100000 (* i #x01030507)))))
    (lle-phys-write32 0 (+ fcram-ndma-fill #x40) #xDEADBEEF)
    (lle-phys-write32 0 (+ fcram-ndma-dst  #x40) #xDEADBEEF)

    ;; 4) Build ARM11 Core 0 VMSA L1 + L2 4 KiB Small Page Tables:
    ;;    - AXI WRAM + Shared WRAM (#x1FF): Dom 0, AP=3 (#x1FF00C02)
    ;;    - FCRAM (#x200..#x201), DSP/CFG/PXI (#x101), MPCore GIC/WDOG (#x17E): Dom 0, AP=1
    ;;    - #xFFF -> L2 l2-vec  (Dom 0) -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (HIVECS)
    ;;    - #xD10 -> L2 l2-dom1 (Dom 1) -> entry 0:    VA #xD1000000 -> PA #x20100000 (Domain 1 fault)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x201 2)) #x20100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #xD10 2)) (logior l2-dom1 (ash 1 5) 1))
    (lle-phys-write32 0 (+ l2-vec  (ash #xF0 2)) (logior #x1FFF4000 #x12))
    (lle-phys-write32 0 (+ l2-dom1 (ash 0    2)) (logior page-a-pa #x32))

    ;; 5) Assemble ARM11 High Vector Table DABT Handler at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* #x1FFF4300)
    (setq *emit-pc* #x1FFF4010) (emit-b #x1FFF4040) ; DABT -> #xFFFF0040
    (setq *emit-pc* #x1FFF4040)
    (emit-w #xE92D003F)              ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 0)           ; r0 = DFSR
    (emit-mrc-p15 1 6 0 0)           ; r1 = DFAR
    (emit-lit 3 shared)
    (emit-ldr 4 3 #x48)
    (emit-add-imm 4 4 1)
    (emit-str 4 3 #x48)              ; [shared+0x48] = dabt_count (1)
    (emit-str 0 3 #x4C)              ; [shared+0x4C] = DFSR (#x0000001B)
    (emit-str 1 3 #x50)              ; [shared+0x50] = DFAR (#xD1000040)
    (emit-mov 5 #x05)                ; Dom0=Client(01), Dom1=Client(01)
    (emit-mcr-p15 5 3 0 0)           ; DACR = #x00000005
    (emit-mov 5 0)
    (emit-mcr-p15 5 8 7 0)           ; TLBIALL
    (emit-w #xE8BD003F)              ; LDMFD sp!, {r0-r5}
    (emit-w #xE25EF008)              ; SUBS pc, lr, #8 (retry faulting LDR)

    ;; 6) Map Shared WRAM Data slot 0 -> ARM11 (#x1FF40000) & load 24-insn CEVA DSP program
    (lle-write8 0 #x10140008 #x81)
    (dotimes (i 16)
      (lle-phys-write32 0 (+ #x1FF40020 (* i 4)) 0))
    (lle-write16 0 #x10103008 #x4003) ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)      ; DSP_PADR = 0
    (dotimes (i 46)
      (let ((w (logior (aref *dsp-b100-prog* (* i 2))
                       (ash (aref *dsp-b100-prog* (+ (* i 2) 1)) 8))))
        (declare (type u32 w))
        (lle-write16 0 #x10103000 w)))

    ;; 7) Enable GIC interrupts across all 4 ARM11 MPCore CPUs:
    ;;    Core 0: SGIs 3, 4, 5, 6 + PPI #x1E (Watchdog) + SPI #x4A (DSP APBP) + SPI #x50 (PXI_SYNC9)
    ;;    Cores 1..3: SGIs 5, 6
    (gic-enable-core-id 3 0)
    (gic-enable-core-id 4 0)
    (gic-enable-core-id 5 0)
    (gic-enable-core-id 6 0)
    (gic-enable-core-id 30 0)
    (gic-enable-core-id #x4A 0)
    (gic-enable-core-id #x50 0)
    (dotimes (c 3)
      (gic-enable-core-id 5 (+ c 1))
      (gic-enable-core-id 6 (+ c 1)))

    ;; ---- Assemble ARM11 Core 0 (#x1FF80000, literal pool #x1FF80800) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80800)
    (emit-lit 8  shared)             ; r8  = #x1FF82000 (shared AXI WRAM log)
    (emit-lit 9  #x17E01400)         ; r9  = GICD_IPRIORITYR base
    (emit-lit 10 #x17E00100)         ; r10 = GICC base
    (emit-lit 11 #x17E01F00)         ; r11 = GICD_SGIR

    ;; === Phase 1: Quad-Core GIC Priority/PMR + SGI Filters + Watchdog PPI #x1E ===
    (emit-mrc-p15 1 0 0 5)           ; MPIDR == 0
    (emit-str 1 8 #x00)
    (emit-mov 0 #x20) (emit-strb 0 9 3) ; GICD_IPRIORITYR[3] = #x20 (high)
    (emit-mov 0 #x80) (emit-strb 0 9 4) ; GICD_IPRIORITYR[4] = #x80 (low)
    (emit-mov 0 #x40) (emit-str 0 10 #x04) ; GICC_PMR = #x40
    (emit-lit 0 #x02000004) (emit-str 0 11 0) ; SGI #4 self (masked by PMR=#x40)
    (emit-lit 0 #x02000003) (emit-str 0 11 0) ; SGI #3 self (passes PMR=#x40)
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #x04) (emit-str 3 10 #x10) ; IAR=#x03, EOIR
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #x08) ; IAR=1023 (SGI #4 still masked)
    (emit-mov 0 #xFF) (emit-str 0 10 #x04)   ; raise GICC_PMR = #xFF (#xF8)
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #x0C) (emit-str 3 10 #x10) ; IAR=#x04, EOIR

    ;; Broadcast SGI #5 (Filter 1 -> Cores 1..3), wait for Core 1 & Core 2 completion
    (emit-lit 0 #x01000005) (emit-str 0 11 0)
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #x10) ; Core 0 IAR == 1023
    (let ((w1 *emit-pc*))
      (declare (type u32 w1))
      (emit-ldr 0 8 #x28)
      (emit-cmp-imm 0 1)
      (emit-bne w1))
    (let ((w2 *emit-pc*))
      (declare (type u32 w2))
      (emit-ldr 0 8 #x38)
      (emit-cmp-imm 0 1)
      (emit-bne w2))
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #x3C) ; Core 0 IAR == 1023 (no SGI #6)

    ;; MPCore Watchdog Timer one-shot IRQ (PPI #x1E)
    (emit-lit 4 #x17E00620)
    (emit-lit 1 #x00000100) (emit-str 1 4 #x00) ; WDOG_LOAD = #x100
    (emit-mov 1 5)          (emit-str 1 4 #x08) ; WDOG_CTL = 5 (one-shot + IRQ)
    (emit-wfi)                                  ; wake on PPI #x1E
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #x40)    ; GICC_IAR == #x1E
    (emit-ldr 2 4 #x0C)  (emit-str 2 8 #x44)    ; WDOG_ISR == 1
    (emit-mov 1 1)       (emit-str 1 4 #x0C)    ; clear WDOG_ISR
    (emit-mov 1 0)       (emit-str 1 4 #x08)    ; disable WDOG_CTL
    (emit-str 3 10 #x10)                        ; GICC_EOIR = #x1E

    ;; === Phase 2: VMSA MMU + ARMv6K + Atomics + VFPv2 F64 + CP15 Barriers ===
    ;; 2.1) Enable VMSA MMU + L2 4 KiB Domain 1 DABT recovery
    (emit-mov 0 0) (emit-mcr-p15 0 2 0 2)       ; TTBCR = 0
    (emit-lit 0 ttbr0) (emit-mcr-p15 0 2 0 0)   ; TTBR0 = #x20000000
    (emit-mov 0 #x01) (emit-mcr-p15 0 3 0 0)    ; DACR = #x01 (Dom0=Client, Dom1=NoAccess)
    (emit-mov 0 0) (emit-mcr-p15 0 8 7 0)       ; TLBIALL
    (emit-lit 0 #x00052079) (emit-mcr-p15 0 1 0 0) ; SCTLR: M=1, V=1 (HIVECS)
    (emit-lit 4 (+ page-a-va #x40))
    (emit-ldr 0 4 0)                            ; faults -> DABT upgrades DACR + TLBIALL + retries -> #x100AA101
    (emit-str 0 8 #x54)

    ;; 2.2) ARMv6K QADD / SADD16 / SSAT
    (emit-lit 9 #x08000000)                     ; r9 = CPSR.Q mask
    (emit-msr-cpsr-f-zero)
    (emit-lit 0 #x60000000) (emit-lit 1 #x50000000)
    (emit-qadd 2 0 1) (emit-str 2 8 #x58)       ; #x7FFFFFFF
    (emit-mrs-cpsr 3) (emit-and 3 3 9) (emit-str 3 8 #x5C) ; CPSR.Q = #x08000000
    (emit-lit 0 #xFF001234) (emit-lit 1 #x00802345)
    (emit-sadd16 2 0 1) (emit-str 2 8 #x60)     ; #xFF803579
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 8 #x64)                         ; CPSR.GE = #x3
    (emit-msr-cpsr-f-zero)
    (emit-lit 0 #x00005000) (emit-ssat 2 11 0 1 2) ; SSAT #12 ASR #2 -> #x7FF, Q=1
    (emit-str 2 8 #x68)
    (emit-mrs-cpsr 3) (emit-and 3 3 9) (emit-str 3 8 #x6C)

    ;; 2.3) Atomics: SWP + LDREX/STREX (success) + LDREX/CLREX/STREX (fail)
    (emit-lit 4 swp-pa)
    (emit-lit 0 #x11223344) (emit-str 0 4 0)
    (emit-lit 2 #xAABBCCDD) (emit-swp 1 2 4)
    (emit-str 1 8 #x70)                         ; old = #x11223344
    (emit-ldr 0 4 0) (emit-str 0 8 #x74)        ; new = #xAABBCCDD
    (emit-lit 4 (+ swp-pa 4))
    (emit-lit 0 #x55667788) (emit-str 0 4 0)
    (emit-ldrex 1 4) (emit-lit 2 #x99AABBCC) (emit-strex 3 2 4)
    (emit-str 3 8 #x78)                         ; status = 0 (success)
    (emit-ldrex 1 4) (emit-clrex) (emit-lit 2 #xDEADDEAD) (emit-strex 3 2 4)
    (emit-str 3 8 #x7C)                         ; status = 1 (failed after CLREX)
    (emit-ldr 0 4 0) (emit-str 0 8 #x80)        ; intact = #x99AABBCC

    ;; 2.4) VFPv2 F64: VADD.F64 / VMUL.F64 / VSQRT.F64 / VCVT.S32.F64
    (emit-lit 0 #x00F00000) (emit-mcr-p15 0 1 0 2) ; CPACR
    (emit-lit 0 #x40000000) (emit-vmsr-fpexc 0)    ; FPEXC.EN = 1
    (emit-mov 0 0)
    (emit-lit 1 #x40290000) (emit-vmov-d-from-rr 0 0 1) ; d0 = 12.5
    (emit-lit 1 #x400E0000) (emit-vmov-d-from-rr 1 0 1) ; d1 = 3.75
    (emit-vadd-f64 2 0 1) (emit-vmov-rr-from-d 2 3 2)   ; 16.25
    (emit-str 2 8 #x84) (emit-str 3 8 #x88)
    (emit-vmul-f64 4 0 1) (emit-vmov-rr-from-d 2 3 4)   ; 46.875
    (emit-str 2 8 #x8C) (emit-str 3 8 #x90)
    (emit-lit 1 #x40000000) (emit-vmov-d-from-rr 7 0 1) ; 2.0
    (emit-vsqrt-f64 7 7) (emit-vmov-rr-from-d 2 3 7)    ; sqrt(2.0)
    (emit-str 2 8 #x94) (emit-str 3 8 #x98)
    (emit-lit 1 #xC0456000) (emit-vmov-d-from-rr 5 0 1) ; -42.75
    (emit-vcvt-s32-f64 18 5) (emit-vmov-r-from-s 2 18)  ; -42 (#xFFFFFFD6)
    (emit-str 2 8 #x9C)

    ;; 2.5) CP15 Barriers: DSB / ISB / ICIALLU
    (emit-mov 0 0)
    (emit-mcr-p15 0 7 10 4)                     ; DSB
    (emit-mcr-p15 0 7 5 4)                      ; ISB
    (emit-mcr-p15 0 7 5 0)                      ; ICIALLU
    (emit-lit 2 #x100CAC3E) (emit-str 2 8 #xA0)

    ;; === Phase 3: Live CEVA XpertTeak DSP APBP + Shared WRAM Compute (SPI #x4A) ===
    (emit-lit 5 #x1FF40000)
    (emit-lit 1 #x00001234) (emit-strh 1 5 #x20)
    (emit-lit 1 #x00000456) (emit-strh 1 5 #x22)
    (emit-lit 1 #x000000A5) (emit-strh 1 5 #x24)
    (emit-lit 4 #x10103000)
    (emit-lit 1 #x00009601) (emit-strh 1 4 #x20) ; DSP_PCOM0
    (emit-lit 1 #x00000200) (emit-strh 1 4 #x28) ; DSP_PCOM1
    (emit-lit 1 #x0000005A) (emit-strh 1 4 #x30) ; DSP_PCOM2
    (emit-mov 1 #x07)       (emit-strh 1 4 #x10) ; DSP_PSEM
    (emit-lit 1 #x0000FFFB) (emit-strh 1 4 #x14) ; DSP_PMASK
    (emit-lit 1 #x00000E02) (emit-strh 1 4 #x08) ; DSP_PCFG release reset
    (emit-wfi)                                   ; wake on GIC SPI #x4A
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #xA4)     ; GICC_IAR == #x4A
    (emit-ldrh 2 4 #x0C) (emit-str 2 8 #xA8)     ; DSP_PSTS == #x1D24
    (emit-ldrh 2 4 #x24) (emit-str 2 8 #xAC)     ; DSP_PREP0 == #x188A
    (emit-ldrh 2 4 #x2C) (emit-str 2 8 #xB0)     ; DSP_PREP1 == #x0D7B
    (emit-ldrh 2 4 #x34) (emit-str 2 8 #xB4)     ; DSP_PREP2 == #x967B
    (emit-mov 1 #x04)    (emit-strh 1 4 #x18)    ; DSP_PCLEAR bit 2
    (emit-str 3 10 #x10)                         ; GICC_EOIR = #x4A
    (emit-ldrh 2 5 #x40) (emit-str 2 8 #xB8)     ; Shared WRAM #x188A
    (emit-ldrh 2 5 #x42) (emit-str 2 8 #xBC)     ; Shared WRAM #x0D7B
    (emit-ldrh 2 5 #x44) (emit-str 2 8 #xC0)     ; Shared WRAM #x967B

    ;; === Phase 4: ARM11 <-> ARM9 Bidirectional PXI (AES-CBC + SHA-256 + NDMA) ===
    (emit-lit 4 #x10163000)                      ; PXI11 base
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)  ; PXI_CNT11 FIFO enable
    (emit-lit 0 fcram-crypto)    (emit-str 0 4 #x08)
    (emit-lit 0 fcram-ndma-src)  (emit-str 0 4 #x08)
    (emit-lit 0 fcram-ndma-fill) (emit-str 0 4 #x08)
    (emit-lit 0 fcram-ndma-dst)  (emit-str 0 4 #x08)
    (emit-lit 0 #xA0006400) (emit-str 0 4 #x00)  ; PXI_SYNC11 -> IRQ9 #12, sync byte #x64
    (emit-wfi)                                   ; wake on ARM9 PXI_SYNC9 -> GIC SPI #x50

    (emit-ldr 3 10 #x0C) (emit-str 3 10 #x10) (emit-str 3 8 #xC4) ; GICC_IAR == #x50
    (emit-ldrb 0 4 #x00) (emit-str 0 8 #xC8)     ; PXI_SYNC11 byte 0 == #x64
    (emit-ldr 5 4 #x0C)  (emit-str 5 8 #xCC)     ; SHA-256 H0
    (emit-ldr 6 4 #x0C)  (emit-str 6 8 #xD0)     ; NDMA checksum
    (emit-ldr 7 4 #x0C)  (emit-str 7 8 #xD4)     ; ACK (#x1000ACE9)

    ;; On-CPU verification: PXI H0 == FCRAM H0 == exp-h0, PXI csum == exp-csum, ACK == #x1000ACE9
    (emit-lit 4 fcram-crypto)
    (emit-ldr 1 4 #x80)
    (emit-eor 2 1 5)
    (emit-lit 0 exp-h0)      (emit-eor 1 1 0) (emit-orr 2 2 1)
    (emit-lit 0 exp-csum)    (emit-eor 1 6 0) (emit-orr 2 2 1)
    (emit-lit 0 #x1000ACE9)  (emit-eor 1 7 0) (emit-orr 2 2 1)
    (emit-str 2 8 #xD8)                          ; 0 on exact match
    (setq c0-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM11 Core 1 (#x1FF81000, literal pool #x1FF81100) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF81000 *emit-lit* #x1FF81100)
    (emit-wfi)
    (emit-lit 8  shared)
    (emit-lit 10 #x17E00100)
    (emit-ldr 3 10 #x0C) (emit-str 3 10 #x10) (emit-str 3 8 #x14) ; SGI #5
    (emit-mov 0 1) (emit-str 0 8 #x20)           ; Core 1 ready for SGI #6
    (emit-lit 7 1023)
    (let ((wait-sgi6 *emit-pc*))
      (declare (type u32 wait-sgi6))
      (emit-ldr 3 10 #x0C)
      (emit-cmp-reg 3 7)
      (emit-beq wait-sgi6))
    (emit-str 3 10 #x10) (emit-str 3 8 #x24)     ; SGI #6 from CPU 3 (#x00000C06)
    (emit-mov 0 1) (emit-str 0 8 #x28)           ; Core 1 done
    (setq c1-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM11 Core 2 (#x1FF81200, literal pool #x1FF81300) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF81200 *emit-lit* #x1FF81300)
    (emit-wfi)
    (emit-lit 8  shared)
    (emit-lit 10 #x17E00100)
    (emit-ldr 3 10 #x0C) (emit-str 3 10 #x10) (emit-str 3 8 #x18) ; SGI #5
    (let ((wait-c3 *emit-pc*))
      (declare (type u32 wait-c3))
      (emit-ldr 0 8 #x30)
      (emit-cmp-imm 0 1)
      (emit-bne wait-c3))
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #x34)     ; Core 2 IAR == 1023 (no SGI #6)
    (emit-mov 0 1) (emit-str 0 8 #x38)           ; Core 2 done
    (setq c2-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM11 Core 3 (#x1FF81400, literal pool #x1FF81500) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF81400 *emit-lit* #x1FF81500)
    (emit-wfi)
    (emit-lit 8  shared)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 #x17E01F00)
    (emit-ldr 3 10 #x0C) (emit-str 3 10 #x10) (emit-str 3 8 #x1C) ; SGI #5
    (let ((wait-c1 *emit-pc*))
      (declare (type u32 wait-c1))
      (emit-ldr 0 8 #x20)
      (emit-cmp-imm 0 1)
      (emit-bne wait-c1))
    (emit-lit 0 #x00020006) (emit-str 0 11 0)    ; Filter=0, TargetList=0x02 (Core 1), SGI #6
    (emit-ldr 3 10 #x0C) (emit-str 3 8 #x2C)     ; Core 3 IAR == 1023
    (emit-mov 0 1) (emit-str 0 8 #x30)           ; Core 3 fired SGI #6
    (setq c3-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM946E-S Program (#x08000000, literal pool #x08000600) ----
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000600)
    (emit-lit 0  #x10008000)                     ; r0  = PXI9 base
    (emit-lit 10 #x10001000)                     ; r10 = IRQ9 base
    (emit-lit 11 a9-log)                         ; r11 = a9-log (#x08001000)

    ;; 1) Enable IRQ9 bits 0 (NDMA0), 1 (NDMA1), 12 (PXI_SYNC11) + PXI9, then WFI
    (emit-lit 1 #x00001003) (emit-str 1 10 #x00)
    (emit-lit 1 #x00008000) (emit-str 1 0 #x04)
    (emit-lit 1 #x80000000) (emit-str 1 0 #x00)
    (emit-wfi)

    ;; 2) Woke on IRQ9 #12: ack IF bit 12, read PXI_SYNC9 & pop 4 FCRAM addresses
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x00) (emit-str 3 10 #x04)
    (emit-ldrb 2 0 #x00) (emit-str 2 11 #x04)
    (emit-ldr 9 0 #x0C)  (emit-str 9 11 #x08)    ; r9 = fcram-crypto
    (emit-ldr 5 0 #x0C)  (emit-str 5 11 #x0C)    ; fcram-ndma-src
    (emit-ldr 6 0 #x0C)  (emit-str 6 11 #x10)    ; fcram-ndma-fill
    (emit-ldr 7 0 #x0C)  (emit-str 7 11 #x14)    ; fcram-ndma-dst

    ;; 3) AES-128-CBC 2-Block Encrypt (NIST SP 800-38A F.2.1)
    (emit-lit 4 #x10009000)
    (emit-mov 2 #x92) (emit-strb 2 4 #x011)      ; AES_KEYCNT = slot #x12 | flush
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100)
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100)
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100)
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100)
    (emit-mov 2 #x12) (emit-strb 2 4 #x010)      ; AES_KEYSEL = slot #x12
    (emit-lit 2 #x00010203) (emit-str 2 4 #x020)
    (emit-lit 2 #x04050607) (emit-str 2 4 #x024)
    (emit-lit 2 #x08090A0B) (emit-str 2 4 #x028)
    (emit-lit 2 #x0C0D0E0F) (emit-str 2 4 #x02C)
    (emit-lit 2 #x00020000) (emit-str 2 4 #x004) ; 2 blocks
    (emit-lit 2 #xE8C00C00) (emit-str 2 4 #x000) ; CBC-ENC
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 4 #x008)
    (emit-lit 2 #x2E409F96) (emit-str 2 4 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 4 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 4 #x008)
    (emit-lit 2 #xAE2D8A57) (emit-str 2 4 #x008)
    (emit-lit 2 #x1E03AC9C) (emit-str 2 4 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 4 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 4 #x008)
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x18) (emit-str 3 10 #x04) ; IRQ9 #15
    (emit-ldr 2 4 #x020) (emit-str 2 11 #x1C)    ; chained IV AES_CTR[0] == C2[0]
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)
      (emit-str 2 9 (+ #x40 (* i 4))))

    ;; 4) AES-128-CBC 2-Block Decrypt -> Verify Plaintext Recovery
    (emit-lit 2 #x00010203) (emit-str 2 4 #x020)
    (emit-lit 2 #x04050607) (emit-str 2 4 #x024)
    (emit-lit 2 #x08090A0B) (emit-str 2 4 #x028)
    (emit-lit 2 #x0C0D0E0F) (emit-str 2 4 #x02C)
    (emit-lit 2 #x00020000) (emit-str 2 4 #x004)
    (emit-lit 2 #xE0C00C00) (emit-str 2 4 #x000) ; CBC-DEC
    (dotimes (i 8)
      (emit-ldr 2 9 (+ #x40 (* i 4)))
      (emit-str 2 4 #x008))
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x20) (emit-str 3 10 #x04) ; IRQ9 #15
    (emit-mov 8 0)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x60) (emit-lit 3 #x6BC1BEE2) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x64) (emit-lit 3 #x2E409F96) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x68) (emit-lit 3 #xE93D7E11) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x6C) (emit-lit 3 #x7393172A) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x70) (emit-lit 3 #xAE2D8A57) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x74) (emit-lit 3 #x1E03AC9C) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x78) (emit-lit 3 #x9EB76FAC) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x7C) (emit-lit 3 #x45AF8E51) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-str 8 11 #x24)                         ; 0 on exact plaintext recovery

    ;; 5) SHA-256 (#x1000A000, mode 0) over 64-byte FCRAM message (+0x00..+0x3F)
    (emit-lit 5 #x1000A000)
    (emit-mov 1 #x0D) (emit-str 1 5 #x000)       ; INIT | IRQ_EN | OUT_BE | SHA-256
    (dotimes (i 16)
      (emit-ldr 2 9 (* i 4))
      (emit-str 2 5 #x080))
    (emit-mov 1 #x0E) (emit-str 1 5 #x000)       ; FINAL -> IRQ9 #21
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x28) (emit-str 3 10 #x04) ; IRQ9 #21
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (when (= i 0)
        (emit-str 2 11 #x2C))                    ; save H0 in a9-log[0x2C]
      (emit-str 2 9 (+ #x80 (* i 4))))

    ;; 6) NDMA0 Fill Mode + NDMA1 Copy Mode + On-CPU Checksum
    (emit-ldr 5 11 #x0C)                         ; r5 = fcram-ndma-src
    (emit-ldr 6 11 #x10)                         ; r6 = fcram-ndma-fill
    (emit-ldr 7 11 #x14)                         ; r7 = fcram-ndma-dst
    (emit-lit 4 #x10002000)                      ; NDMA base
    (emit-mov 1 1) (emit-str 1 4 #x00)           ; NDMA_GCNT = 1
    ;; NDMA0 Fill (16 words with fill-pat)
    (emit-str 6 4 #x08)                          ; NDMA0_DAD
    (emit-mov 1 16) (emit-str 1 4 #x0C) (emit-str 1 4 #x10)
    (emit-lit 1 fill-pat) (emit-str 1 4 #x18)    ; NDMA0_FDATA
    (emit-lit 1 #xD0006000) (emit-str 1 4 #x1C)  ; NDMA0_CNT -> IRQ9 #0
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x30) (emit-str 3 10 #x04)
    (emit-ldr 2 4 #x1C)  (emit-str 2 11 #x34)    ; #x50006000
    ;; NDMA1 Copy (16 words fcram-ndma-src -> fcram-ndma-dst)
    (emit-str 5 4 #x20) (emit-str 7 4 #x24)
    (emit-mov 1 16) (emit-str 1 4 #x28) (emit-str 1 4 #x2C)
    (emit-lit 1 #xD0000000) (emit-str 1 4 #x38)  ; NDMA1_CNT -> IRQ9 #1
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x38) (emit-str 3 10 #x04)
    (emit-ldr 2 4 #x38)  (emit-str 2 11 #x3C)    ; #x50000000
    ;; Verify all 16 words of fill & dst on-CPU and compute 32-bit XOR checksum
    (emit-mov 8 0)
    (emit-ldr 9 6 0)
    (emit-lit 12 fill-pat)
    (emit-mov 4 0)
    (let ((vloop *emit-pc*))
      (declare (type u32 vloop))
      (emit-ldr 1 6 0) (emit-eor 1 1 12) (emit-orr 8 8 1)
      (emit-ldr 2 5 0) (emit-ldr 3 7 0)  (emit-eor 9 9 3) (emit-eor 2 2 3) (emit-orr 8 8 2)
      (emit-add-imm 5 5 4) (emit-add-imm 6 6 4) (emit-add-imm 7 7 4)
      (emit-add-imm 4 4 1) (emit-cmp-imm 4 16) (emit-bne vloop))
    (emit-str 8 11 #x40)                         ; 0 on exact 32-word match
    (emit-str 9 11 #x44)                         ; NDMA XOR checksum (#x101F516A)

    ;; 7) Send SHA-256 H0 + NDMA checksum + ACK (#x1000ACE9) over PXI9->11 + PXI_SYNC9 (SPI #x50)
    (emit-ldr 2 11 #x2C) (emit-str 2 0 #x08)     ; word 0: SHA-256 H0
    (emit-str 9 0 #x08)                          ; word 1: NDMA checksum
    (emit-lit 1 #x1000ACE9) (emit-str 1 0 #x08)  ; word 2: ACK
    (emit-lit 1 #xA0006400) (emit-str 1 0 #x00)  ; PXI_SYNC9 -> SPI #x50, sync byte #x64
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Launch all 5 ARM CPUs live (DSP released dynamically by Core 0 in Phase 3) ----
    (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #x1FF81000 (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) #x1FF81200 (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) #x1FF81400 (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    #x08000000 (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    0)
    (arm-set-mode-r13 *arm11-0* +mode-svc+ #x1FFF2000)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ #x1FFF3000)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; Step live 6-processor execution (2 steps to verify WFI halt on Cores 1..3 + 1598 = 1600 total)
    (dotimes (i 2) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 0)
    (check-eq 2 (arm-halted *arm11-1*) 1)
    (check-eq 3 (arm-halted *arm11-2*) 1)
    (check-eq 4 (arm-halted *arm11-3*) 1)
    (dotimes (i 1598) (lle-step))

    ;; ---- Verification ----
    ;; 1) All 6 processors completed & parked cleanly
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
    (check-eq 15 (ceva-stop *dsp*)      1)
    (check-eq 16 (if (= (- *lle-dsp-insns* insnsdsp-0) 24) 1 0) 1)

    ;; 2) Phase 1: Quad-Core GIC Priority/PMR + SGI Filters + Watchdog PPI #x1E
    (check-eq 17 (lle-phys-read32 0 (+ shared #x00)) 0)
    (check-eq 18 (lle-phys-read32 0 (+ shared #x04)) #x00000003)
    (check-eq 19 (lle-phys-read32 0 (+ shared #x08)) 1023)
    (check-eq 20 (lle-phys-read32 0 (+ shared #x0C)) #x00000004)
    (check-eq 21 (lle-phys-read32 0 (+ shared #x10)) 1023)
    (check-eq 22 (lle-phys-read32 0 (+ shared #x14)) #x00000005)
    (check-eq 23 (lle-phys-read32 0 (+ shared #x18)) #x00000005)
    (check-eq 24 (lle-phys-read32 0 (+ shared #x1C)) #x00000005)
    (check-eq 25 (lle-phys-read32 0 (+ shared #x24)) #x00000C06)
    (check-eq 26 (lle-phys-read32 0 (+ shared #x2C)) 1023)
    (check-eq 27 (lle-phys-read32 0 (+ shared #x34)) 1023)
    (check-eq 28 (lle-phys-read32 0 (+ shared #x3C)) 1023)
    (check-eq 29 (lle-phys-read32 0 (+ shared #x40)) #x0000001E)
    (check-eq 30 (lle-phys-read32 0 (+ shared #x44)) 1)

    ;; 3) Phase 2: VMSA MMU + ARMv6K + Atomics + VFPv2 F64 + CP15 Barriers
    (check-eq 31 (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #x00000005)
    (check-eq 32 (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)
    (check-eq 33 (lle-phys-read32 0 (+ shared #x48)) 1)
    (check-eq 34 (lle-phys-read32 0 (+ shared #x4C)) #x0000001B)
    (check-eq 35 (lle-phys-read32 0 (+ shared #x50)) #xD1000040)
    (check-eq 36 (lle-phys-read32 0 (+ shared #x54)) #x100AA101)
    (check-eq 37 (lle-phys-read32 0 (+ shared #x58)) #x7FFFFFFF)
    (check-eq 38 (lle-phys-read32 0 (+ shared #x5C)) #x08000000)
    (check-eq 39 (lle-phys-read32 0 (+ shared #x60)) #xFF803579)
    (check-eq 40 (lle-phys-read32 0 (+ shared #x64)) #x00000003)
    (check-eq 41 (lle-phys-read32 0 (+ shared #x68)) #x000007FF)
    (check-eq 42 (lle-phys-read32 0 (+ shared #x6C)) #x08000000)
    (check-eq 43 (lle-phys-read32 0 (+ shared #x70)) #x11223344)
    (check-eq 44 (lle-phys-read32 0 (+ shared #x74)) #xAABBCCDD)
    (check-eq 45 (lle-phys-read32 0 (+ shared #x78)) 0)
    (check-eq 46 (lle-phys-read32 0 (+ shared #x7C)) 1)
    (check-eq 47 (lle-phys-read32 0 (+ shared #x80)) #x99AABBCC)
    (check-eq 48 (lle-phys-read32 0 (+ shared #x84)) #x00000000)
    (check-eq 49 (lle-phys-read32 0 (+ shared #x88)) #x40304000)
    (check-eq 50 (lle-phys-read32 0 (+ shared #x8C)) #x00000000)
    (check-eq 51 (lle-phys-read32 0 (+ shared #x90)) #x40477000)
    (check-eq 52 (lle-phys-read32 0 (+ shared #x94)) #x667F3BCD)
    (check-eq 53 (lle-phys-read32 0 (+ shared #x98)) #x3FF6A09E)
    (check-eq 54 (lle-phys-read32 0 (+ shared #x9C)) #xFFFFFFD6)
    (check-eq 55 (lle-phys-read32 0 (+ shared #xA0)) #x100CAC3E)

    ;; 4) Phase 3: Live CEVA XpertTeak DSP APBP + Shared WRAM Compute
    (check-eq 56 (lle-phys-read32 0 (+ shared #xA4)) #x0000004A)
    (check-eq 57 (lle-phys-read32 0 (+ shared #xA8)) #x00001D24)
    (check-eq 58 (lle-phys-read32 0 (+ shared #xAC)) #x0000188A)
    (check-eq 59 (lle-phys-read32 0 (+ shared #xB0)) #x00000D7B)
    (check-eq 60 (lle-phys-read32 0 (+ shared #xB4)) #x0000967B)
    (check-eq 61 (lle-phys-read32 0 (+ shared #xB8)) #x0000188A)
    (check-eq 62 (lle-phys-read32 0 (+ shared #xBC)) #x00000D7B)
    (check-eq 63 (lle-phys-read32 0 (+ shared #xC0)) #x0000967B)
    (check-eq 64 (lle-phys-read16 0 #x1FF40040)      #x188A)
    (check-eq 65 (lle-phys-read16 0 #x1FF40042)      #x0D7B)
    (check-eq 66 (lle-phys-read16 0 #x1FF40044)      #x967B)

    ;; 5) Phase 4: ARM9 AES-128-CBC + SHA-256 + NDMA0/1 + Bidirectional PXI
    (check-eq 67 (lle-phys-read32 1 (+ a9-log #x00)) #x00001000)
    (check-eq 68 (lle-phys-read32 1 (+ a9-log #x04)) #x00000064)
    (check-eq 69 (lle-phys-read32 1 (+ a9-log #x18)) #x00008000)
    (check-eq 70 (lle-phys-read32 1 (+ a9-log #x1C)) #x5086CB9B)
    (check-eq 71 (lle-phys-read32 1 (+ a9-log #x20)) #x00008000)
    (check-eq 72 (lle-phys-read32 1 (+ a9-log #x24)) 0)
    (check-eq 73 (lle-phys-read32 1 (+ a9-log #x28)) #x00200000)
    (check-eq 74 (lle-phys-read32 1 (+ a9-log #x2C)) exp-h0)
    (check-eq 75 (lle-phys-read32 1 (+ a9-log #x30)) #x00000001)
    (check-eq 76 (lle-phys-read32 1 (+ a9-log #x34)) #x50006000)
    (check-eq 77 (lle-phys-read32 1 (+ a9-log #x38)) #x00000002)
    (check-eq 78 (lle-phys-read32 1 (+ a9-log #x3C)) #x50000000)
    (check-eq 79 (lle-phys-read32 1 (+ a9-log #x40)) 0)
    (check-eq 80 (lle-phys-read32 1 (+ a9-log #x44)) exp-csum)
    ;; AES-128-CBC ciphertext & recovered plaintext spot-checks
    (check-eq 81 (lle-phys-read32 0 (+ fcram-crypto #x40)) #x7649ABAC)
    (check-eq 82 (lle-phys-read32 0 (+ fcram-crypto #x50)) #x5086CB9B)
    (check-eq 83 (lle-phys-read32 0 (+ fcram-crypto #x60)) #x6BC1BEE2)
    (check-eq 84 (lle-phys-read32 0 (+ fcram-crypto #x7C)) #x45AF8E51)
    ;; SHA-256 full 8-word digest
    (check-eq 85 (lle-phys-read32 0 (+ fcram-crypto #x80)) #xB70E3896)
    (check-eq 86 (lle-phys-read32 0 (+ fcram-crypto #x84)) #x5DEA614B)
    (check-eq 87 (lle-phys-read32 0 (+ fcram-crypto #x88)) #x03ACD918)
    (check-eq 88 (lle-phys-read32 0 (+ fcram-crypto #x8C)) #x6D403785)
    (check-eq 89 (lle-phys-read32 0 (+ fcram-crypto #x90)) #xBAA85A46)
    (check-eq 90 (lle-phys-read32 0 (+ fcram-crypto #x94)) #xD2566D59)
    (check-eq 91 (lle-phys-read32 0 (+ fcram-crypto #x98)) #xFFF11A20)
    (check-eq 92 (lle-phys-read32 0 (+ fcram-crypto #x9C)) #x98E86BA3)
    ;; NDMA boundaries & guard words
    (check-eq 93 (lle-phys-read32 0 (+ fcram-ndma-fill #x00)) fill-pat)
    (check-eq 94 (lle-phys-read32 0 (+ fcram-ndma-fill #x3C)) fill-pat)
    (check-eq 95 (lle-phys-read32 0 (+ fcram-ndma-fill #x40)) #xDEADBEEF)
    (check-eq 96 (lle-phys-read32 0 (+ fcram-ndma-dst  #x00)) #xA0100000)
    (check-eq 97 (lle-phys-read32 0 (+ fcram-ndma-dst  #x3C)) #xAF3D4B69)
    (check-eq 98 (lle-phys-read32 0 (+ fcram-ndma-dst  #x40)) #xDEADBEEF)
    ;; ARM9 -> ARM11 PXI reply & Core 0 on-CPU verification
    (check-eq 99  (lle-phys-read32 0 (+ shared #xC4)) #x00000050)
    (check-eq 100 (lle-phys-read32 0 (+ shared #xC8)) #x00000064)
    (check-eq 101 (lle-phys-read32 0 (+ shared #xCC)) exp-h0)
    (check-eq 102 (lle-phys-read32 0 (+ shared #xD0)) exp-csum)
    (check-eq 103 (lle-phys-read32 0 (+ shared #xD4)) #x1000ACE9)
    (check-eq 104 (lle-phys-read32 0 (+ shared #xD8)) 0)

    ;; 6) Clean final state: zero faults, zero IRQ lines, IRQ9_IF == 0, GICC_IAR == 1023, zero unmapped
    (check-eq 105 *lle-fault* 0)
    (check-eq 106 (arm-irq-line *arm11-0*) 0)
    (check-eq 107 (arm-irq-line *arm11-1*) 0)
    (check-eq 108 (arm-irq-line *arm11-2*) 0)
    (check-eq 109 (arm-irq-line *arm11-3*) 0)
    (check-eq 110 (arm-irq-line *arm9*)    0)
    (check-eq 111 (lle-phys-read32 1 #x10001004) 0)
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 112 c) (lle-phys-read32 0 #x17E0010C) 1023))
    (setq *bus-master* 0)
    (check-eq 116 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-6proc-centennial-grand-milestone-batch100)
  (when (/= *fail* 0)
    (error "ctr_lle_live_6proc_centennial_grand_milestone_batch100 failed"))
  (say 0 "ctr_lle_live_6proc_centennial_grand_milestone_batch100: PASS")
  nil)

(main)
