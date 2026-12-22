;;;; live_grand_milestone_batch110.lisp - 3DS (CTR) LLE Grand Milestone Batch 110:
;;;;   Unified Live Quad-ARM11 MPCore + ARM946E-S + CEVA XpertTeak DSP End-to-End Test
;;;;   (Unifying Batches 106-109 in a single live lle-step execution):
;;;;   1) Quad-ARM11 MPCore (*arm11-0*..*arm11-3*):
;;;;      - Per-core MPIDR + CP15 TPIDRURW/TPIDRURO/TPIDRPRW banking across a 4-core LDREX/STREX barrier.
;;;;      - Per-core banked MPCore Private Timer (#x17E00600, PPI #x1D) WFI wakeup + ISR/CTL/EOIR cleanup.
;;;;      - 4-core contended LDREX/STREX spinlock (8 iters/core -> lock_cnt == 32, sum == 80) +
;;;;        LDREX/CLREX/STREX cancellation verification.
;;;;   2) ARM11 Core 0 Unified Execution Suite (after 4-core join):
;;;;      - CP15 VMSA MMU + HIVECS (#xFFFF0000 -> PA #x1FFF4000): live UND (UDF #0), live SVC #0x66,
;;;;        and Thumb-1 interworking subroutine via BLX (#x0009C566, callee-saved r4/r5, CPSR=#x1F).
;;;;      - ARMv6K Packed SIMD + CPSR.GE SEL + USAD8/USADA8 + SMUAD/SMLAD.
;;;;      - ARMv6K Ext/Pack/Swap (REVSH, SXTB16/UXTB16, SXTAB/UXTAB, SXTAH/UXTAH, PKHTB) +
;;;;        STRD/LDRD 64-bit doubleword + STMIA!/LDMDB! stack frame round-trip.
;;;;      - VFPv2 Single-Precision (F32) suite (VADD/VSUB/VMUL/VDIV/VMLA/VSQRT, VCMP+VMRS, VCVT).
;;;;      - Live CEVA XpertTeak DSP 24-instruction APBP + Shared WRAM compute round-trip (GIC SPI #x4A).
;;;;      - Folds all Core 0 results into 32-bit XOR digest (#x0E8D9AF8) and sends (lock_cnt, sum, digest)
;;;;        to ARM946E-S over PXI11->9 + PXI_SYNC11 (IRQ9 #12).
;;;;   3) ARM946E-S Unified Execution Suite:
;;;;      - Wakes from WFI on PXI_SYNC11 (IRQ9 #12), verifies (32, 80, #x0E8D9AF8) on-CPU.
;;;;      - Configures all 8 CP15 MPU regions (c6, c0..c7) + Extended AP (#x53333333) + enables
;;;;        MPU/ITCM/DTCM/HIVECS (SCTLR=#x00052079); verifies ITCM mirror, DTCM R/W, Boot9 RO
;;;;        protection (live MPU RO DABT skipped via SUBS pc, lr, #4), live SWI #0x96, and Thumb-1 BLX.
;;;;      - Runs live TIMER2 -> TIMER3 cascade overflow (IRQ9 #10/#11).
;;;;      - Runs live 2-block (128-byte) hardware SHA-1 (IRQ9 #21), verifies SHA_BLKCNT == 3 and all
;;;;        5 digest words H0..H4 (#x8E13CFD2, #x1092244D, #xE84D3712, #x8CCAC3FF, #x5DDF9BAA).
;;;;      - Replies with SHA-1 H0 + ACK (#x1100ACE9 ^ diff) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50).
;;;;   4) Final State Verification:
;;;;      - All 4 ARM11 cores + ARM9 parked cleanly, CEVA DSP halted (ceva-stop == 1, 24 insns),
;;;;        *lle-fault* == 0, arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0, GICC_IAR == 1023 on all
;;;;        4 ARM11 cores, and *lle-unmapped* == u0.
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
;;;   REP0 / DMEM[#x0020] = DMEM[#x0010] + DMEM[#x0011] + CMD1 = #x2108 + #x0345 + #x0400 = #x284D
;;;   REP1 / DMEM[#x0021] = (DMEM[#x0010] - DMEM[#x0011]) ^ DMEM[#x0012] = (#x2108 - #x0345) ^ #x00B7 = #x1D74
;;;   REP2 / DMEM[#x0022] = (CMD0 ^ CMD2) + #x20 = (#xA801 ^ #x006C) + #x20 = #xA88D
(declaim (type (simple-array u8 (92)) *dsp-b110-prog*))
(defparameter *dsp-b110-prog*
  (make-array 92 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #x0010 a0)     ; a0 = DMEM[#x0010] (#x2108)
                          (alu 3 #x0011 a0)     ; a0 += DMEM[#x0011] (#x0345) -> #x244D
                          (alu 3 #xF011 a0)     ; a0 += CMD1 (#x0400) -> #x284D
                          (mov_2 a0l #x0020)    ; DMEM[#x0020] (#x1FF40040) = #x284D
                          (mov_2 a0l #xF001)    ; stage REP0 = #x284D
                          (mov_5 #x0010 a0)     ; a0 = DMEM[#x0010] (#x2108)
                          (alu_1 1 #x0011 a0)   ; a0 -= DMEM[#x0011] (#x0345) -> #x1DC3
                          (alu 2 #x0012 a0)     ; a0 ^= DMEM[#x0012] (#x00B7) -> #x1D74
                          (mov_2 a0l #x0021)    ; DMEM[#x0021] (#x1FF40042) = #x1D74
                          (mov_2 a0l #xF002)    ; stage REP1 = #x1D74
                          (mov_5 #xF010 a0)     ; a0 = sext16(CMD0 = #xA801)
                          (alu 2 #xF012 a0)     ; a0 ^= CMD2 (#x006C) -> low16 #xA86D
                          (add_imm8_a0 #x20)    ; a0 += #x20 -> low16 #xA88D
                          (mov_2 a0l #x0022)    ; DMEM[#x0022] (#x1FF40044) = #xA88D
                          (mov_2 a0l #xF003)    ; stage REP2 = #xA88D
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

;;; ---- A32 Emitters --------------------------------------------------------

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let* ((l64 *emit-lit*)
         (p64 (+ *emit-pc* 8))
         (off (- l64 p64)))
    (declare (type s64 l64 p64 off))
    (when (or (< off 0) (> off #xFFF))
      (error "emit-lit offset out of range"))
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

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

(defun emit-ldr-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F (ash (logand rn #xF) 16) (ash (logand rt #xF) 12)))
  nil)

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rt #xF)))
  nil)

(defun emit-clrex ()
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

(defun emit-b (target)
  (declare (type u32 target))
  (emit-b-cond #xEA000000 target)
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-b-cond #x1A000000 target)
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

(defun emit-dmb ()
  (emit-mov 0 0)
  (emit-mcr-p15 0 7 10 5)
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

(defun emit-wfi ()
  ;; MCR p15, 0, r0, c7, c0, 4 (Wait For Interrupt on both ARM11 and ARM946E-S)
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

;;; ARMv6K Packed SIMD + CPSR.GE SEL + USAD8/USADA8 + SMUAD/SMLAD Emitters
(defun emit-uadd16 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE6500F10 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-usub16 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE6500F70 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ssub16 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE6100F70 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-uadd8 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE6500F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-sel (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE6800FB0 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-usad8 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE780F010 (ash (logand rd #xF) 16) (ash (logand rm #xF) 8) (logand rn #xF)))
  nil)

(defun emit-usada8 (rd rn rm ra)
  (declare (type u32 rd rn rm ra))
  (emit-w (logior #xE7800010
                  (ash (logand rd #xF) 16)
                  (ash (logand ra #xF) 12)
                  (ash (logand rm #xF) 8)
                  (logand rn #xF)))
  nil)

(defun emit-smuad (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE700F010 (ash (logand rd #xF) 16) (ash (logand rm #xF) 8) (logand rn #xF)))
  nil)

(defun emit-smlad (rd rn rm ra)
  (declare (type u32 rd rn rm ra))
  (emit-w (logior #xE7000010
                  (ash (logand rd #xF) 16)
                  (ash (logand ra #xF) 12)
                  (ash (logand rm #xF) 8)
                  (logand rn #xF)))
  nil)

;;; ARMv6K Extract / Extend / Byte-Swap / Pack / Doubleword / Block Transfer Emitters
(defun emit-revsh (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE6FF0FB0 (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-sxtb16 (rd rm rot)
  (declare (type u32 rd rm rot))
  (emit-w (logior #xE68F0070 (ash (logand rd #xF) 12) (ash (logand rot 3) 10) (logand rm #xF)))
  nil)

(defun emit-uxtb16 (rd rm rot)
  (declare (type u32 rd rm rot))
  (emit-w (logior #xE6CF0070 (ash (logand rd #xF) 12) (ash (logand rot 3) 10) (logand rm #xF)))
  nil)

(defun emit-sxtab (rd rn rm rot)
  (declare (type u32 rd rn rm rot))
  (emit-w (logior #xE6A00070 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12)
                  (ash (logand rot 3) 10) (logand rm #xF)))
  nil)

(defun emit-uxtab (rd rn rm rot)
  (declare (type u32 rd rn rm rot))
  (emit-w (logior #xE6E00070 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12)
                  (ash (logand rot 3) 10) (logand rm #xF)))
  nil)

(defun emit-sxtah (rd rn rm rot)
  (declare (type u32 rd rn rm rot))
  (emit-w (logior #xE6B00070 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12)
                  (ash (logand rot 3) 10) (logand rm #xF)))
  nil)

(defun emit-uxtah (rd rn rm rot)
  (declare (type u32 rd rn rm rot))
  (emit-w (logior #xE6F00070 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12)
                  (ash (logand rot 3) 10) (logand rm #xF)))
  nil)

(defun emit-pkhtb (rd rn rm imm5)
  (declare (type u32 rd rn rm imm5))
  (emit-w (logior #xE6800050 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12)
                  (ash (logand imm5 #x1F) 7) (logand rm #xF)))
  nil)

(defun emit-strd (rt rn off)
  (declare (type u32 rt rn off))
  (emit-w (logior #xE1C000F0
                  (ash (logand rn #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-ldrd (rt rn off)
  (declare (type u32 rt rn off))
  (emit-w (logior #xE1C000D0
                  (ash (logand rn #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-stmia-wb (rn reglist)
  (declare (type u32 rn reglist))
  (emit-w (logior #xE8A00000 (ash (logand rn #xF) 16) (logand reglist #xFFFF)))
  nil)

(defun emit-ldmdb-wb (rn reglist)
  (declare (type u32 rn reglist))
  (emit-w (logior #xE9300000 (ash (logand rn #xF) 16) (logand reglist #xFFFF)))
  nil)

;;; VFPv2 Single-Precision (F32) Emitters
(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12)))
  nil)

(defun emit-vmrs-apsr ()
  (emit-w #xEEF1FA10)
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

(defun emit-vadd-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-w (logior #xEE300A00
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vsub-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-w (logior #xEE300A40
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vmul-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-w (logior #xEE200A00
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vdiv-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-w (logior #xEE800A00
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vmla-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-w (logior #xEE000A00
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vsqrt-f32 (sd sm)
  (declare (type u32 sd sm))
  (emit-w (logior #xEEB10AC0
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vcmp-f32 (sd sm)
  (declare (type u32 sd sm))
  (emit-w (logior #xEEB40A40
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vcvt-s32-f32 (sd sm)
  (declare (type u32 sd sm))
  (emit-w (logior #xEEBD0AC0
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vcvt-u32-f32 (sd sm)
  (declare (type u32 sd sm))
  (emit-w (logior #xEEBC0AC0
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-chk-reg (reg exp-val)
  "XOR REG against EXP-VAL into r1 and OR into mismatch accumulator r8."
  (declare (type u32 reg exp-val))
  (emit-lit 0 exp-val)
  (emit-eor 1 reg 0)
  (emit-orr 8 8 1)
  nil)

;;; ---- Quad-Core ARM11 Worker Body (shared by Cores 0..3) ------------------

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
  (emit-lit 2 #x11010000)
  (emit-orr 2 2 1)                  ; r2 = #x11010000 | core_id (TPIDRURW)
  (emit-lit 3 #x11020000)
  (emit-orr 3 3 1)                  ; r3 = #x11020000 | core_id (TPIDRURO)
  (emit-lit 4 #x11030000)
  (emit-orr 4 4 1)                  ; r4 = #x11030000 | core_id (TPIDRPRW)
  (emit-mcr-p15 2 13 0 2)           ; Write TPIDRURW
  (emit-mcr-p15 3 13 0 3)           ; Write TPIDRURO
  (emit-mcr-p15 4 13 0 4)           ; Write TPIDRPRW
  ;; Synchronize all 4 cores at [shared + 0x0C] before reading TPIDR* back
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
  ;; Read back TPIDRURW/TPIDRURO/TPIDRPRW, log to shared AXI WRAM, compute on-CPU XOR diff -> r6
  (emit-mrc-p15 5 13 0 2)
  (emit-add-imm 9 8 #x54)
  (emit-str-idx4 5 9 1)
  (emit-eor 6 5 2)
  (emit-mrc-p15 5 13 0 3)
  (emit-add-imm 9 8 #x64)
  (emit-str-idx4 5 9 1)
  (emit-eor 5 5 3)
  (emit-orr 6 6 5)
  (emit-mrc-p15 5 13 0 4)
  (emit-add-imm 9 8 #x74)
  (emit-str-idx4 5 9 1)
  (emit-eor 5 5 4)
  (emit-orr 6 6 5)
  (emit-add-imm 9 8 #x84)
  (emit-str-idx4 6 9 1)             ; [shared + 0x84 + core*4] = tpidr_diff (0)

  ;; 2) Banked MPCore Private Timer (#x17E00600, PPI #x1D): LOAD = #x40 + core_id * #x20, CTL = 5
  (emit-lit 5 #x17E00600)
  (emit-mov 0 #x40)
  (emit-add-reg-lsl 0 0 1 5)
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
  (emit-ldr 0 5 #x08)
  (emit-add-imm 9 8 #x44)
  (emit-str-idx4 0 9 1)             ; [shared + 0x44 + core*4] = 0

  ;; 3) 4-Core Contended LDREX/STREX Spinlock + Atomic Counter Stress (8 iterations per core)
  (emit-mov 6 8)                    ; r6 = 8 iterations
  (emit-add-imm 7 1 1)              ; r7 = core_id + 1 (1..4)
  (let ((iter-pc *emit-pc*))
    (declare (type u32 iter-pc))
    (let ((lock-pc *emit-pc*))
      (declare (type u32 lock-pc))
      (emit-ldrex 0 8)
      (emit-cmp-imm 0 0)
      (emit-bne lock-pc)
      (emit-mov 2 1)
      (emit-strex 3 2 8)
      (emit-cmp-imm 3 0)
      (emit-bne lock-pc))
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

  ;; 4) LDREX / CLREX / STREX cancellation check on [shared + 0x14 + core*4]
  (emit-add-imm 9 8 #x14)
  (emit-add-reg-lsl 9 9 1 2)
  (emit-lit 0 #xC1E00000)
  (emit-orr 0 0 1)
  (emit-str 0 9 #x00)
  (emit-ldrex 2 9)
  (emit-clrex)
  (emit-lit 4 #xBAD00000)
  (emit-orr 4 4 1)
  (emit-strex 3 4 9)                ; must fail -> r3 == 1, sentinel untouched
  (emit-add-imm 9 8 #x24)
  (emit-str-idx4 3 9 1)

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

;;; ---- Main Grand Milestone Batch 110 Live Execution Test ------------------

(defun test-live-grand-milestone-batch110 ()
  (lle-reset)
  (let ((u0          *lle-unmapped*)
        (insns11-0   *lle-insns*)
        (insns9-0    *lle-arm9-insns*)
        (insnsdsp-0  *lle-dsp-insns*)
        ;; FCRAM layout (ARM11 VMSA tables + ARM9 SHA-1 message)
        (ttbr0       #x20000000)
        (l2-vec      #x20004000)
        (fcram-msg   #x20010000)
        ;; AXI WRAM layout (Quad-ARM11 code, literals, Thumb-1, shared state, logs, scratchpad)
        (c0-base     #x1FF80000)
        (c0-lit      #x1FF80B00)
        (c1-base     #x1FF81000)
        (c1-lit      #x1FF81280)
        (c2-base     #x1FF81400)
        (c2-lit      #x1FF81680)
        (c3-base     #x1FF81800)
        (c3-lit      #x1FF81A80)
        (a11-thumb   #x1FF81C00)
        (shared      #x1FF82000)
        (log11       #x1FF82400)
        (scratch11   #x1FF82800)
        ;; ARM9 ITCM & WRAM layout
        (a9-base     #x00000100)
        (a9-lit      #x00000600)
        (a9-swi-hdlr #x00000800)
        (a9-dabt-hdlr #x00000900)
        (a9-thumb    #x00000A00)
        (log9        #x08001000)
        ;; Expected digests & tokens (verified in Python)
        (exp-a11-dig #x0E8D9AF8)
        (exp-ack     #x1100ACE9)
        (exp-h0      #x8E13CFD2)
        (exp-h1      #x1092244D)
        (exp-h2      #xE84D3712)
        (exp-h3      #x8CCAC3FF)
        (exp-h4      #x5DDF9BAA)
        ;; Dynamic PC capture
        (a11-und-pc  0)
        (a11-svc-pc  0)
        (c0-park     0)
        (c1-park     0)
        (c2-park     0)
        (c3-park     0)
        (a9-dabt-pc  0)
        (a9-swi-pc   0)
        (a9-loop     0)
        (a9-park     0))
    (declare (type u64 u0 insns11-0 insns9-0 insnsdsp-0)
             (type u32 ttbr0 l2-vec fcram-msg
                   c0-base c0-lit c1-base c1-lit c2-base c2-lit c3-base c3-lit
                   a11-thumb shared log11 scratch11
                   a9-base a9-lit a9-swi-hdlr a9-dabt-hdlr a9-thumb log9
                   exp-a11-dig exp-ack exp-h0 exp-h1 exp-h2 exp-h3 exp-h4
                   a11-und-pc a11-svc-pc c0-park c1-park c2-park c3-park
                   a9-dabt-pc a9-swi-pc a9-loop a9-park))

    ;; 1) Enable GIC interrupts:
    ;;    All 4 ARM11 cores: PPI #x1D (29, Private Timer)
    ;;    Core 0: SPI #x4A (CEVA DSP APBP) and SPI #x50 (PXI_SYNC9 from ARM9)
    (gic-enable-core-id 29 0)
    (gic-enable-core-id #x4A 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 29 1)
    (gic-enable-core-id 29 2)
    (gic-enable-core-id 29 3)

    ;; 2) Zero page tables, shared AXI WRAM, logs, scratchpad; populate 128-byte SHA-1 message
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 48)
      (lle-phys-write32 0 (+ shared (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ log11 (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 0 (+ scratch11 (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 1 (+ log9 (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write8 1 (+ fcram-msg i) (logand (+ (* i 13) 7) #xFF)))

    ;; 3) Map Shared WRAM Data slot 0 -> ARM11 (#x1FF40000) and load CEVA DSP code (held in reset)
    (lle-write8 0 #x10140008 #x81)
    (dotimes (i 16)
      (lle-phys-write32 0 (+ #x1FF40020 (* i 4)) 0))
    (lle-write16 0 #x10103008 #x4003) ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)      ; DSP_PADR = 0
    (dotimes (i 46)
      (let ((w (logior (aref *dsp-b110-prog* (* i 2))
                       (ash (aref *dsp-b110-prog* (+ (* i 2) 1)) 8))))
        (declare (type u32 w))
        (lle-write16 0 #x10103000 w)))

    ;; 4) Build ARM11 Core 0 VMSA L1 + L2 4 KiB Small Page Tables:
    ;;    - AXI WRAM + Shared WRAM (#x1FF): Dom 0, AP=3 (#x1FF00C02)
    ;;    - FCRAM (#x200..#x201), IO (#x101: PXI11/DSP/CFG11), MPCore (#x17E: GIC/PTIMER): Dom 0, AP=1
    ;;    - #xFFF -> L2 l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (HIVECS)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x201 2)) #x20100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior #x1FFF4000 #x12))

    ;; 5) Assemble ARM11 High Vector Table at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* #x1FFF4300)
    (setq *emit-pc* #x1FFF4004) (emit-b #x1FFF4040) ; UND -> #xFFFF0040
    (setq *emit-pc* #x1FFF4008) (emit-b #x1FFF40A0) ; SVC -> #xFFFF00A0

    ;; ARM11 UND Handler at PA #x1FFF4040
    (setq *emit-pc* #x1FFF4040)
    (emit-w #xE92D000F)              ; STMFD sp!, {r0-r3}
    (emit-w #xE51E0004)              ; LDR r0, [lr, #-4] -> UDF #0
    (emit-mrs-spsr 1)                ; r1 = SPSR_und (#x000000DF)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)          ; r2 = #x1B (UND mode)
    (emit-lit 3 log11)
    (emit-str 0 3 #x00)              ; log11[0x00] = #xE7F000F0
    (emit-str 1 3 #x04)              ; log11[0x04] = #x000000DF
    (emit-str 14 3 #x08)             ; log11[0x08] = a11-und-pc + 4
    (emit-str 2 3 #x0C)              ; log11[0x0C] = #x0000001B
    (emit-w #xE8BD000F)              ; LDMFD sp!, {r0-r3}
    (emit-w #xE1B0F00E)              ; MOVS pc, lr

    ;; ARM11 SVC Handler at PA #x1FFF40A0
    (setq *emit-pc* #x1FFF40A0)
    (emit-w #xE92D001E)              ; STMFD sp!, {r1-r4}
    (emit-w #xE51E1004)              ; LDR r1, [lr, #-4] -> SVC #0x66
    (emit-and-imm 1 1 #xFF)          ; r1 = #x66
    (emit-mrs-spsr 2)                ; r2 = SPSR_svc (#x000000DF)
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)          ; r3 = #x13 (SVC mode)
    (emit-lit 4 log11)
    (emit-str 1 4 #x10)              ; log11[0x10] = #x00000066
    (emit-str 2 4 #x14)              ; log11[0x14] = #x000000DF
    (emit-str 14 4 #x18)             ; log11[0x18] = a11-svc-pc + 4
    (emit-str 3 4 #x1C)              ; log11[0x1C] = #x00000013
    (emit-add-imm 0 0 #x66)          ; r0 = #x11050000 + #x66 = #x11050066
    (emit-w #xE8BD001E)              ; LDMFD sp!, {r1-r4}
    (emit-w #xE1B0F00E)              ; MOVS pc, lr

    ;; 6) Assemble ARM11 Thumb-1 Interworking Subroutine at a11-thumb (#x1FF81C00)
    ;;    Input: r0=#x5A, r1=#x3C -> ((#x5A+#x3C)<<4 ^ #xA5)<<8 + #x66 = #x0009C566
    (lle-phys-write32 0 (+ a11-thumb #x00) #x0004B430)
    (lle-phys-write32 0 (+ a11-thumb #x04) #x01241864)
    (lle-phys-write32 0 (+ a11-thumb #x08) #x406C25A5)
    (lle-phys-write32 0 (+ a11-thumb #x0C) #x30660220)
    (lle-phys-write32 0 (+ a11-thumb #x10) #x4770BC30)

    ;; 7) Assemble ARM11 Secondary Cores 1, 2, 3
    (setq c1-park (emit-secondary-core c1-base c1-lit shared))
    (setq c2-park (emit-secondary-core c2-base c2-lit shared))
    (setq c3-park (emit-secondary-core c3-base c3-lit shared))

    ;; 8) Assemble ARM11 Core 0 Unified Program at c0-base (#x1FF80000, lit #x1FF80B00)
    (setq *emit-arm9* 0 *emit-pc* c0-base *emit-lit* c0-lit)
    ;; --- Phase 1: Quad-Core Worker Body (MPIDR, TPIDR*, PTIMER PPI #x1D, Spinlock, CLREX) ---
    (emit-quad-worker-body shared)
    ;; Wait until all 4 ARM11 cores complete (done_cnt == 4)
    (let ((wait-done *emit-pc*))
      (declare (type u32 wait-done))
      (emit-ldr 0 8 #x10)
      (emit-cmp-imm 0 4)
      (emit-bne wait-done))
    (emit-dmb)

    ;; Core 0 persistent registers for Phases 2..7:
    ;;   r8  = on-CPU mismatch accumulator (must end 0)
    ;;   r9  = running 32-bit XOR digest of all Core 0 results
    ;;   r10 = GICC base (#x17E00100, already loaded)
    ;;   r11 = log11 (#x1FF82400)
    (emit-mov 8 0)
    (emit-mov 9 0)
    (emit-lit 11 log11)

    ;; --- Phase 2: ARM11 CP15 VMSA MMU + HIVECS (UND, SVC #0x66) + Thumb-1 Round-Trip ---
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)           ; TTBCR = 0
    (emit-lit 0 ttbr0)
    (emit-mcr-p15 0 2 0 0)           ; TTBR0 = #x20000000
    (emit-mov 0 #x01)
    (emit-mcr-p15 0 3 0 0)           ; DACR = #x00000001
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)           ; TLBIALL
    (emit-lit 0 #x00052079)          ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)

    ;; Live UND (UDF #0 -> #xFFFF0004)
    (emit-msr-cpsr-f-zero)
    (setq a11-und-pc *emit-pc*)
    (emit-w #xE7F000F0)

    ;; Live SVC #0x66 (#xFFFF0008 -> r0 = #x11050066)
    (emit-lit 0 #x11050000)
    (emit-msr-cpsr-f-zero)
    (setq a11-svc-pc *emit-pc*)
    (emit-swi #x66)
    (emit-str 0 11 #x20) (emit-eor 9 9 0) (emit-chk-reg 0 #x11050066)

    ;; Live ARM11 Thumb-1 subroutine via BLX (#x0009C566, preserves r4/r5, returns System T=0)
    (emit-lit 4 #xCAFE1111)
    (emit-lit 5 #xBEEF2222)
    (emit-mov 0 #x5A)
    (emit-mov 1 #x3C)
    (emit-lit 2 (+ a11-thumb 1))
    (emit-blx-r 2)
    (emit-str 0 11 #x24) (emit-eor 9 9 0) (emit-chk-reg 0 #x0009C566)
    (emit-str 4 11 #x28) (emit-chk-reg 4 #xCAFE1111)
    (emit-str 5 11 #x2C) (emit-chk-reg 5 #xBEEF2222)
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x3F)
    (emit-str 2 11 #x30) (emit-chk-reg 2 #x0000001F)

    ;; --- Phase 3: ARMv6K Packed SIMD + CPSR.GE SEL + USAD8/USADA8 + SMUAD/SMLAD ---
    (emit-lit 0 #xC0005000) (emit-lit 1 #x50003000)
    (emit-uadd16 2 0 1)
    (emit-str 2 11 #x34) (emit-eor 9 9 2) (emit-chk-reg 2 #x10008000)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x38) (emit-chk-reg 3 #x0000000C)

    (emit-lit 0 #x2000A000) (emit-lit 1 #x50003000)
    (emit-usub16 2 0 1)
    (emit-str 2 11 #x3C) (emit-eor 9 9 2) (emit-chk-reg 2 #xD0007000)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x40) (emit-chk-reg 3 #x00000003)

    (emit-lit 0 #x11223344) (emit-lit 1 #xAABBCCDD)
    (emit-sel 2 0 1)
    (emit-str 2 11 #x44) (emit-eor 9 9 2) (emit-chk-reg 2 #xAABB3344)

    (emit-lit 0 #x0010FFE0) (emit-lit 1 #xFFF00020)
    (emit-ssub16 2 0 1)
    (emit-str 2 11 #x48) (emit-eor 9 9 2) (emit-chk-reg 2 #x0020FFC0)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x4C) (emit-chk-reg 3 #x0000000C)

    (emit-lit 0 #xF040C020) (emit-lit 1 #x205060F0)
    (emit-uadd8 2 0 1)
    (emit-str 2 11 #x50) (emit-eor 9 9 2) (emit-chk-reg 2 #x10902010)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x54) (emit-chk-reg 3 #x0000000B)

    (emit-lit 0 #xDEADBEEF) (emit-lit 1 #x12345678)
    (emit-sel 2 0 1)
    (emit-str 2 11 #x58) (emit-eor 9 9 2) (emit-chk-reg 2 #xDE34BEEF)

    (emit-lit 0 #x80604020) (emit-lit 1 #x70701050)
    (emit-usad8 2 0 1)
    (emit-str 2 11 #x5C) (emit-eor 9 9 2) (emit-chk-reg 2 #x00000080)

    (emit-lit 0 #x80604020) (emit-lit 1 #x70701050) (emit-lit 3 #x00001000)
    (emit-usada8 2 0 1 3)
    (emit-str 2 11 #x60) (emit-eor 9 9 2) (emit-chk-reg 2 #x00001080)

    (emit-lit 0 #x000AFFF6) (emit-lit 1 #x00140005)
    (emit-smuad 2 0 1)
    (emit-str 2 11 #x64) (emit-eor 9 9 2) (emit-chk-reg 2 #x00000096)

    (emit-lit 0 #x000AFFF6) (emit-lit 1 #x00140005) (emit-lit 3 #x000003E8)
    (emit-smlad 2 0 1 3)
    (emit-str 2 11 #x68) (emit-eor 9 9 2) (emit-chk-reg 2 #x0000047E)

    ;; --- Phase 4: ARMv6K Ext/Pack/Swap + STRD/LDRD + STMIA!/LDMDB! ---
    (emit-lit 0 #x12345680)
    (emit-revsh 2 0)        (emit-str 2 11 #x6C) (emit-eor 9 9 2) (emit-chk-reg 2 #xFFFF8056)
    (emit-lit 0 #xDEAD7F12)
    (emit-revsh 2 0)        (emit-str 2 11 #x70) (emit-eor 9 9 2) (emit-chk-reg 2 #x0000127F)

    (emit-lit 0 #x80FE7F81)
    (emit-sxtb16 2 0 1)     (emit-str 2 11 #x74) (emit-eor 9 9 2) (emit-chk-reg 2 #xFF80007F)
    (emit-lit 0 #x80FE7F81)
    (emit-uxtb16 2 0 1)     (emit-str 2 11 #x78) (emit-eor 9 9 2) (emit-chk-reg 2 #x0080007F)

    (emit-lit 1 #x00001000) (emit-lit 0 #x1234F056)
    (emit-sxtab 2 1 0 1)    (emit-str 2 11 #x7C) (emit-eor 9 9 2) (emit-chk-reg 2 #x00000FF0)
    (emit-lit 1 #x00001000) (emit-lit 0 #x1234F056)
    (emit-uxtab 2 1 0 1)    (emit-str 2 11 #x80) (emit-eor 9 9 2) (emit-chk-reg 2 #x000010F0)

    (emit-lit 1 #x00020000) (emit-lit 0 #xFF801234)
    (emit-sxtah 2 1 0 2)    (emit-str 2 11 #x84) (emit-eor 9 9 2) (emit-chk-reg 2 #x0001FF80)
    (emit-lit 1 #x00020000) (emit-lit 0 #xFF801234)
    (emit-uxtah 2 1 0 2)    (emit-str 2 11 #x88) (emit-eor 9 9 2) (emit-chk-reg 2 #x0002FF80)

    (emit-lit 1 #xABCD1234) (emit-lit 0 #x80040000)
    (emit-pkhtb 2 1 0 16)   (emit-str 2 11 #x8C) (emit-eor 9 9 2) (emit-chk-reg 2 #xABCD8004)

    ;; STRD / LDRD 64-bit aligned doubleword round-trip
    (emit-lit 5 scratch11)
    (emit-lit 2 #xCAFEBABE) (emit-lit 3 #x01234567)
    (emit-strd 2 5 8)
    (emit-mov 6 0) (emit-mov 7 0)
    (emit-ldrd 6 5 8)
    (emit-str 6 11 #x90) (emit-eor 9 9 6) (emit-chk-reg 6 #xCAFEBABE)
    (emit-str 7 11 #x94) (emit-eor 9 9 7) (emit-chk-reg 7 #x01234567)

    ;; STMIA! / LDMDB! stack frame round-trip
    (emit-lit 5 (+ scratch11 #x20))
    (emit-lit 2 #x1111AAAA) (emit-lit 3 #x2222BBBB)
    (emit-lit 4 #x3333CCCC) (emit-lit 6 #x4444DDDD)
    (emit-stmia-wb 5 #x005C)
    (emit-mov 2 0) (emit-mov 3 0) (emit-mov 4 0) (emit-mov 6 0)
    (emit-ldmdb-wb 5 #x005C)
    (emit-str 2 11 #x98) (emit-eor 9 9 2) (emit-chk-reg 2 #x1111AAAA)
    (emit-str 3 11 #x9C) (emit-eor 9 9 3) (emit-chk-reg 3 #x2222BBBB)
    (emit-str 4 11 #xA0) (emit-eor 9 9 4) (emit-chk-reg 4 #x3333CCCC)
    (emit-str 6 11 #xA4) (emit-eor 9 9 6) (emit-chk-reg 6 #x4444DDDD)
    (emit-str 5 11 #xA8) (emit-eor 9 9 5) (emit-chk-reg 5 (+ scratch11 #x20))

    ;; --- Phase 5: VFPv2 Single-Precision (F32) Suite ---
    (emit-lit 0 #x00F00000) (emit-mcr-p15 0 1 0 2)  ; CPACR: CP10/CP11 full access
    (emit-lit 0 #x40000000) (emit-vmsr-fpexc 0)     ; FPEXC.EN = 1

    (emit-lit 0 #x41480000) (emit-vmov-s-from-r 0 0) ; s0 = 12.5f
    (emit-lit 1 #x40700000) (emit-vmov-s-from-r 1 1) ; s1 = 3.75f

    (emit-vadd-f32 2 0 1) (emit-vmov-r-from-s 2 2)
    (emit-str 2 11 #xAC) (emit-eor 9 9 2) (emit-chk-reg 2 #x41820000)

    (emit-vsub-f32 3 0 1) (emit-vmov-r-from-s 2 3)
    (emit-str 2 11 #xB0) (emit-eor 9 9 2) (emit-chk-reg 2 #x410C0000)

    (emit-vmul-f32 4 0 1) (emit-vmov-r-from-s 2 4)
    (emit-str 2 11 #xB4) (emit-eor 9 9 2) (emit-chk-reg 2 #x423B8000)

    (emit-vdiv-f32 5 0 1) (emit-vmov-r-from-s 2 5)
    (emit-str 2 11 #xB8) (emit-eor 9 9 2) (emit-chk-reg 2 #x40555555)

    (emit-lit 0 #x40100000) (emit-vmov-s-from-r 6 0)
    (emit-vmla-f32 6 0 1) (emit-vmov-r-from-s 2 6)
    (emit-str 2 11 #xBC) (emit-eor 9 9 2) (emit-chk-reg 2 #x42448000)

    (emit-lit 0 #x40000000) (emit-vmov-s-from-r 7 0)
    (emit-vsqrt-f32 7 7) (emit-vmov-r-from-s 2 7)
    (emit-str 2 11 #xC0) (emit-eor 9 9 2) (emit-chk-reg 2 #x3FB504F3)

    (emit-lit 6 #xF0000000)
    (emit-vcmp-f32 2 3) (emit-vmrs-apsr) (emit-mrs-cpsr 2) (emit-and 2 2 6)
    (emit-str 2 11 #xC4) (emit-chk-reg 2 #x20000000)
    (emit-vcmp-f32 3 2) (emit-vmrs-apsr) (emit-mrs-cpsr 2) (emit-and 2 2 6)
    (emit-str 2 11 #xC8) (emit-chk-reg 2 #x80000000)
    (emit-vcmp-f32 2 2) (emit-vmrs-apsr) (emit-mrs-cpsr 2) (emit-and 2 2 6)
    (emit-str 2 11 #xCC) (emit-chk-reg 2 #x60000000)

    (emit-lit 0 #xC22B0000) (emit-vmov-s-from-r 8 0)
    (emit-vcvt-s32-f32 9 8) (emit-vmov-r-from-s 2 9)
    (emit-str 2 11 #xD0) (emit-eor 9 9 2) (emit-chk-reg 2 #xFFFFFFD6)

    (emit-lit 0 #x42F78000) (emit-vmov-s-from-r 10 0)
    (emit-vcvt-u32-f32 11 10) (emit-vmov-r-from-s 2 11)
    (emit-str 2 11 #xD4) (emit-eor 9 9 2) (emit-chk-reg 2 #x0000007B)

    ;; --- Phase 6: Live CEVA XpertTeak DSP APBP + Shared WRAM Compute (GIC SPI #x4A) ---
    (emit-lit 5 #x1FF40000)
    (emit-lit 1 #x00002108) (emit-strh 1 5 #x20)
    (emit-lit 1 #x00000345) (emit-strh 1 5 #x22)
    (emit-lit 1 #x000000B7) (emit-strh 1 5 #x24)

    (emit-lit 4 #x10103000)
    (emit-lit 1 #x0000A801) (emit-strh 1 4 #x20)    ; DSP_PCOM0
    (emit-lit 1 #x00000400) (emit-strh 1 4 #x28)    ; DSP_PCOM1
    (emit-lit 1 #x0000006C) (emit-strh 1 4 #x30)    ; DSP_PCOM2
    (emit-mov 1 #x07)       (emit-strh 1 4 #x10)    ; DSP_PSEM
    (emit-lit 1 #x0000FFFB) (emit-strh 1 4 #x14)    ; DSP_PMASK
    (emit-lit 1 #x00000E02) (emit-strh 1 4 #x08)    ; DSP_PCFG: release reset + REP0..2 IRQ_EN
    (emit-wfi)                                      ; wake on GIC SPI #x4A

    (emit-ldr 3 10 #x0C)    (emit-str 3 11 #xD8)    ; GICC_IAR == #x4A
    (emit-chk-reg 3 #x0000004A)
    (emit-ldrh 2 4 #x0C)    (emit-str 2 11 #xDC)    ; DSP_PSTS == #x1D24
    (emit-chk-reg 2 #x00001D24)
    (emit-ldrh 2 4 #x24)    (emit-str 2 11 #xE0)    ; DSP_PREP0 == #x284D
    (emit-eor 9 9 2)        (emit-chk-reg 2 #x0000284D)
    (emit-ldrh 2 4 #x2C)    (emit-str 2 11 #xE4)    ; DSP_PREP1 == #x1D74
    (emit-eor 9 9 2)        (emit-chk-reg 2 #x00001D74)
    (emit-ldrh 2 4 #x34)    (emit-str 2 11 #xE8)    ; DSP_PREP2 == #xA88D
    (emit-eor 9 9 2)        (emit-chk-reg 2 #x0000A88D)
    (emit-mov 1 #x04)       (emit-strh 1 4 #x18)    ; DSP_PCLEAR bit 2
    (emit-str 3 10 #x10)                            ; GICC_EOIR = #x4A

    (emit-ldrh 2 5 #x40)    (emit-str 2 11 #xEC)    ; Shared WRAM #x1FF40040 == #x284D
    (emit-chk-reg 2 #x0000284D)
    (emit-ldrh 2 5 #x42)    (emit-str 2 11 #xF0)    ; Shared WRAM #x1FF40042 == #x1D74
    (emit-chk-reg 2 #x00001D74)
    (emit-ldrh 2 5 #x44)    (emit-str 2 11 #xF4)    ; Shared WRAM #x1FF40044 == #xA88D
    (emit-chk-reg 2 #x0000A88D)

    ;; --- Phase 7: Send (lock_cnt, sum, arm11_digest) to ARM9 over PXI11->9 & verify Reply ---
    (emit-str 9 11 #xF8)                            ; [log11+0xF8] = ARM11 digest (#x0E8D9AF8)
    (emit-chk-reg 9 exp-a11-dig)
    (emit-lit 4 #x10163000)                         ; r4 = PXI11 base
    (emit-lit 5 shared)                             ; r5 = shared AXI WRAM base
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)     ; PXI_CNT11 FIFO enable
    (emit-ldr 0 5 #x04)     (emit-str 0 4 #x08)     ; PXI_SEND11 word 0 = lock_cnt (32)
    (emit-ldr 0 5 #x08)     (emit-str 0 4 #x08)     ; PXI_SEND11 word 1 = sum (80)
    (emit-str 9 4 #x08)                             ; PXI_SEND11 word 2 = arm11_digest
    (emit-lit 0 #xA000B000) (emit-str 0 4 #x00)     ; PXI_SYNC11: IRQ_EN | ARM9 IRQ 12 | sync #xB0
    (emit-wfi)                                      ; wake on ARM9 PXI_SYNC9 -> GIC SPI #x50

    (emit-ldr 3 10 #x0C)    (emit-str 3 10 #x10)    ; GICC_IAR == #x50, GICC_EOIR = #x50
    (emit-str 3 11 #xFC)    (emit-chk-reg 3 #x00000050)
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #x100)   ; PXI_SYNC11 byte 0 == #xB0
    (emit-chk-reg 2 #x000000B0)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x104)   ; PXI_RECV11 word 0 = SHA-1 H0 (#x8E13CFD2)
    (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x108)   ; PXI_RECV11 word 1 = ACK (#x1100ACE9)
    (emit-chk-reg 2 exp-ack)
    (emit-str 8 11 #x10C)                           ; [log11+0x10C] = 0 on exact match
    (setq c0-park *emit-pc*)
    (emit-park)

    ;; 9) Seed ARM9 Boot9 High Vector Trampolines (+0x08 SWI, +0x10 DABT) & RO Sentinel (+0x40)
    (mem-write 32 (+ +boot9+ #x08) #xE59FF014 :le)  ; LDR pc, [pc, #0x14] -> [#xFFFF0024]
    (mem-write 32 (+ +boot9+ #x10) #xE59FF014 :le)  ; LDR pc, [pc, #0x14] -> [#xFFFF002C]
    (mem-write 32 (+ +boot9+ #x24) a9-swi-hdlr :le)
    (mem-write 32 (+ +boot9+ #x2C) a9-dabt-hdlr :le)
    (mem-write 32 (+ +boot9+ #x40) #xB0079110 :le)

    ;; 10) Assemble ARM9 SWI #0x96 Handler in ITCM at #x00000800
    (setq *emit-arm9* 1 *emit-pc* a9-swi-hdlr *emit-lit* (+ a9-swi-hdlr #x80))
    (emit-w #xE92D001E)              ; STMFD sp!, {r1-r4}
    (emit-w #xE51E1004)              ; LDR r1, [lr, #-4] -> SWI #0x96
    (emit-and-imm 1 1 #xFF)          ; r1 = #x96
    (emit-mrs-spsr 2)                ; r2 = SPSR_svc (#x000000DF)
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)          ; r3 = #x13 (SVC mode)
    (emit-lit 4 log9)
    (emit-str 1 4 #x38)              ; log9[0x38] = #x00000096
    (emit-str 2 4 #x3C)              ; log9[0x3C] = #x000000DF
    (emit-str 14 4 #x40)             ; log9[0x40] = a9-swi-pc + 4
    (emit-str 3 4 #x44)              ; log9[0x44] = #x00000013
    (emit-add-imm 0 0 #x96)          ; r0 = #x09600000 + #x96 = #x09600096
    (emit-w #xE8BD001E)              ; LDMFD sp!, {r1-r4}
    (emit-w #xE1B0F00E)              ; MOVS pc, lr

    ;; 11) Assemble ARM9 DABT Handler in ITCM at #x00000900 (catches Boot9 RO write fault)
    (setq *emit-arm9* 1 *emit-pc* a9-dabt-hdlr *emit-lit* (+ a9-dabt-hdlr #x80))
    (emit-w #xE92D000F)              ; STMFD sp!, {r0-r3}
    (emit-mrs-cpsr 0)
    (emit-and-imm 0 0 #x1F)          ; r0 = #x17 (ABT mode)
    (emit-mrs-spsr 1)                ; r1 = SPSR_abt (#x000000DF)
    (emit-lit 3 log9)
    (emit-str 0 3 #x28)              ; log9[0x28] = #x00000017
    (emit-str 1 3 #x2C)              ; log9[0x2C] = #x000000DF
    (emit-str 14 3 #x30)             ; log9[0x30] = a9-dabt-pc + 8
    (emit-w #xE8BD000F)              ; LDMFD sp!, {r0-r3}
    (emit-w #xE25EF004)              ; SUBS pc, lr, #4 (skip faulting STR to Boot9 RO)

    ;; 12) Assemble ARM9 Thumb-1 Helper Subroutine in ITCM at #x00000A00
    ;;     Input: r0=#x49, r1=#x27 -> ((#x49+#x27)<<3 ^ #x96)<<8 + #x96 = #x00031696
    (lle-phys-write32 1 (+ a9-thumb #x00) #x0004B430)
    (lle-phys-write32 1 (+ a9-thumb #x04) #x00E41864)
    (lle-phys-write32 1 (+ a9-thumb #x08) #x406C2596)
    (lle-phys-write32 1 (+ a9-thumb #x0C) #x30960220)
    (lle-phys-write32 1 (+ a9-thumb #x10) #x4770BC30)

    ;; 13) Assemble ARM946E-S Unified Program in ITCM at a9-base (#x00000100, lit #x00000600)
    ;;     r8  = ARM9 on-CPU mismatch accumulator (must remain 0)
    ;;     r10 = IRQ9 base (#x10001000)
    ;;     r11 = log9 (#x08001000)
    (setq *emit-arm9* 1 *emit-pc* a9-base *emit-lit* a9-lit)
    (emit-mov 8 0)
    (emit-lit 4  #x10008000)                        ; r4  = PXI9 base
    (emit-lit 10 #x10001000)                        ; r10 = IRQ9 base
    (emit-lit 11 log9)                              ; r11 = log9
    (emit-lit 1 #x00001000) (emit-str 1 10 #x00)    ; IRQ9_IE = bit 12 (PXI_SYNC11)
    (emit-lit 1 #x00008000) (emit-str 1 4 #x04)     ; PXI_CNT9 FIFO enable
    (emit-lit 1 #x80000000) (emit-str 1 4 #x00)     ; PXI_SYNC9 IRQ_EN
    (emit-wfi)                                      ; wake on ARM11 PXI_SYNC11 -> IRQ9 #12

    ;; Woke on IRQ9 #12: log & ack IRQ9_IF, verify sync byte #xB0 and (32, 80, exp-a11-dig)
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 #x00)    (emit-str 3 10 #x04)    ; log & W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #x04)    ; PXI_SYNC9 byte 0 == #xB0
    (emit-chk-reg 2 #x000000B0)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x08)    ; lock_cnt == 32
    (emit-chk-reg 2 32)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x0C)    ; sum == 80
    (emit-chk-reg 2 80)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x10)    ; arm11_digest == #x0E8D9AF8
    (emit-chk-reg 2 exp-a11-dig)

    ;; --- ARM9 Phase A: CP15 MPU (8 Regions) + ITCM/DTCM + Boot9 RO + SWI #0x96 + Thumb-1 ---
    (emit-lit 1 #x0000003F) (emit-mcr-p15 1 6 0 0) ; Region 0: 4 GiB background
    (emit-lit 1 #x0000001D) (emit-mcr-p15 1 6 1 0) ; Region 1: ITCM #x00000000, 32 KiB
    (emit-lit 1 #x08000027) (emit-mcr-p15 1 6 2 0) ; Region 2: ARM9 WRAM #x08000000, 1 MiB
    (emit-lit 1 #x1000002F) (emit-mcr-p15 1 6 3 0) ; Region 3: ARM9 IO #x10000000, 16 MiB
    (emit-lit 1 #x20000035) (emit-mcr-p15 1 6 4 0) ; Region 4: FCRAM #x20000000, 128 MiB
    (emit-lit 1 #x01FF801D) (emit-mcr-p15 1 6 5 0) ; Region 5: ITCM mirror #x01FF8000, 32 KiB
    (emit-lit 1 #xFFF0001B) (emit-mcr-p15 1 6 6 0) ; Region 6: DTCM #xFFF00000, 16 KiB
    (emit-lit 1 #xFFFF001F) (emit-mcr-p15 1 6 7 0) ; Region 7: Boot9 #xFFFF0000, 64 KiB
    (emit-lit 1 #x53333333)                         ; Regions 0..6 RW(3), Region 7 Priv-RO(5)
    (emit-mcr-p15 1 5 0 2)                          ; Extended Data AP
    (emit-mcr-p15 1 5 0 3)                          ; Extended Inst AP
    (emit-lit 1 #x00052079)                         ; ITCM | DTCM | HIVECS | MPU
    (emit-mcr-p15 1 1 0 0)
    (emit-mrc-p15 2 1 0 0)
    (emit-str 2 11 #x14)    (emit-chk-reg 2 #x00052079)

    ;; Verify ITCM mirror (#x01FFA000 <-> #x00002000) & DTCM (#xFFF00000, #xFFF00100) R/W
    (emit-lit 1 #x01FFA000) (emit-lit 2 #x11017C0D) (emit-str 2 1 0)
    (emit-lit 1 #x00002000) (emit-ldr 2 1 0)
    (emit-str 2 11 #x18)    (emit-chk-reg 2 #x11017C0D)

    (emit-lit 1 #xFFF00000) (emit-lit 2 #x110D7C0D) (emit-str 2 1 0)
    (emit-ldr 2 1 0)
    (emit-str 2 11 #x1C)    (emit-chk-reg 2 #x110D7C0D)

    (emit-lit 2 #x110D7100) (emit-str 2 1 #x100)
    (emit-ldr 2 1 #x100)
    (emit-str 2 11 #x20)    (emit-chk-reg 2 #x110D7100)

    ;; Verify Boot9 RO (#xFFFF0040 == #xB0079110): write triggers live MPU RO DABT, Boot9 unmodified
    (emit-lit 1 #xFFFF0040)
    (emit-ldr 2 1 0)
    (emit-str 2 11 #x24)    (emit-chk-reg 2 #xB0079110)
    (emit-lit 1 #xFFFF0040)
    (emit-lit 3 #xBAD9B007)
    (emit-msr-cpsr-f-zero)
    (setq a9-dabt-pc *emit-pc*)
    (emit-str 3 1 0)                                ; MPU RO DABT -> skipped by a9-dabt-hdlr
    (emit-ldr 2 1 0)
    (emit-str 2 11 #x34)    (emit-chk-reg 2 #xB0079110)

    ;; Live ARM9 SWI #0x96 (+0x08 -> Boot9 trampoline -> a9-swi-hdlr)
    (emit-lit 0 #x09600000)
    (emit-msr-cpsr-f-zero)
    (setq a9-swi-pc *emit-pc*)
    (emit-swi #x96)
    (emit-str 0 11 #x48)    (emit-chk-reg 0 #x09600096)

    ;; Live ARM9 Thumb-1 helper via BLX (uses DTCM stack)
    (emit-lit 4 #xAAAA9999)
    (emit-lit 5 #x55556666)
    (emit-mov 0 #x49)
    (emit-mov 1 #x27)
    (emit-lit 2 (+ a9-thumb 1))
    (emit-blx-r 2)
    (emit-str 0 11 #x4C)    (emit-chk-reg 0 #x00031696)
    (emit-str 4 11 #x50)    (emit-chk-reg 4 #xAAAA9999)
    (emit-str 5 11 #x54)    (emit-chk-reg 5 #x55556666)
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x3F)
    (emit-str 2 11 #x58)    (emit-chk-reg 2 #x0000001F)

    ;; --- ARM9 Phase B: TIMER2 -> TIMER3 Cascade Overflow (IRQ9 #10/#11) ---
    (emit-lit 6 #x10003000)                         ; r6 = ARM9 Timer base
    (emit-lit 1 #x00000C00) (emit-str 1 10 #x00)    ; IRQ9_IE = bits 10 & 11
    (emit-lit 1 #x00C4FFFF) (emit-str 1 6 #x0C)     ; TIMER3: reload=#xFFFF, START|IRQ_EN|CASCADE
    (emit-lit 1 #x00C0FC00) (emit-str 1 6 #x08)     ; TIMER2: reload=#xFC00 (1024 cyc), START|IRQ_EN
    (emit-wfi)                                      ; wake on simultaneous TIMER2->TIMER3 overflow

    (emit-mov 1 0)
    (emit-str 1 6 #x08)                             ; stop TIMER2
    (emit-str 1 6 #x0C)                             ; stop TIMER3
    (emit-ldr 3 10 #x04)                            ; IRQ9_IF == #x00000C00
    (emit-str 3 11 #x5C)    (emit-str 3 10 #x04)    ; log & W1C ack IRQ9 #10/#11
    (emit-chk-reg 3 #x00000C00)

    ;; --- ARM9 Phase C: 2-Block (128-Byte) Hardware SHA-1 (#x1000A000, IRQ9 #21) ---
    (emit-lit 7 #x1000A000)                         ; r7 = ARM9 SHA1 base
    (emit-lit 1 #x00200000) (emit-str 1 10 #x00)    ; IRQ9_IE = bit 21 (SHA1)
    (emit-lit 1 #x0000002D) (emit-str 1 7 #x00)     ; SHA_CNT = MODE=2 (SHA-1) | OUT_BE | IRQ_EN | INIT
    (emit-lit 5 fcram-msg)                          ; r5 = FCRAM message (#x20010000)
    (emit-mov 6 32)                                 ; r6 = 32 words (128 bytes = 2 blocks)
    (setq a9-loop *emit-pc*)
    (emit-ldr-post 0 5 4)
    (emit-str 0 7 #x80)                             ; SHA_INFIFO = r0
    (emit-subs-imm 6 6 1)
    (emit-bne a9-loop)
    (emit-lit 1 #x0000002E) (emit-str 1 7 #x00)     ; SHA_CNT = FINAL -> IRQ9 #21

    (emit-ldr 3 10 #x04)                            ; IRQ9_IF == #x00200000
    (emit-str 3 11 #x60)    (emit-str 3 10 #x04)    ; log & W1C ack IRQ9 #21
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 7 #x04)     (emit-str 2 11 #x64)    ; SHA_BLKCNT == 3
    (emit-chk-reg 2 #x00000003)

    (emit-ldr 9 7 #x40)     (emit-str 9 11 #x68)    ; r9 = SHA-1 H0
    (emit-chk-reg 9 exp-h0)
    (emit-ldr 2 7 #x44)     (emit-str 2 11 #x6C)    ; SHA-1 H1
    (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 7 #x48)     (emit-str 2 11 #x70)    ; SHA-1 H2
    (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 7 #x4C)     (emit-str 2 11 #x74)    ; SHA-1 H3
    (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 7 #x50)     (emit-str 2 11 #x78)    ; SHA-1 H4
    (emit-chk-reg 2 exp-h4)
    (emit-str 8 11 #x7C)                            ; [log9+0x7C] = 0 on exact match

    ;; --- ARM9 Phase D: Reply with SHA-1 H0 + ACK (#x1100ACE9 ^ r8) over PXI9->11 + SPI #x50 ---
    (emit-lit 4 #x10008000)                         ; reload PXI9 base
    (emit-str 9 4 #x08)                             ; PXI_SEND9 word 0 = SHA-1 H0
    (emit-lit 2 exp-ack)
    (emit-eor 2 2 8)                                ; ACK ^ mismatch_diff
    (emit-str 2 4 #x08)                             ; PXI_SEND9 word 1 = ACK
    (emit-lit 1 #xA000B000) (emit-str 1 4 #x00)     ; PXI_SYNC9: IRQ_EN | SPI #x50 | sync #xB0
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; 14) Initialize all 5 CPUs in System mode (#xDF) with banked stacks
    (setf (arm-pc *arm11-0*) c0-base (arm-cpsr *arm11-0*) #xDF (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) c1-base (arm-cpsr *arm11-1*) #xDF (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) c2-base (arm-cpsr *arm11-2*) #xDF (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) c3-base (arm-cpsr *arm11-3*) #xDF (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    a9-base (arm-cpsr *arm9*)    #xDF (arm-halted *arm9*)    0)
    (arm-set-mode-r13 *arm11-0* +mode-usr+ #x1FFF2800)
    (arm-set-mode-r13 *arm11-0* +mode-svc+ #x1FFF2000)
    (arm-set-mode-r13 *arm11-0* +mode-und+ #x1FFF2400)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ #x1FFF3000)
    (arm-set-mode-r13 *arm9*    +mode-usr+ #xFFF03800)
    (arm-set-mode-r13 *arm9*    +mode-svc+ #xFFF03A00)
    (arm-set-mode-r13 *arm9*    +mode-abt+ #xFFF03C00)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; 15) Step live Quad-ARM11 + ARM9 + CEVA DSP execution with generous budget
    (dotimes (i 3000) (lle-step))

    ;; 16) Verify all 6 processors (4x ARM11 + ARM9 + CEVA DSP) completed & parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (if (= (- *lle-dsp-insns* insnsdsp-0) 24) 1 0) 1)
    (check-eq 4  (ceva-stop *dsp*) 1)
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
    (check-eq 15 (logand (arm-cpsr *arm11-0*) #x3F) #x1F)
    (check-eq 16 (logand (arm-cpsr *arm9*) #x3F) #x1F)
    (check-eq 17 (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)
    (check-eq 18 (aref (arm-cp15 *arm11-0*) +cp15-cpacr+) #x00F00000)
    (check-eq 19 (arm-fpexc *arm11-0*) #x40000000)

    ;; 17) Verify Quad-ARM11 TPIDR* Banking, Private Timer (PPI #x1D), Spinlock, & CLREX
    (check-eq 20 (lle-phys-read32 0 (+ shared #x0C)) 4)           ; tpidr_barrier == 4
    (dotimes (c 4)
      (let ((off (* c 4)))
        (declare (type u32 off))
        (check-eq (+ 21 c) (lle-phys-read32 0 (+ shared #x94 off)) c)
        (check-eq (+ 25 c) (lle-phys-read32 0 (+ shared #x54 off)) (logior #x11010000 c))
        (check-eq (+ 29 c) (lle-phys-read32 0 (+ shared #x64 off)) (logior #x11020000 c))
        (check-eq (+ 33 c) (lle-phys-read32 0 (+ shared #x74 off)) (logior #x11030000 c))
        (check-eq (+ 37 c) (lle-phys-read32 0 (+ shared #x84 off)) 0)
        (check-eq (+ 41 c) (lle-phys-read32 0 (+ shared #x34 off)) #x0000001D)
        (check-eq (+ 45 c) (lle-phys-read32 0 (+ shared #x44 off)) 0)
        (check-eq (+ 49 c) (lle-phys-read32 0 (+ shared #x14 off)) (logior #xC1E00000 c))
        (check-eq (+ 53 c) (lle-phys-read32 0 (+ shared #x24 off)) 1)))
    (check-eq 57 (arm-tpidrurw *arm11-0*) #x11010000)
    (check-eq 58 (arm-tpidrurw *arm11-1*) #x11010001)
    (check-eq 59 (arm-tpidrurw *arm11-2*) #x11010002)
    (check-eq 60 (arm-tpidrurw *arm11-3*) #x11010003)
    (check-eq 61 (lle-phys-read32 0 (+ shared #x00)) 0)           ; spinlock released
    (check-eq 62 (lle-phys-read32 0 (+ shared #x04)) 32)          ; lock_cnt == 32
    (check-eq 63 (lle-phys-read32 0 (+ shared #x08)) 80)          ; sum == 80
    (check-eq 64 (lle-phys-read32 0 (+ shared #x10)) 4)           ; done_cnt == 4

    ;; 18) Verify ARM11 Core 0 HIVECS (UND, SVC #0x66) + Thumb-1
    (check-eq 65 (lle-phys-read32 0 (+ log11 #x00)) #xE7F000F0)       ; UND opcode
    (check-eq 66 (lle-phys-read32 0 (+ log11 #x04)) #x000000DF)       ; UND SPSR
    (check-eq 67 (lle-phys-read32 0 (+ log11 #x08)) (+ a11-und-pc 4)) ; UND LR
    (check-eq 68 (lle-phys-read32 0 (+ log11 #x0C)) #x0000001B)       ; UND mode
    (check-eq 69 (lle-phys-read32 0 (+ log11 #x10)) #x00000066)       ; SVC #0x66 imm
    (check-eq 70 (lle-phys-read32 0 (+ log11 #x14)) #x000000DF)       ; SVC SPSR
    (check-eq 71 (lle-phys-read32 0 (+ log11 #x18)) (+ a11-svc-pc 4)) ; SVC LR
    (check-eq 72 (lle-phys-read32 0 (+ log11 #x1C)) #x00000013)       ; SVC mode
    (check-eq 73 (lle-phys-read32 0 (+ log11 #x20)) #x11050066)       ; SVC return r0
    (check-eq 74 (lle-phys-read32 0 (+ log11 #x24)) #x0009C566)       ; ARM11 Thumb-1 result
    (check-eq 75 (lle-phys-read32 0 (+ log11 #x28)) #xCAFE1111)       ; preserved r4
    (check-eq 76 (lle-phys-read32 0 (+ log11 #x2C)) #xBEEF2222)       ; preserved r5
    (check-eq 77 (lle-phys-read32 0 (+ log11 #x30)) #x0000001F)       ; post-Thumb CPSR

    ;; 19) Verify ARM11 Core 0 SIMD + SEL + USAD8/USADA8 + SMUAD/SMLAD
    (check-eq 78 (lle-phys-read32 0 (+ log11 #x34)) #x10008000)       ; UADD16
    (check-eq 79 (lle-phys-read32 0 (+ log11 #x38)) #x0000000C)       ; UADD16 GE
    (check-eq 80 (lle-phys-read32 0 (+ log11 #x3C)) #xD0007000)       ; USUB16
    (check-eq 81 (lle-phys-read32 0 (+ log11 #x40)) #x00000003)       ; USUB16 GE
    (check-eq 82 (lle-phys-read32 0 (+ log11 #x44)) #xAABB3344)       ; SEL (GE=#x3)
    (check-eq 83 (lle-phys-read32 0 (+ log11 #x48)) #x0020FFC0)       ; SSUB16
    (check-eq 84 (lle-phys-read32 0 (+ log11 #x4C)) #x0000000C)       ; SSUB16 GE
    (check-eq 85 (lle-phys-read32 0 (+ log11 #x50)) #x10902010)       ; UADD8
    (check-eq 86 (lle-phys-read32 0 (+ log11 #x54)) #x0000000B)       ; UADD8 GE
    (check-eq 87 (lle-phys-read32 0 (+ log11 #x58)) #xDE34BEEF)       ; SEL (GE=#xB)
    (check-eq 88 (lle-phys-read32 0 (+ log11 #x5C)) #x00000080)       ; USAD8
    (check-eq 89 (lle-phys-read32 0 (+ log11 #x60)) #x00001080)       ; USADA8
    (check-eq 90 (lle-phys-read32 0 (+ log11 #x64)) #x00000096)       ; SMUAD
    (check-eq 91 (lle-phys-read32 0 (+ log11 #x68)) #x0000047E)       ; SMLAD

    ;; 20) Verify ARM11 Core 0 Ext/Pack/Swap + STRD/LDRD + STMIA!/LDMDB!
    (check-eq 92  (lle-phys-read32 0 (+ log11 #x6C)) #xFFFF8056)      ; REVSH neg
    (check-eq 93  (lle-phys-read32 0 (+ log11 #x70)) #x0000127F)      ; REVSH pos
    (check-eq 94  (lle-phys-read32 0 (+ log11 #x74)) #xFF80007F)      ; SXTB16
    (check-eq 95  (lle-phys-read32 0 (+ log11 #x78)) #x0080007F)      ; UXTB16
    (check-eq 96  (lle-phys-read32 0 (+ log11 #x7C)) #x00000FF0)      ; SXTAB
    (check-eq 97  (lle-phys-read32 0 (+ log11 #x80)) #x000010F0)      ; UXTAB
    (check-eq 98  (lle-phys-read32 0 (+ log11 #x84)) #x0001FF80)      ; SXTAH
    (check-eq 99  (lle-phys-read32 0 (+ log11 #x88)) #x0002FF80)      ; UXTAH
    (check-eq 100 (lle-phys-read32 0 (+ log11 #x8C)) #xABCD8004)      ; PKHTB
    (check-eq 101 (lle-phys-read32 0 (+ log11 #x90)) #xCAFEBABE)      ; LDRD low
    (check-eq 102 (lle-phys-read32 0 (+ log11 #x94)) #x01234567)      ; LDRD high
    (check-eq 103 (lle-phys-read32 0 (+ log11 #x98)) #x1111AAAA)      ; LDMDB r2
    (check-eq 104 (lle-phys-read32 0 (+ log11 #x9C)) #x2222BBBB)      ; LDMDB r3
    (check-eq 105 (lle-phys-read32 0 (+ log11 #xA0)) #x3333CCCC)      ; LDMDB r4
    (check-eq 106 (lle-phys-read32 0 (+ log11 #xA4)) #x4444DDDD)      ; LDMDB r6
    (check-eq 107 (lle-phys-read32 0 (+ log11 #xA8)) (+ scratch11 #x20))

    ;; 21) Verify ARM11 Core 0 VFPv2 F32 + CEVA XpertTeak DSP (SPI #x4A)
    (check-eq 108 (lle-phys-read32 0 (+ log11 #xAC)) #x41820000)      ; VADD.F32
    (check-eq 109 (lle-phys-read32 0 (+ log11 #xB0)) #x410C0000)      ; VSUB.F32
    (check-eq 110 (lle-phys-read32 0 (+ log11 #xB4)) #x423B8000)      ; VMUL.F32
    (check-eq 111 (lle-phys-read32 0 (+ log11 #xB8)) #x40555555)      ; VDIV.F32
    (check-eq 112 (lle-phys-read32 0 (+ log11 #xBC)) #x42448000)      ; VMLA.F32
    (check-eq 113 (lle-phys-read32 0 (+ log11 #xC0)) #x3FB504F3)      ; VSQRT.F32
    (check-eq 114 (lle-phys-read32 0 (+ log11 #xC4)) #x20000000)      ; VCMP >
    (check-eq 115 (lle-phys-read32 0 (+ log11 #xC8)) #x80000000)      ; VCMP <
    (check-eq 116 (lle-phys-read32 0 (+ log11 #xCC)) #x60000000)      ; VCMP ==
    (check-eq 117 (lle-phys-read32 0 (+ log11 #xD0)) #xFFFFFFD6)      ; VCVT.S32.F32
    (check-eq 118 (lle-phys-read32 0 (+ log11 #xD4)) #x0000007B)      ; VCVT.U32.F32
    (check-eq 119 (lle-phys-read32 0 (+ log11 #xD8)) #x0000004A)      ; GICC_IAR == #x4A
    (check-eq 120 (lle-phys-read32 0 (+ log11 #xDC)) #x00001D24)      ; DSP_PSTS
    (check-eq 121 (lle-phys-read32 0 (+ log11 #xE0)) #x0000284D)      ; DSP_PREP0
    (check-eq 122 (lle-phys-read32 0 (+ log11 #xE4)) #x00001D74)      ; DSP_PREP1
    (check-eq 123 (lle-phys-read32 0 (+ log11 #xE8)) #x0000A88D)      ; DSP_PREP2
    (check-eq 124 (lle-phys-read32 0 (+ log11 #xEC)) #x0000284D)      ; Shared WRAM 0
    (check-eq 125 (lle-phys-read32 0 (+ log11 #xF0)) #x00001D74)      ; Shared WRAM 1
    (check-eq 126 (lle-phys-read32 0 (+ log11 #xF4)) #x0000A88D)      ; Shared WRAM 2

    ;; 22) Verify ARM946E-S MPU/ITCM/DTCM/Boot9 RO/SWI/Thumb-1 + TIMER2->3 + 2-Block SHA-1
    (check-eq 127 (lle-phys-read32 1 (+ log9 #x00)) #x00001000)       ; IRQ9_IF PXI_SYNC11
    (check-eq 128 (lle-phys-read32 1 (+ log9 #x04)) #x000000B0)       ; PXI_SYNC9 byte 0
    (check-eq 129 (lle-phys-read32 1 (+ log9 #x08)) 32)               ; lock_cnt
    (check-eq 130 (lle-phys-read32 1 (+ log9 #x0C)) 80)               ; sum
    (check-eq 131 (lle-phys-read32 1 (+ log9 #x10)) exp-a11-dig)      ; ARM11 digest
    (check-eq 132 (lle-phys-read32 1 (+ log9 #x14)) #x00052079)       ; ARM9 SCTLR
    (check-eq 133 (lle-phys-read32 1 (+ log9 #x18)) #x11017C0D)       ; ITCM mirror
    (check-eq 134 (lle-phys-read32 1 (+ log9 #x1C)) #x110D7C0D)       ; DTCM[0]
    (check-eq 135 (lle-phys-read32 1 (+ log9 #x20)) #x110D7100)       ; DTCM[+0x100]
    (check-eq 136 (lle-phys-read32 1 (+ log9 #x24)) #xB0079110)       ; Boot9 initial
    (check-eq 137 (lle-phys-read32 1 (+ log9 #x28)) #x00000017)       ; MPU RO DABT mode
    (check-eq 138 (lle-phys-read32 1 (+ log9 #x2C)) #x000000DF)       ; MPU RO DABT SPSR
    (check-eq 139 (lle-phys-read32 1 (+ log9 #x30)) (+ a9-dabt-pc 8)) ; MPU RO DABT LR
    (check-eq 140 (lle-phys-read32 1 (+ log9 #x34)) #xB0079110)       ; Boot9 unmodified
    (check-eq 141 (mem-read 32 (+ +boot9+ #x40) :le) #xB0079110)      ; Boot9 phys unmodified
    (check-eq 142 (lle-phys-read32 1 (+ log9 #x38)) #x00000096)       ; ARM9 SWI #0x96 imm
    (check-eq 143 (lle-phys-read32 1 (+ log9 #x3C)) #x000000DF)       ; ARM9 SWI SPSR
    (check-eq 144 (lle-phys-read32 1 (+ log9 #x40)) (+ a9-swi-pc 4))  ; ARM9 SWI LR
    (check-eq 145 (lle-phys-read32 1 (+ log9 #x44)) #x00000013)       ; ARM9 SWI mode
    (check-eq 146 (lle-phys-read32 1 (+ log9 #x48)) #x09600096)       ; ARM9 SWI r0
    (check-eq 147 (lle-phys-read32 1 (+ log9 #x4C)) #x00031696)       ; ARM9 Thumb-1 result
    (check-eq 148 (lle-phys-read32 1 (+ log9 #x50)) #xAAAA9999)       ; preserved r4
    (check-eq 149 (lle-phys-read32 1 (+ log9 #x54)) #x55556666)       ; preserved r5
    (check-eq 150 (lle-phys-read32 1 (+ log9 #x58)) #x0000001F)       ; post-Thumb CPSR
    (check-eq 151 (lle-phys-read32 1 (+ log9 #x5C)) #x00000C00)       ; IRQ9_IF TIMER2+3
    (check-eq 152 (lle-phys-read32 1 (+ log9 #x60)) #x00200000)       ; IRQ9_IF SHA1
    (check-eq 153 (lle-phys-read32 1 (+ log9 #x64)) #x00000003)       ; SHA_BLKCNT == 3
    (check-eq 154 (lle-phys-read32 1 (+ log9 #x68)) exp-h0)           ; SHA-1 H0
    (check-eq 155 (lle-phys-read32 1 (+ log9 #x6C)) exp-h1)           ; SHA-1 H1
    (check-eq 156 (lle-phys-read32 1 (+ log9 #x70)) exp-h2)           ; SHA-1 H2
    (check-eq 157 (lle-phys-read32 1 (+ log9 #x74)) exp-h3)           ; SHA-1 H3
    (check-eq 158 (lle-phys-read32 1 (+ log9 #x78)) exp-h4)           ; SHA-1 H4
    (check-eq 159 (lle-phys-read32 1 (+ log9 #x7C)) #x00000000)       ; ARM9 on-CPU diff == 0

    ;; 23) Verify ARM11 <-> ARM9 PXI Reply (GIC SPI #x50) & On-CPU Diff == 0
    (check-eq 160 (lle-phys-read32 0 (+ log11 #xF8))  exp-a11-dig)
    (check-eq 161 (lle-phys-read32 0 (+ log11 #xFC))  #x00000050)
    (check-eq 162 (lle-phys-read32 0 (+ log11 #x100)) #x000000B0)
    (check-eq 163 (lle-phys-read32 0 (+ log11 #x104)) exp-h0)
    (check-eq 164 (lle-phys-read32 0 (+ log11 #x108)) exp-ack)
    (check-eq 165 (lle-phys-read32 0 (+ log11 #x10C)) #x00000000)

    ;; 24) Verify Clean Final Hardware State
    (check-eq 166 *lle-fault* 0)
    (check-eq 167 (arm-irq-line *arm11-0*) 0)
    (check-eq 168 (arm-irq-line *arm11-1*) 0)
    (check-eq 169 (arm-irq-line *arm11-2*) 0)
    (check-eq 170 (arm-irq-line *arm11-3*) 0)
    (check-eq 171 (arm-irq-line *arm9*)    0)
    (check-eq 172 (lle-phys-read32 1 #x10001004) 0)                   ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 173 c) (lle-phys-read32 0 #x17E0010C) 1023))       ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 177 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-grand-milestone-batch110)
  (when (/= *fail* 0)
    (error "ctr_lle_live_grand_milestone_batch110 failed"))
  (say 0 "ctr_lle_live_grand_milestone_batch110: PASS")
  nil)

(main)
