;;;; live_arm11_simd_sel_vfp32_dsp_arm9_pxi_batch108.lisp - 3DS (CTR) LLE Batch 108:
;;;;   Live Triple-Processor ARM11 Core 0 ARMv6K Packed SIMD + CPSR.GE SEL + USAD8/USADA8 +
;;;;   SMUAD/SMLAD + VFPv2 Single-Precision (F32) Suite + CEVA XpertTeak DSP APBP/Shared WRAM
;;;;   (SPI #x4A) + ARM946E-S PXI Echo (SPI #x50) via lle-step:
;;;;   1) ARM11 Core 0 (#x1FF80000) executes live ARMv6K Packed SIMD + GE SEL + USAD8/USADA8 + SMUAD/SMLAD:
;;;;      - UADD16 (#xC0005000 + #x50003000 -> #x10008000, CPSR.GE=#xC).
;;;;      - USUB16 (#x2000A000 - #x50003000 -> #xD0007000, CPSR.GE=#x3),
;;;;        SEL    (#x11223344, #xAABBCCDD, GE=#x3 -> #xAABB3344).
;;;;      - SSUB16 (#x0010FFE0 - #xFFF00020 -> #x0020FFC0, CPSR.GE=#xC).
;;;;      - UADD8  (#xF040C020 + #x205060F0 -> #x10902010, CPSR.GE=#xB),
;;;;        SEL    (#xDEADBEEF, #x12345678, GE=#xB -> #xDE34BEEF).
;;;;      - USAD8  (#x80604020, #x70701050 -> #x00000080),
;;;;        USADA8 (#x80604020, #x70701050, #x00001000 -> #x00001080).
;;;;      - SMUAD  (#x000AFFF6, #x00140005 -> #x00000096),
;;;;        SMLAD  (#x000AFFF6, #x00140005, #x000003E8 -> #x0000047E).
;;;;   2) ARM11 Core 0 enables CPACR (#x00F00000) + FPEXC.EN=1 (#x40000000) and executes VFPv2 F32 suite:
;;;;      - VADD.F32 (12.5f + 3.75f = 16.25f = #x41820000),
;;;;        VSUB.F32 (12.5f - 3.75f = 8.75f  = #x410C0000),
;;;;        VMUL.F32 (12.5f * 3.75f = 46.875f = #x423B8000),
;;;;        VDIV.F32 (12.5f / 3.75f = 3.3333333f = #x40555555),
;;;;        VMLA.F32 (2.25f + 12.5f * 3.75f = 49.125f = #x42448000),
;;;;        VSQRT.F32 (sqrt(2.0f) = #x3FB504F3).
;;;;      - VCMP.F32 + VMRS APSR_nzcv, FPSCR for > (#x20000000), < (#x80000000), == (#x60000000).
;;;;      - VCVT.S32.F32 (-42.75f -> -42 = #xFFFFFFD6),
;;;;        VCVT.U32.F32 (123.75f -> 123 = #x0000007B).
;;;;   3) Live CEVA XpertTeak DSP executes a 24-instruction APBP + Shared WRAM compute round-trip,
;;;;      waking ARM11 Core 0 on GIC SPI #x4A and halting cleanly (ceva-stop == 1).
;;;;   4) ARM11 Core 0 sends the 32-bit XOR digest (#x24D1852C) of all SIMD + VFP32 + DSP outputs to
;;;;      ARM946E-S (#x08000000) over PXI11->9 + PXI_SYNC11 (IRQ9 #12); ARM9 echoes digest ^ #x1080ACE9
;;;;      (#x345129C5) back over PXI9->11 + PXI_SYNC9 (GIC SPI #x50).
;;;;   - Verifies clean final state: all 3 processors finished cleanly, *lle-fault* == 0,
;;;;     arm-irq-line == 0, IRQ9_IF == 0, GICC_IAR == 1023, ceva-stop == 1, and *lle-unmapped* == u0.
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
(declaim (type (simple-array u8 (92)) *dsp-b108-prog*))
(defparameter *dsp-b108-prog*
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

;;; VFPv2 Single-Precision (F32) Emitters (size=2 -> #xA)
(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12)))
  nil)

(defun emit-vmrs-apsr ()
  ;; VMRS APSR_nzcv, FPSCR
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

(defun test-live-arm11-simd-sel-vfp32-dsp-arm9-pxi-batch108 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insnsdsp-0 *lle-dsp-insns*)
        (a11-base #x1FF80000)
        (a11-lit  #x1FF80800)
        (log11    #x1FF81000)
        (a9-base  #x08000000)
        (a9-lit   #x08000400)
        (a9-log   #x08001000)
        (exp-dig  #x24D1852C)
        (exp-echo #x345129C5)
        (a11-park 0)
        (a9-park  0))
    (declare (type u64 u0 insnsdsp-0)
             (type u32 a11-base a11-lit log11 a9-base a9-lit a9-log exp-dig exp-echo a11-park a9-park))

    ;; 1) Enable GIC SPI #x4A (DSP APBP) and SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x4A 0)
    (gic-enable-core-id #x50 0)

    ;; 2) Zero AXI WRAM & ARM9 log regions, map Shared WRAM Data slot 0, load CEVA DSP code
    (dotimes (i 40)
      (lle-phys-write32 0 (+ log11 (* i 4)) 0))
    (dotimes (i 8)
      (lle-phys-write32 1 (+ a9-log (* i 4)) 0))
    (lle-write8 0 #x10140008 #x81) ; Shared WRAM Data slot 0 -> ARM11 (#x1FF40000)
    (dotimes (i 16)
      (lle-phys-write32 0 (+ #x1FF40020 (* i 4)) 0))
    (lle-write16 0 #x10103008 #x4003) ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)      ; DSP_PADR = 0
    (dotimes (i 46)
      (let ((w (logior (aref *dsp-b108-prog* (* i 2))
                       (ash (aref *dsp-b108-prog* (+ (* i 2) 1)) 8))))
        (declare (type u32 w))
        (lle-write16 0 #x10103000 w)))

    ;; 3) Assemble Live ARM11 Core 0 Program at #x1FF80000
    (setq *emit-arm9* 0 *emit-pc* a11-base *emit-lit* a11-lit)
    (emit-lit 11 log11)            ; r11 = AXI WRAM log base (#x1FF81000)
    (emit-lit 10 #x17E00100)       ; r10 = GICC base (#x17E00100)
    (emit-mov 8 0)                 ; r8  = on-CPU mismatch accumulator (must end 0)
    (emit-mov 9 0)                 ; r9  = live XOR digest of SIMD + VFP32 + DSP outputs

    ;; --- Phase 1: ARMv6K Packed SIMD + CPSR.GE SEL + USAD8/USADA8 + SMUAD/SMLAD ---
    ;; 1.1) UADD16: #xC0005000 + #x50003000 -> #x10008000, CPSR.GE = #xC
    (emit-lit 0 #xC0005000) (emit-lit 1 #x50003000)
    (emit-uadd16 2 0 1)
    (emit-str 2 11 #x00) (emit-eor 9 9 2) (emit-chk-reg 2 #x10008000)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x04) (emit-chk-reg 3 #x0000000C)

    ;; 1.2) USUB16: #x2000A000 - #x50003000 -> #xD0007000, CPSR.GE = #x3 -> SEL
    (emit-lit 0 #x2000A000) (emit-lit 1 #x50003000)
    (emit-usub16 2 0 1)
    (emit-str 2 11 #x08) (emit-eor 9 9 2) (emit-chk-reg 2 #xD0007000)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x0C) (emit-chk-reg 3 #x00000003)

    (emit-lit 0 #x11223344) (emit-lit 1 #xAABBCCDD)
    (emit-sel 2 0 1)               ; GE=0b0011 -> #xAABB3344
    (emit-str 2 11 #x10) (emit-eor 9 9 2) (emit-chk-reg 2 #xAABB3344)

    ;; 1.3) SSUB16: #x0010FFE0 - #xFFF00020 -> #x0020FFC0, CPSR.GE = #xC
    (emit-lit 0 #x0010FFE0) (emit-lit 1 #xFFF00020)
    (emit-ssub16 2 0 1)
    (emit-str 2 11 #x14) (emit-eor 9 9 2) (emit-chk-reg 2 #x0020FFC0)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x18) (emit-chk-reg 3 #x0000000C)

    ;; 1.4) UADD8: #xF040C020 + #x205060F0 -> #x10902010, CPSR.GE = #xB -> SEL
    (emit-lit 0 #xF040C020) (emit-lit 1 #x205060F0)
    (emit-uadd8 2 0 1)
    (emit-str 2 11 #x1C) (emit-eor 9 9 2) (emit-chk-reg 2 #x10902010)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x20) (emit-chk-reg 3 #x0000000B)

    (emit-lit 0 #xDEADBEEF) (emit-lit 1 #x12345678)
    (emit-sel 2 0 1)               ; GE=0b1011 -> #xDE34BEEF
    (emit-str 2 11 #x24) (emit-eor 9 9 2) (emit-chk-reg 2 #xDE34BEEF)

    ;; 1.5) USAD8 & USADA8
    (emit-lit 0 #x80604020) (emit-lit 1 #x70701050)
    (emit-usad8 2 0 1)             ; 16 + 16 + 48 + 48 = 128 (#x80)
    (emit-str 2 11 #x28) (emit-eor 9 9 2) (emit-chk-reg 2 #x00000080)

    (emit-lit 0 #x80604020) (emit-lit 1 #x70701050) (emit-lit 3 #x00001000)
    (emit-usada8 2 0 1 3)          ; #x1000 + #x80 = #x1080
    (emit-str 2 11 #x2C) (emit-eor 9 9 2) (emit-chk-reg 2 #x00001080)

    ;; 1.6) SMUAD & SMLAD
    (emit-lit 0 #x000AFFF6) (emit-lit 1 #x00140005)
    (emit-smuad 2 0 1)             ; (-10)*5 + 10*20 = 150 (#x96)
    (emit-str 2 11 #x30) (emit-eor 9 9 2) (emit-chk-reg 2 #x00000096)

    (emit-lit 0 #x000AFFF6) (emit-lit 1 #x00140005) (emit-lit 3 #x000003E8)
    (emit-smlad 2 0 1 3)           ; 150 + 1000 = 1150 (#x47E)
    (emit-str 2 11 #x34) (emit-eor 9 9 2) (emit-chk-reg 2 #x0000047E)

    ;; --- Phase 2: VFPv2 Single-Precision (F32) Suite ---
    ;; Enable CPACR (CP10/CP11 full access = #x00F00000) + FPEXC.EN = 1 (#x40000000)
    (emit-lit 0 #x00F00000)
    (emit-mcr-p15 0 1 0 2)         ; CPACR
    (emit-lit 0 #x40000000)
    (emit-vmsr-fpexc 0)            ; FPEXC.EN = 1

    ;; Load s0 = 12.5f (#x41480000), s1 = 3.75f (#x40700000)
    (emit-lit 0 #x41480000) (emit-vmov-s-from-r 0 0)
    (emit-lit 1 #x40700000) (emit-vmov-s-from-r 1 1)

    ;; VADD.F32: s2 = 12.5f + 3.75f = 16.25f (#x41820000)
    (emit-vadd-f32 2 0 1) (emit-vmov-r-from-s 2 2)
    (emit-str 2 11 #x38) (emit-eor 9 9 2) (emit-chk-reg 2 #x41820000)

    ;; VSUB.F32: s3 = 12.5f - 3.75f = 8.75f (#x410C0000)
    (emit-vsub-f32 3 0 1) (emit-vmov-r-from-s 2 3)
    (emit-str 2 11 #x3C) (emit-eor 9 9 2) (emit-chk-reg 2 #x410C0000)

    ;; VMUL.F32: s4 = 12.5f * 3.75f = 46.875f (#x423B8000)
    (emit-vmul-f32 4 0 1) (emit-vmov-r-from-s 2 4)
    (emit-str 2 11 #x40) (emit-eor 9 9 2) (emit-chk-reg 2 #x423B8000)

    ;; VDIV.F32: s5 = 12.5f / 3.75f = 3.3333333f (#x40555555)
    (emit-vdiv-f32 5 0 1) (emit-vmov-r-from-s 2 5)
    (emit-str 2 11 #x44) (emit-eor 9 9 2) (emit-chk-reg 2 #x40555555)

    ;; VMLA.F32: s6 = 2.25f (#x40100000) + (12.5f * 3.75f) = 49.125f (#x42448000)
    (emit-lit 0 #x40100000) (emit-vmov-s-from-r 6 0)
    (emit-vmla-f32 6 0 1) (emit-vmov-r-from-s 2 6)
    (emit-str 2 11 #x48) (emit-eor 9 9 2) (emit-chk-reg 2 #x42448000)

    ;; VSQRT.F32: s7 = sqrt(2.0f) (#x40000000 -> #x3FB504F3)
    (emit-lit 0 #x40000000) (emit-vmov-s-from-r 7 0)
    (emit-vsqrt-f32 7 7) (emit-vmov-r-from-s 2 7)
    (emit-str 2 11 #x4C) (emit-eor 9 9 2) (emit-chk-reg 2 #x3FB504F3)

    ;; VCMP.F32 + VMRS APSR_nzcv, FPSCR: >, <, ==
    (emit-lit 6 #xF0000000)
    (emit-vcmp-f32 2 3) (emit-vmrs-apsr) (emit-mrs-cpsr 2) (emit-and 2 2 6)
    (emit-str 2 11 #x50) (emit-chk-reg 2 #x20000000)

    (emit-vcmp-f32 3 2) (emit-vmrs-apsr) (emit-mrs-cpsr 2) (emit-and 2 2 6)
    (emit-str 2 11 #x54) (emit-chk-reg 2 #x80000000)

    (emit-vcmp-f32 2 2) (emit-vmrs-apsr) (emit-mrs-cpsr 2) (emit-and 2 2 6)
    (emit-str 2 11 #x58) (emit-chk-reg 2 #x60000000)

    ;; VCVT.S32.F32: s9 = (s32)(-42.75f = #xC22B0000) = -42 (#xFFFFFFD6)
    (emit-lit 0 #xC22B0000) (emit-vmov-s-from-r 8 0)
    (emit-vcvt-s32-f32 9 8) (emit-vmov-r-from-s 2 9)
    (emit-str 2 11 #x5C) (emit-eor 9 9 2) (emit-chk-reg 2 #xFFFFFFD6)

    ;; VCVT.U32.F32: s11 = (u32)(123.75f = #x42F78000) = 123 (#x0000007B)
    (emit-lit 0 #x42F78000) (emit-vmov-s-from-r 10 0)
    (emit-vcvt-u32-f32 11 10) (emit-vmov-r-from-s 2 11)
    (emit-str 2 11 #x60) (emit-eor 9 9 2) (emit-chk-reg 2 #x0000007B)

    ;; --- Phase 3: Live CEVA XpertTeak DSP APBP + Shared WRAM Compute (SPI #x4A) ---
    (emit-lit 5 #x1FF40000)
    (emit-lit 1 #x00002108) (emit-strh 1 5 #x20)    ; DMEM[#x0010] = #x2108
    (emit-lit 1 #x00000345) (emit-strh 1 5 #x22)    ; DMEM[#x0011] = #x0345
    (emit-lit 1 #x000000B7) (emit-strh 1 5 #x24)    ; DMEM[#x0012] = #x00B7

    (emit-lit 4 #x10103000)
    (emit-lit 1 #x0000A801) (emit-strh 1 4 #x20)    ; DSP_PCOM0 = #xA801
    (emit-lit 1 #x00000400) (emit-strh 1 4 #x28)    ; DSP_PCOM1 = #x0400
    (emit-lit 1 #x0000006C) (emit-strh 1 4 #x30)    ; DSP_PCOM2 = #x006C
    (emit-mov 1 #x07)       (emit-strh 1 4 #x10)    ; DSP_PSEM  = #x0007
    (emit-lit 1 #x0000FFFB) (emit-strh 1 4 #x14)    ; DSP_PMASK = unmask DSP_SEM bit 2
    (emit-lit 1 #x00000E02) (emit-strh 1 4 #x08)    ; DSP_PCFG  = release reset + REP0..2 IRQ_EN
    (emit-wfi)                                      ; wake on live CEVA DSP doorbell -> SPI #x4A

    (emit-ldr 3 10 #x0C)    (emit-str 3 11 #x64)    ; GICC_IAR == #x4A
    (emit-chk-reg 3 #x0000004A)
    (emit-ldrh 2 4 #x0C)    (emit-str 2 11 #x68)    ; DSP_PSTS == #x1D24
    (emit-chk-reg 2 #x00001D24)
    (emit-ldrh 2 4 #x24)    (emit-str 2 11 #x6C)    ; DSP_PREP0 == #x284D
    (emit-eor 9 9 2)        (emit-chk-reg 2 #x0000284D)
    (emit-ldrh 2 4 #x2C)    (emit-str 2 11 #x70)    ; DSP_PREP1 == #x1D74
    (emit-eor 9 9 2)        (emit-chk-reg 2 #x00001D74)
    (emit-ldrh 2 4 #x34)    (emit-str 2 11 #x74)    ; DSP_PREP2 == #xA88D
    (emit-eor 9 9 2)        (emit-chk-reg 2 #x0000A88D)
    (emit-mov 1 #x04)       (emit-strh 1 4 #x18)    ; DSP_PCLEAR bit 2 -> deassert SPI #x4A
    (emit-str 3 10 #x10)                            ; GICC_EOIR = #x4A

    (emit-ldrh 2 5 #x40)    (emit-str 2 11 #x78)    ; Shared WRAM #x1FF40040 == #x284D
    (emit-chk-reg 2 #x0000284D)
    (emit-ldrh 2 5 #x42)    (emit-str 2 11 #x7C)    ; Shared WRAM #x1FF40042 == #x1D74
    (emit-chk-reg 2 #x00001D74)
    (emit-ldrh 2 5 #x44)    (emit-str 2 11 #x80)    ; Shared WRAM #x1FF40044 == #xA88D
    (emit-chk-reg 2 #x0000A88D)

    ;; --- Phase 4: Send XOR digest to ARM9 over PXI11->9 + PXI_SYNC11 & verify ARM9 Echo ---
    (emit-str 9 11 #x84)                            ; [log11+0x84] = digest (#x24D1852C)
    (emit-chk-reg 9 exp-dig)
    (emit-lit 4 #x10163000)                         ; r4 = PXI11 base
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)     ; PXI_CNT11 FIFO enable
    (emit-str 9 4 #x08)                             ; PXI_SEND11 word 0 = digest
    (emit-lit 0 #xA000A800) (emit-str 0 4 #x00)     ; PXI_SYNC11: IRQ_EN | ARM9 IRQ 12 | sync #xA8
    (emit-wfi)                                      ; wake on ARM9 PXI_SYNC9 -> GIC SPI #x50

    (emit-ldr 3 10 #x0C)    (emit-str 3 10 #x10)    ; GICC_IAR == #x50, GICC_EOIR = #x50
    (emit-str 3 11 #x88)    (emit-chk-reg 3 #x00000050)
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #x8C)    ; PXI_SYNC11 byte 0 == #xA8
    (emit-chk-reg 2 #x000000A8)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x90)    ; PXI_RECV11 word 0 = ARM9 echo (#x345129C5)
    (emit-chk-reg 2 exp-echo)
    (emit-str 8 11 #x94)                            ; [log11+0x94] = 0 on exact bit-for-bit match
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; 4) Assemble Live ARM946E-S Program at #x08000000
    (setq *emit-arm9* 1 *emit-pc* a9-base *emit-lit* a9-lit)
    (emit-lit 4  #x10008000)                        ; r4  = PXI9 base
    (emit-lit 10 #x10001000)                        ; r10 = IRQ9 base
    (emit-lit 11 a9-log)                            ; r11 = a9-log (#x08001000)
    (emit-lit 1 #x00001000) (emit-str 1 10 #x00)    ; IRQ9_IE = bit 12 (PXI_SYNC11)
    (emit-lit 1 #x00008000) (emit-str 1 4 #x04)     ; PXI_CNT9 FIFO enable
    (emit-lit 1 #x80000000) (emit-str 1 4 #x00)     ; PXI_SYNC9 IRQ_EN
    (emit-wfi)                                      ; wake on ARM11 PXI_SYNC11 -> IRQ9 #12

    (emit-ldr 3 10 #x04)                            ; IRQ9_IF -> #x00001000
    (emit-str 3 11 #x00)    (emit-str 3 10 #x04)    ; log & W1C ack IRQ9 #12
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #x04)    ; PXI_SYNC9 byte 0 == #xA8
    (emit-ldr 5 4 #x0C)     (emit-str 5 11 #x08)    ; PXI_RECV9 word 0 = digest (#x24D1852C)
    (emit-lit 6 #x1080ACE9)
    (emit-eor 7 5 6)        (emit-str 7 11 #x0C)    ; echo = digest ^ #x1080ACE9 (#x345129C5)
    (emit-str 7 4 #x08)                             ; PXI_SEND9 word 0 = echo
    (emit-lit 1 #xA000A800) (emit-str 1 4 #x00)     ; PXI_SYNC9: IRQ_EN | SPI #x50 | sync #xA8
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; 5) Launch ARM11 Core 0 + ARM946E-S live (CEVA DSP releases from reset on ARM11 Phase 3)
    (setf (arm-pc *arm11-0*) a11-base (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm9*)    a9-base  (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    0)
    (setq *bus-master* 0)

    ;; Step live triple-processor execution until all 3 finish cleanly
    (dotimes (i 1200) (lle-step))

    ;; 6) Verify all 3 processors completed cleanly + VFPv2 CPACR & FPEXC state
    (check-eq 1  (arm-pc *arm11-0*) a11-park)
    (check-eq 2  (arm-halted *arm11-0*) 0)
    (check-eq 3  (arm-pc *arm9*) a9-park)
    (check-eq 4  (arm-halted *arm9*) 0)
    (check-eq 5  (ceva-stop *dsp*) 1)
    (check-eq 6  (if (= (- *lle-dsp-insns* insnsdsp-0) 24) 1 0) 1)
    (check-eq 7  (aref (arm-cp15 *arm11-0*) +cp15-cpacr+) #x00F00000)
    (check-eq 8  (arm-fpexc *arm11-0*) #x40000000)

    ;; 7) Verify Phase 1: ARMv6K Packed SIMD + CPSR.GE SEL + USAD8/USADA8 + SMUAD/SMLAD
    (check-eq 9  (lle-phys-read32 0 (+ log11 #x00)) #x10008000) ; UADD16
    (check-eq 10 (lle-phys-read32 0 (+ log11 #x04)) #x0000000C) ; UADD16 GE
    (check-eq 11 (lle-phys-read32 0 (+ log11 #x08)) #xD0007000) ; USUB16
    (check-eq 12 (lle-phys-read32 0 (+ log11 #x0C)) #x00000003) ; USUB16 GE
    (check-eq 13 (lle-phys-read32 0 (+ log11 #x10)) #xAABB3344) ; SEL (GE=#x3)
    (check-eq 14 (lle-phys-read32 0 (+ log11 #x14)) #x0020FFC0) ; SSUB16
    (check-eq 15 (lle-phys-read32 0 (+ log11 #x18)) #x0000000C) ; SSUB16 GE
    (check-eq 16 (lle-phys-read32 0 (+ log11 #x1C)) #x10902010) ; UADD8
    (check-eq 17 (lle-phys-read32 0 (+ log11 #x20)) #x0000000B) ; UADD8 GE
    (check-eq 18 (lle-phys-read32 0 (+ log11 #x24)) #xDE34BEEF) ; SEL (GE=#xB)
    (check-eq 19 (lle-phys-read32 0 (+ log11 #x28)) #x00000080) ; USAD8
    (check-eq 20 (lle-phys-read32 0 (+ log11 #x2C)) #x00001080) ; USADA8
    (check-eq 21 (lle-phys-read32 0 (+ log11 #x30)) #x00000096) ; SMUAD
    (check-eq 22 (lle-phys-read32 0 (+ log11 #x34)) #x0000047E) ; SMLAD

    ;; 8) Verify Phase 2: VFPv2 Single-Precision (F32) Suite
    (check-eq 23 (lle-phys-read32 0 (+ log11 #x38)) #x41820000) ; VADD.F32 (16.25f)
    (check-eq 24 (lle-phys-read32 0 (+ log11 #x3C)) #x410C0000) ; VSUB.F32 (8.75f)
    (check-eq 25 (lle-phys-read32 0 (+ log11 #x40)) #x423B8000) ; VMUL.F32 (46.875f)
    (check-eq 26 (lle-phys-read32 0 (+ log11 #x44)) #x40555555) ; VDIV.F32 (3.3333333f)
    (check-eq 27 (lle-phys-read32 0 (+ log11 #x48)) #x42448000) ; VMLA.F32 (49.125f)
    (check-eq 28 (lle-phys-read32 0 (+ log11 #x4C)) #x3FB504F3) ; VSQRT.F32 (sqrt(2.0f))
    (check-eq 29 (lle-phys-read32 0 (+ log11 #x50)) #x20000000) ; VCMP.F32 >
    (check-eq 30 (lle-phys-read32 0 (+ log11 #x54)) #x80000000) ; VCMP.F32 <
    (check-eq 31 (lle-phys-read32 0 (+ log11 #x58)) #x60000000) ; VCMP.F32 ==
    (check-eq 32 (lle-phys-read32 0 (+ log11 #x5C)) #xFFFFFFD6) ; VCVT.S32.F32 (-42)
    (check-eq 33 (lle-phys-read32 0 (+ log11 #x60)) #x0000007B) ; VCVT.U32.F32 (123)

    ;; 9) Verify Phase 3: Live CEVA XpertTeak DSP APBP + Shared WRAM Compute
    (check-eq 34 (lle-phys-read32 0 (+ log11 #x64)) #x0000004A) ; GICC_IAR == #x4A
    (check-eq 35 (lle-phys-read32 0 (+ log11 #x68)) #x00001D24) ; DSP_PSTS
    (check-eq 36 (lle-phys-read32 0 (+ log11 #x6C)) #x0000284D) ; DSP_PREP0
    (check-eq 37 (lle-phys-read32 0 (+ log11 #x70)) #x00001D74) ; DSP_PREP1
    (check-eq 38 (lle-phys-read32 0 (+ log11 #x74)) #x0000A88D) ; DSP_PREP2
    (check-eq 39 (lle-phys-read32 0 (+ log11 #x78)) #x0000284D) ; Shared WRAM #x1FF40040 (on-CPU)
    (check-eq 40 (lle-phys-read32 0 (+ log11 #x7C)) #x00001D74) ; Shared WRAM #x1FF40042 (on-CPU)
    (check-eq 41 (lle-phys-read32 0 (+ log11 #x80)) #x0000A88D) ; Shared WRAM #x1FF40044 (on-CPU)
    (check-eq 42 (lle-phys-read16 0 #x1FF40040)      #x284D)     ; Shared WRAM phys readback 0
    (check-eq 43 (lle-phys-read16 0 #x1FF40042)      #x1D74)     ; Shared WRAM phys readback 1
    (check-eq 44 (lle-phys-read16 0 #x1FF40044)      #xA88D)     ; Shared WRAM phys readback 2

    ;; 10) Verify Phase 4: ARM11 <-> ARM9 PXI Digest & Echo (SPI #x50)
    (check-eq 45 (lle-phys-read32 0 (+ log11 #x84)) exp-dig)    ; ARM11 XOR digest
    (check-eq 46 (lle-phys-read32 0 (+ log11 #x88)) #x00000050) ; GICC_IAR == #x50
    (check-eq 47 (lle-phys-read32 0 (+ log11 #x8C)) #x000000A8) ; PXI_SYNC11 byte 0
    (check-eq 48 (lle-phys-read32 0 (+ log11 #x90)) exp-echo)   ; ARM11 received echo
    (check-eq 49 (lle-phys-read32 0 (+ log11 #x94)) #x00000000) ; On-CPU mismatch accumulator == 0
    (check-eq 50 (lle-phys-read32 1 (+ a9-log #x00)) #x00001000) ; ARM9 IRQ9_IF == #x1000
    (check-eq 51 (lle-phys-read32 1 (+ a9-log #x04)) #x000000A8) ; ARM9 PXI_SYNC9 byte 0
    (check-eq 52 (lle-phys-read32 1 (+ a9-log #x08)) exp-dig)    ; ARM9 received digest
    (check-eq 53 (lle-phys-read32 1 (+ a9-log #x0C)) exp-echo)   ; ARM9 computed echo

    ;; 11) Clean final hardware state: zero faults, zero pending IRQs, IRQ9_IF == 0, GICC_IAR == 1023
    (check-eq 54 *lle-fault* 0)
    (check-eq 55 (arm-irq-line *arm11-0*) 0)
    (check-eq 56 (arm-irq-line *arm9*) 0)
    (check-eq 57 (lle-phys-read32 1 #x10001004) 0)               ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 58 (lle-phys-read32 0 #x17E0010C) 1023)            ; GICC_IAR == 1023
    (check-eq 59 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-simd-sel-vfp32-dsp-arm9-pxi-batch108)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm11_simd_sel_vfp32_dsp_arm9_pxi_batch108 failed"))
  (say 0 "ctr_lle_live_arm11_simd_sel_vfp32_dsp_arm9_pxi_batch108: PASS")
  nil)

(main)
