;;;; live_arm11_armv6k_wdog_dsp_batch96.lisp - 3DS (CTR) LLE Batch 96:
;;;;   Live ARM11 Core 0 ARMv6K Media/SIMD/Bitfield/Saturating Instructions +
;;;;   ARM11 MPCore Watchdog Timer (#x17E00620, Timer mode, PPI #x1E) +
;;;;   Live CEVA XpertTeak DSP Multi-Word APBP & Shared WRAM Compute Round-Trip (SPI #x4A):
;;;;   1) ARM11 Core 0 (#x1FF80000) executes live ARMv6K media/SIMD/saturating/bit-manipulation suite:
;;;;      - QADD (#x60000000 + #x50000000 -> #x7FFFFFFF, CPSR.Q=1), MSR CPSR_f,#0 clears CPSR.Q,
;;;;        QSUB (#x80000010 - #x00000100 -> #x80000000, CPSR.Q=1).
;;;;      - SADD16 (#xFF001234 + #x00802345 -> #xFF803579, CPSR.GE=#x3),
;;;;        UADD8  (#xF0804010 + #x209030FF -> #x1010700F, CPSR.GE=#xD).
;;;;      - UXTB (#xA5B6C7D8 ROR #8 -> #x000000C7), SXTH (#x805A1234 ROR #16 -> #xFFFF805A),
;;;;        REV (#x12345678 -> #x78563412), REV16 (#x12345678 -> #x34127856),
;;;;        CLZ (#x00018000 -> 15), PKHBT (#xDEAD1234, #x0000ABCD LSL #16 -> #xABCD1234).
;;;;      - SSAT #12 (#x00005000 ASR #2 -> #x000007FF, CPSR.Q=1),
;;;;        USAT #8  (#xFFFFFFE0 -> 0; #x00000090 LSL #1 -> #x000000FF).
;;;;      - SMULBB (#x1234FFF0, #x56780100 -> #xFFFFF000),
;;;;        SMLABB (#x0000012C, #x0000FFE0, #x00002710 -> #x00000190).
;;;;   2) ARM11 Core 0 arms MPCore Watchdog (#x17E00620) in Timer mode (LOAD=#x100, CTL=5 one-shot+IRQ),
;;;;      halts in WFI, wakes on GIC PPI #x1E (30), acks GICC_IAR (#x1E), verifies WDOG_ISR==1 &
;;;;      WDOG_RST==0, clears WDOG_ISR (#x17E0062C), disables WDOG_CTL, and writes GICC_EOIR.
;;;;   3) Live CEVA XpertTeak DSP executes a 24-instruction multi-word APBP (CMD0..2 -> REP0..2) +
;;;;      Shared WRAM (#x1FF40020..#x1FF40024 -> #x1FF40040..#x1FF40044) compute round-trip,
;;;;      waking ARM11 Core 0 on GIC SPI #x4A; ARM11 verifies all results on-CPU and parks cleanly.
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
(declaim (type (simple-array u8 (92)) *dsp-b96-prog*))
(defparameter *dsp-b96-prog*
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

(defun emit-msr-cpsr-f-zero ()
  ;; MSR CPSR_f, #0 (clears N, Z, C, V, Q flags)
  (emit-w #xE328F000)
  nil)

(defun emit-wfi ()
  (emit-w #xE320F003)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

;;; ARMv6K Media / SIMD / Saturating / Bit-Manipulation Emitters
(defun emit-qadd (rd rm rn)
  (declare (type u32 rd rm rn))
  (emit-w (logior #xE1000050 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-qsub (rd rm rn)
  (declare (type u32 rd rm rn))
  (emit-w (logior #xE1200050 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-sadd16 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE6100F10 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-uadd8 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE6500F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-uxtb (rd rm rot)
  (declare (type u32 rd rm rot))
  (emit-w (logior #xE6EF0070 (ash (logand rd #xF) 12) (ash (logand rot 3) 10) (logand rm #xF)))
  nil)

(defun emit-sxth (rd rm rot)
  (declare (type u32 rd rm rot))
  (emit-w (logior #xE6BF0070 (ash (logand rd #xF) 12) (ash (logand rot 3) 10) (logand rm #xF)))
  nil)

(defun emit-rev (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE6BF0F30 (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-rev16 (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE6BF0FB0 (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-clz (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE16F0F10 (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-pkhbt (rd rn rm imm5)
  (declare (type u32 rd rn rm imm5))
  (emit-w (logior #xE6800010
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand imm5 #x1F) 7)
                  (logand rm #xF)))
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

(defun emit-usat (rd sat-imm rn sh imm5)
  (declare (type u32 rd sat-imm rn sh imm5))
  (emit-w (logior #xE6E00010
                  (ash (logand sat-imm #x1F) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand imm5 #x1F) 7)
                  (ash (logand sh 1) 6)
                  (logand rn #xF)))
  nil)

(defun emit-smulbb (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1600080
                  (ash (logand rd #xF) 16)
                  (ash (logand rm #xF) 8)
                  (logand rn #xF)))
  nil)

(defun emit-smlabb (rd rn rm ra)
  (declare (type u32 rd rn rm ra))
  (emit-w (logior #xE1000080
                  (ash (logand rd #xF) 16)
                  (ash (logand ra #xF) 12)
                  (ash (logand rm #xF) 8)
                  (logand rn #xF)))
  nil)

(defun emit-chk-reg (reg exp-val)
  "XOR REG against EXP-VAL into r1 and OR into mismatch accumulator r8."
  (declare (type u32 reg exp-val))
  (emit-lit 0 exp-val)
  (emit-eor 1 reg 0)
  (emit-orr 8 8 1)
  nil)

(defun test-live-arm11-armv6k-wdog-dsp-batch96 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insnsdsp-0 *lle-dsp-insns*)
        (a11-base #x1FF80000)
        (a11-lit  #x1FF80600)
        (log11    #x1FF81000)
        (a11-park 0))
    (declare (type u64 u0 insnsdsp-0)
             (type u32 a11-base a11-lit log11 a11-park))

    ;; 1) Enable GIC PPI #x1E (30: MPCore Watchdog Timer) and SPI #x4A (74: DSP APBP) on Core 0
    (gic-enable-core-id 30 0)
    (gic-enable-core-id #x4A 0)

    ;; 2) Zero AXI WRAM log region, map Shared WRAM Data slot 0 (#x1FF40000), load CEVA DSP code
    (dotimes (i 40)
      (lle-phys-write32 0 (+ log11 (* i 4)) 0))
    (lle-write8 0 #x10140008 #x81) ; Shared WRAM Data slot 0 -> ARM11 (#x1FF40000)
    (dotimes (i 16)
      (lle-phys-write32 0 (+ #x1FF40020 (* i 4)) 0))
    (lle-write16 0 #x10103008 #x4003) ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)      ; DSP_PADR = 0
    (dotimes (i 46)
      (let ((w (logior (aref *dsp-b96-prog* (* i 2))
                       (ash (aref *dsp-b96-prog* (+ (* i 2) 1)) 8))))
        (declare (type u32 w))
        (lle-write16 0 #x10103000 w)))

    ;; 3) Assemble Live ARM11 Core 0 Program at #x1FF80000
    (setq *emit-arm9* 0 *emit-pc* a11-base *emit-lit* a11-lit)
    (emit-lit 11 log11)            ; r11 = AXI WRAM log base (#x1FF81000)
    (emit-lit 10 #x17E00100)       ; r10 = GICC base (#x17E00100)
    (emit-lit 9  #x08000000)       ; r9  = CPSR.Q mask (bit 27)
    (emit-mov 8 0)                 ; r8  = on-CPU mismatch accumulator (must end 0)

    ;; --- Phase 1: ARMv6K Media / SIMD / Saturating / Bit-Manipulation Suite ---
    ;; 1.1) QADD (positive saturation -> #x7FFFFFFF, CPSR.Q=1) + clear Q + QSUB (#x80000000, CPSR.Q=1)
    (emit-msr-cpsr-f-zero)
    (emit-lit 0 #x60000000) (emit-lit 1 #x50000000)
    (emit-qadd 2 0 1)              ; r2 = #x7FFFFFFF, Q=1
    (emit-str 2 11 #x00)
    (emit-chk-reg 2 #x7FFFFFFF)
    (emit-mrs-cpsr 3) (emit-and 3 3 9)
    (emit-str 3 11 #x04)           ; CPSR.Q == #x08000000
    (emit-chk-reg 3 #x08000000)

    (emit-msr-cpsr-f-zero)
    (emit-mrs-cpsr 3) (emit-and 3 3 9)
    (emit-str 3 11 #x08)           ; CPSR.Q cleared == 0
    (emit-chk-reg 3 #x00000000)

    (emit-lit 0 #x80000010) (emit-lit 1 #x00000100)
    (emit-qsub 2 0 1)              ; r2 = #x80000000, Q=1
    (emit-str 2 11 #x0C)
    (emit-chk-reg 2 #x80000000)
    (emit-mrs-cpsr 3) (emit-and 3 3 9)
    (emit-str 3 11 #x10)           ; CPSR.Q == #x08000000
    (emit-chk-reg 3 #x08000000)

    ;; 1.2) SADD16 (#xFF001234 + #x00802345 -> #xFF803579, GE=#x3) & UADD8 (#x1010700F, GE=#xD)
    (emit-lit 0 #xFF001234) (emit-lit 1 #x00802345)
    (emit-sadd16 2 0 1)            ; r2 = #xFF803579, GE=0b0011
    (emit-str 2 11 #x14)
    (emit-chk-reg 2 #xFF803579)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x18)           ; GE == #x3
    (emit-chk-reg 3 #x00000003)

    (emit-lit 0 #xF0804010) (emit-lit 1 #x209030FF)
    (emit-uadd8 2 0 1)             ; r2 = #x1010700F, GE=0b1101
    (emit-str 2 11 #x1C)
    (emit-chk-reg 2 #x1010700F)
    (emit-mrs-cpsr 3) (emit-mov-lsr-imm 3 3 16) (emit-and-imm 3 3 #xF)
    (emit-str 3 11 #x20)           ; GE == #xD
    (emit-chk-reg 3 #x0000000D)

    ;; 1.3) UXTB, SXTH, REV, REV16, CLZ, PKHBT
    (emit-lit 0 #xA5B6C7D8) (emit-uxtb 2 0 1)       ; ROR #8 -> #x000000C7
    (emit-str 2 11 #x24) (emit-chk-reg 2 #x000000C7)

    (emit-lit 0 #x805A1234) (emit-sxth 2 0 2)       ; ROR #16 -> #xFFFF805A
    (emit-str 2 11 #x28) (emit-chk-reg 2 #xFFFF805A)

    (emit-lit 0 #x12345678) (emit-rev 2 0)          ; #x78563412
    (emit-str 2 11 #x2C) (emit-chk-reg 2 #x78563412)

    (emit-lit 0 #x12345678) (emit-rev16 2 0)        ; #x34127856
    (emit-str 2 11 #x30) (emit-chk-reg 2 #x34127856)

    (emit-lit 0 #x00018000) (emit-clz 2 0)          ; 15
    (emit-str 2 11 #x34) (emit-chk-reg 2 #x0000000F)

    (emit-lit 0 #xDEAD1234) (emit-lit 1 #x0000ABCD)
    (emit-pkhbt 2 0 1 16)                           ; #xABCD1234
    (emit-str 2 11 #x38) (emit-chk-reg 2 #xABCD1234)

    ;; 1.4) SSAT #12 (sat-imm=11, ASR #2 -> #x7FF, Q=1) & USAT #8 (neg->0, pos->#xFF)
    (emit-msr-cpsr-f-zero)
    (emit-lit 0 #x00005000)
    (emit-ssat 2 11 0 1 2)         ; (20480 >> 2)=5120 -> sat12=#x7FF, Q=1
    (emit-str 2 11 #x3C) (emit-chk-reg 2 #x000007FF)
    (emit-mrs-cpsr 3) (emit-and 3 3 9)
    (emit-str 3 11 #x40) (emit-chk-reg 3 #x08000000)

    (emit-lit 0 #xFFFFFFE0)
    (emit-usat 2 8 0 0 0)          ; -32 -> 0
    (emit-str 2 11 #x44) (emit-chk-reg 2 #x00000000)

    (emit-lit 0 #x00000090)
    (emit-usat 2 8 0 0 1)          ; (144 << 1)=288 -> 255 (#xFF)
    (emit-str 2 11 #x48) (emit-chk-reg 2 #x000000FF)

    ;; 1.5) SMULBB & SMLABB
    (emit-lit 0 #x1234FFF0) (emit-lit 1 #x56780100)
    (emit-smulbb 2 0 1)            ; (-16) * 256 = -4096 (#xFFFFF000)
    (emit-str 2 11 #x4C) (emit-chk-reg 2 #xFFFFF000)

    (emit-lit 0 #x0000012C) (emit-lit 1 #x0000FFE0) (emit-lit 3 #x00002710)
    (emit-smlabb 2 0 1 3)          ; 300 * (-32) + 10000 = 400 (#x00000190)
    (emit-str 2 11 #x50) (emit-chk-reg 2 #x00000190)

    ;; --- Phase 2: ARM11 MPCore Watchdog Timer (#x17E00620, Timer mode, PPI #x1E) ---
    (emit-lit 4 #x17E00620)
    (emit-lit 1 #x00000100) (emit-str 1 4 #x00)     ; WDOG_LOAD = #x100 (256 cycles)
    (emit-mov 1 5)          (emit-str 1 4 #x08)     ; WDOG_CTL = 5 (enable=1, auto=0, irq=1, timer=0)
    (emit-wfi)                                      ; wake on PPI #x1E (30)
    (emit-ldr 3 10 #x0C)    (emit-str 3 11 #x54)    ; GICC_IAR == #x1E
    (emit-chk-reg 3 #x0000001E)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x58)    ; WDOG_ISR == 1
    (emit-chk-reg 2 #x00000001)
    (emit-ldr 2 4 #x10)     (emit-str 2 11 #x5C)    ; WDOG_RST == 0 (Timer mode)
    (emit-chk-reg 2 #x00000000)
    (emit-mov 1 1)          (emit-str 1 4 #x0C)     ; WDOG_ISR = 1 (clear + deassert PPI #x1E)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x60)    ; WDOG_ISR == 0 after clear
    (emit-chk-reg 2 #x00000000)
    (emit-mov 1 0)          (emit-str 1 4 #x08)     ; WDOG_CTL = 0 (disable cleanly)
    (emit-str 3 10 #x10)                            ; GICC_EOIR = #x1E

    ;; --- Phase 3: Live CEVA XpertTeak DSP Multi-Word APBP + Shared WRAM Round-Trip ---
    ;; Stage 3 input sample halfwords into Shared WRAM (#x1FF40020..#x1FF40024 -> DMEM #x0010..#x0012)
    (emit-lit 5 #x1FF40000)
    (emit-lit 1 #x00001234) (emit-strh 1 5 #x20)    ; DMEM[#x0010] = #x1234
    (emit-lit 1 #x00000456) (emit-strh 1 5 #x22)    ; DMEM[#x0011] = #x0456
    (emit-lit 1 #x000000A5) (emit-strh 1 5 #x24)    ; DMEM[#x0012] = #x00A5

    ;; Write APBP CMD0..2, PSEM, PMASK, and release DSP reset via DSP_PCFG (#x0E02)
    (emit-lit 4 #x10103000)
    (emit-lit 1 #x00009601) (emit-strh 1 4 #x20)    ; DSP_PCOM0 = #x9601
    (emit-lit 1 #x00000200) (emit-strh 1 4 #x28)    ; DSP_PCOM1 = #x0200
    (emit-lit 1 #x0000005A) (emit-strh 1 4 #x30)    ; DSP_PCOM2 = #x005A
    (emit-mov 1 #x07)       (emit-strh 1 4 #x10)    ; DSP_PSEM  = #x0007 (bits 0..2)
    (emit-lit 1 #x0000FFFB) (emit-strh 1 4 #x14)    ; DSP_PMASK = unmask DSP_SEM bit 2
    (emit-lit 1 #x00000E02) (emit-strh 1 4 #x08)    ; DSP_PCFG  = release reset + REP0..2 IRQ_EN
    (emit-wfi)                                      ; wake on live CEVA DSP doorbell -> SPI #x4A

    ;; Ack GIC SPI #x4A, inspect DSP_PSTS, read DSP_PREP0..2, clear DSP_SEM, write GICC_EOIR
    (emit-ldr 3 10 #x0C)    (emit-str 3 11 #x64)    ; GICC_IAR == #x4A
    (emit-chk-reg 3 #x0000004A)
    (emit-ldrh 2 4 #x0C)    (emit-str 2 11 #x68)    ; DSP_PSTS == #x1D24
    (emit-chk-reg 2 #x00001D24)
    (emit-ldrh 2 4 #x24)    (emit-str 2 11 #x6C)    ; DSP_PREP0 == #x188A
    (emit-chk-reg 2 #x0000188A)
    (emit-ldrh 2 4 #x2C)    (emit-str 2 11 #x70)    ; DSP_PREP1 == #x0D7B
    (emit-chk-reg 2 #x00000D7B)
    (emit-ldrh 2 4 #x34)    (emit-str 2 11 #x74)    ; DSP_PREP2 == #x967B
    (emit-chk-reg 2 #x0000967B)
    (emit-mov 1 #x04)       (emit-strh 1 4 #x18)    ; DSP_PCLEAR bit 2 -> deassert SPI #x4A
    (emit-str 3 10 #x10)                            ; GICC_EOIR = #x4A

    ;; Read back DSP-computed Shared WRAM outputs (#x1FF40040..#x1FF40044) directly on ARM11
    (emit-ldrh 2 5 #x40)    (emit-str 2 11 #x78)    ; #x188A
    (emit-chk-reg 2 #x0000188A)
    (emit-ldrh 2 5 #x42)    (emit-str 2 11 #x7C)    ; #x0D7B
    (emit-chk-reg 2 #x00000D7B)
    (emit-ldrh 2 5 #x44)    (emit-str 2 11 #x80)    ; #x967B
    (emit-chk-reg 2 #x0000967B)

    ;; Store on-CPU verification accumulator (0 == exact bit-for-bit match across all phases)
    (emit-str 8 11 #x84)
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; 4) Launch ARM11 Core 0 (SVC mode, IRQs masked for WFI wakeup), keep ARM9 halted
    (setf (arm-pc *arm11-0*) a11-base
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-halted *arm9*) 1)
    (setq *bus-master* 0)

    ;; Step live ARM11 Core 0 + CEVA XpertTeak DSP execution
    (dotimes (i 350) (lle-step))

    ;; 5) Verify ARM11 Core 0 & CEVA DSP completion
    (check-eq 1  (arm-pc *arm11-0*) a11-park)
    (check-eq 2  (arm-halted *arm11-0*) 0)
    (check-eq 3  (ceva-stop *dsp*) 1)
    (check-eq 4  (if (= (- *lle-dsp-insns* insnsdsp-0) 24) 1 0) 1)

    ;; 6) Verify Phase 1: ARMv6K Media / SIMD / Saturating / Bit-Manipulation results
    (check-eq 5  (lle-phys-read32 0 (+ log11 #x00)) #x7FFFFFFF) ; QADD saturated
    (check-eq 6  (lle-phys-read32 0 (+ log11 #x04)) #x08000000) ; CPSR.Q set
    (check-eq 7  (lle-phys-read32 0 (+ log11 #x08)) #x00000000) ; CPSR.Q cleared
    (check-eq 8  (lle-phys-read32 0 (+ log11 #x0C)) #x80000000) ; QSUB saturated
    (check-eq 9  (lle-phys-read32 0 (+ log11 #x10)) #x08000000) ; CPSR.Q set
    (check-eq 10 (lle-phys-read32 0 (+ log11 #x14)) #xFF803579) ; SADD16
    (check-eq 11 (lle-phys-read32 0 (+ log11 #x18)) #x00000003) ; SADD16 GE
    (check-eq 12 (lle-phys-read32 0 (+ log11 #x1C)) #x1010700F) ; UADD8
    (check-eq 13 (lle-phys-read32 0 (+ log11 #x20)) #x0000000D) ; UADD8 GE
    (check-eq 14 (lle-phys-read32 0 (+ log11 #x24)) #x000000C7) ; UXTB ROR #8
    (check-eq 15 (lle-phys-read32 0 (+ log11 #x28)) #xFFFF805A) ; SXTH ROR #16
    (check-eq 16 (lle-phys-read32 0 (+ log11 #x2C)) #x78563412) ; REV
    (check-eq 17 (lle-phys-read32 0 (+ log11 #x30)) #x34127856) ; REV16
    (check-eq 18 (lle-phys-read32 0 (+ log11 #x34)) #x0000000F) ; CLZ
    (check-eq 19 (lle-phys-read32 0 (+ log11 #x38)) #xABCD1234) ; PKHBT LSL #16
    (check-eq 20 (lle-phys-read32 0 (+ log11 #x3C)) #x000007FF) ; SSAT #12 ASR #2
    (check-eq 21 (lle-phys-read32 0 (+ log11 #x40)) #x08000000) ; SSAT CPSR.Q set
    (check-eq 22 (lle-phys-read32 0 (+ log11 #x44)) #x00000000) ; USAT #8 neg clamp
    (check-eq 23 (lle-phys-read32 0 (+ log11 #x48)) #x000000FF) ; USAT #8 pos clamp
    (check-eq 24 (lle-phys-read32 0 (+ log11 #x4C)) #xFFFFF000) ; SMULBB
    (check-eq 25 (lle-phys-read32 0 (+ log11 #x50)) #x00000190) ; SMLABB

    ;; 7) Verify Phase 2: ARM11 MPCore Watchdog Timer (PPI #x1E)
    (check-eq 26 (lle-phys-read32 0 (+ log11 #x54)) #x0000001E) ; GICC_IAR == #x1E
    (check-eq 27 (lle-phys-read32 0 (+ log11 #x58)) #x00000001) ; WDOG_ISR == 1
    (check-eq 28 (lle-phys-read32 0 (+ log11 #x5C)) #x00000000) ; WDOG_RST == 0
    (check-eq 29 (lle-phys-read32 0 (+ log11 #x60)) #x00000000) ; WDOG_ISR cleared

    ;; 8) Verify Phase 3: Live CEVA XpertTeak DSP Multi-Word APBP + Shared WRAM Compute
    (check-eq 30 (lle-phys-read32 0 (+ log11 #x64)) #x0000004A) ; GICC_IAR == #x4A
    (check-eq 31 (lle-phys-read32 0 (+ log11 #x68)) #x00001D24) ; DSP_PSTS
    (check-eq 32 (lle-phys-read32 0 (+ log11 #x6C)) #x0000188A) ; DSP_PREP0
    (check-eq 33 (lle-phys-read32 0 (+ log11 #x70)) #x00000D7B) ; DSP_PREP1
    (check-eq 34 (lle-phys-read32 0 (+ log11 #x74)) #x0000967B) ; DSP_PREP2
    (check-eq 35 (lle-phys-read32 0 (+ log11 #x78)) #x0000188A) ; Shared WRAM #x1FF40040 (on-CPU)
    (check-eq 36 (lle-phys-read32 0 (+ log11 #x7C)) #x00000D7B) ; Shared WRAM #x1FF40042 (on-CPU)
    (check-eq 37 (lle-phys-read32 0 (+ log11 #x80)) #x0000967B) ; Shared WRAM #x1FF40044 (on-CPU)
    (check-eq 38 (lle-phys-read16 0 #x1FF40040)      #x188A)     ; Shared WRAM phys readback 0
    (check-eq 39 (lle-phys-read16 0 #x1FF40042)      #x0D7B)     ; Shared WRAM phys readback 1
    (check-eq 40 (lle-phys-read16 0 #x1FF40044)      #x967B)     ; Shared WRAM phys readback 2
    (check-eq 41 (lle-phys-read32 0 (+ log11 #x84)) #x00000000) ; On-CPU mismatch accumulator == 0

    ;; 9) Clean final hardware state: zero faults, zero pending IRQs, GICC_IAR == 1023, zero unmapped
    (check-eq 42 *lle-fault* 0)
    (check-eq 43 (arm-irq-line *arm11-0*) 0)
    (check-eq 44 (arm-irq-line *arm9*) 0)
    (setq *bus-master* 0)
    (check-eq 45 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 46 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-armv6k-wdog-dsp-batch96)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm11_armv6k_wdog_dsp_batch96 failed"))
  (say 0 "ctr_lle_live_arm11_armv6k_wdog_dsp_batch96: PASS")
  nil)

(main)
