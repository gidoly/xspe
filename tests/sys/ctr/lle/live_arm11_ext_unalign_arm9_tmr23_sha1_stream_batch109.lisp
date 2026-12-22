;;;; live_arm11_ext_unalign_arm9_tmr23_sha1_stream_batch109.lisp - 3DS (CTR) LLE Batch 109:
;;;;   Live Dual-CPU ARM11 Core 0 ARMv6K Extract/Extend/Byte-Swap + PKHTB + LDRD/STRD +
;;;;   STMIA/LDMDB Stack Frame Round-Trip + ARM946E-S TIMER2->TIMER3 Cascade Overflow
;;;;   (IRQ9 #10/#11) + 2-Block (128-Byte) SHA-1 Hardware Hash (IRQ9 #21) + Bidirectional
;;;;   PXI Handshake (SPI #x50) via lle-step:
;;;;   1) ARM11 Core 0 (#x1FF80000) executes live ARMv6K extract/extend/byte-swap/pack & memory suite:
;;;;      - REVSH  (#x12345680 -> #xFFFF8056, #xDEAD7F12 -> #x0000127F).
;;;;      - SXTB16 (#x80FE7F81, ROR #8 -> #xFF80007F),
;;;;        UXTB16 (#x80FE7F81, ROR #8 -> #x0080007F).
;;;;      - SXTAB  (#x00001000, #x1234F056, ROR #8 -> #x00000FF0),
;;;;        UXTAB  (#x00001000, #x1234F056, ROR #8 -> #x000010F0).
;;;;      - SXTAH  (#x00020000, #xFF801234, ROR #16 -> #x0001FF80),
;;;;        UXTAH  (#x00020000, #xFF801234, ROR #16 -> #x0002FF80).
;;;;      - PKHTB  (#xABCD1234, #x80040000, ASR #16 -> #xABCD8004).
;;;;      - STRD/LDRD 64-bit aligned doubleword round-trip in AXI WRAM (#x1FF81208):
;;;;        (#xCAFEBABE, #x01234567).
;;;;      - STMIA/LDMDB stack frame round-trip in AXI WRAM (#x1FF81220..#x1FF8122C):
;;;;        (#x1111AAAA, #x2222BBBB, #x3333CCCC, #x4444DDDD) + writeback pointer restoration.
;;;;      - Folds all 16 results into 32-bit XOR digest (#x3B50E0D4) and sends to ARM9 over
;;;;        PXI11->9 + PXI_SYNC11 (IRQ9 #12).
;;;;   2) ARM946E-S (#x08000000) wakes from WFI on PXI_SYNC11 (IRQ9 #12), verifies ARM11 digest:
;;;;      - Configures TIMER3 (#x1000300C, reload=#xFFFF, cascade/IRQ/START=#x00C4) and
;;;;        TIMER2 (#x10003008, reload=#xFC00, prescaler=1/IRQ/START=#x00C0), enters WFI,
;;;;        wakes on simultaneous TIMER2->TIMER3 cascade overflow (IRQ9_IF == #x00000C00),
;;;;        stops both timers, and W1C acks IRQ9 #10/#11.
;;;;      - Runs live 2-block (128-byte) SHA-1 (#x1000A000, mode 2, OUT_ENDIAN=1, IRQ_EN=1)
;;;;        streaming 32 words from FCRAM (#x20004000), verifies IRQ9 #21 (#x00200000) + W1C ack,
;;;;        SHA_BLKCNT == 3, and all 5 digest words H0..H4 against Python hashlib.sha1:
;;;;        #x8E13CFD2, #x1092244D, #xE84D3712, #x8CCAC3FF, #x5DDF9BAA.
;;;;   3) ARM9 returns SHA-1 H0 (#x8E13CFD2) + ACK (#x1090ACE9) over PXI9->11 + PXI_SYNC9
;;;;      (GIC SPI #x50); ARM11 verifies on-CPU (diff == 0) and both CPUs park cleanly.
;;;;   - Verifies clean final state: both CPUs parked, *lle-fault* == 0, arm-irq-line == 0,
;;;;     IRQ9_IF == 0, GICC_IAR == 1023, and *lle-unmapped* == u0.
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

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-bne-back (target-pc)
  (declare (type u32 target-pc))
  (let* ((t64 target-pc)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior #x1A000000 imm24)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

(defun emit-wfi ()
  ;; MCR p15, 0, r0, c7, c0, 4 (Wait For Interrupt on both ARM11 and ARM946E-S)
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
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

(defun emit-chk-reg (reg exp-val)
  "XOR REG against EXP-VAL into r1 and OR into mismatch accumulator r8."
  (declare (type u32 reg exp-val))
  (emit-lit 0 exp-val)
  (emit-eor 1 reg 0)
  (emit-orr 8 8 1)
  nil)

(defun test-live-arm11-ext-unalign-arm9-tmr23-sha1-stream-batch109 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (a11-base  #x1FF80000)
        (a11-lit   #x1FF80800)
        (log11     #x1FF81000)
        (scratch11 #x1FF81200)
        (a9-base   #x08000000)
        (a9-lit    #x08000400)
        (a9-log    #x08001000)
        (fcram-msg #x20004000)
        (exp-dig   #x3B50E0D4)
        (exp-ack   #x1090ACE9)
        (exp-h0    #x8E13CFD2)
        (exp-h1    #x1092244D)
        (exp-h2    #xE84D3712)
        (exp-h3    #x8CCAC3FF)
        (exp-h4    #x5DDF9BAA)
        (a11-park  0)
        (a9-park   0)
        (a9-loop   0))
    (declare (type u64 u0)
             (type u32 a11-base a11-lit log11 scratch11 a9-base a9-lit a9-log fcram-msg
                   exp-dig exp-ack exp-h0 exp-h1 exp-h2 exp-h3 exp-h4 a11-park a9-park a9-loop))

    ;; 1) Enable GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x50 0)

    ;; 2) Zero AXI WRAM logs/scratch, ARM9 log, and populate 128-byte SHA-1 message in FCRAM
    (dotimes (i 32)
      (lle-phys-write32 0 (+ log11 (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 0 (+ scratch11 (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 1 (+ a9-log (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write8 1 (+ fcram-msg i) (logand (+ (* i 13) 7) #xFF)))

    ;; 3) Assemble Live ARM11 Core 0 Program at #x1FF80000
    ;;    r8  = on-CPU mismatch accumulator (must remain 0)
    ;;    r9  = running 32-bit XOR digest of all Phase 1 outputs
    ;;    r10 = GICC base (#x17E00100)
    ;;    r11 = log11 (#x1FF81000)
    (setq *emit-arm9* 0 *emit-pc* a11-base *emit-lit* a11-lit)
    (emit-mov 8 0)
    (emit-mov 9 0)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 log11)

    ;; --- Phase 1: ARMv6K REVSH / SXTB16 / UXTB16 / SXTAB / UXTAB / SXTAH / UXTAH / PKHTB ---
    ;; REVSH (negative sign-extend): #x12345680 -> #xFFFF8056
    (emit-lit 0 #x12345680)
    (emit-revsh 2 0)        (emit-str 2 11 #x00) (emit-eor 9 9 2) (emit-chk-reg 2 #xFFFF8056)

    ;; REVSH (positive): #xDEAD7F12 -> #x0000127F
    (emit-lit 0 #xDEAD7F12)
    (emit-revsh 2 0)        (emit-str 2 11 #x04) (emit-eor 9 9 2) (emit-chk-reg 2 #x0000127F)

    ;; SXTB16 / UXTB16 (ROR #8 on #x80FE7F81 -> #x8180FE7F)
    (emit-lit 0 #x80FE7F81)
    (emit-sxtb16 2 0 1)     (emit-str 2 11 #x08) (emit-eor 9 9 2) (emit-chk-reg 2 #xFF80007F)
    (emit-lit 0 #x80FE7F81)
    (emit-uxtb16 2 0 1)     (emit-str 2 11 #x0C) (emit-eor 9 9 2) (emit-chk-reg 2 #x0080007F)

    ;; SXTAB / UXTAB (ROR #8 on #x1234F056 -> byte0 #xF0) + #x00001000
    (emit-lit 1 #x00001000) (emit-lit 0 #x1234F056)
    (emit-sxtab 2 1 0 1)    (emit-str 2 11 #x10) (emit-eor 9 9 2) (emit-chk-reg 2 #x00000FF0)
    (emit-lit 1 #x00001000) (emit-lit 0 #x1234F056)
    (emit-uxtab 2 1 0 1)    (emit-str 2 11 #x14) (emit-eor 9 9 2) (emit-chk-reg 2 #x000010F0)

    ;; SXTAH / UXTAH (ROR #16 on #xFF801234 -> half0 #xFF80) + #x00020000
    (emit-lit 1 #x00020000) (emit-lit 0 #xFF801234)
    (emit-sxtah 2 1 0 2)    (emit-str 2 11 #x18) (emit-eor 9 9 2) (emit-chk-reg 2 #x0001FF80)
    (emit-lit 1 #x00020000) (emit-lit 0 #xFF801234)
    (emit-uxtah 2 1 0 2)    (emit-str 2 11 #x1C) (emit-eor 9 9 2) (emit-chk-reg 2 #x0002FF80)

    ;; PKHTB (#xABCD1234, #x80040000, ASR #16 -> #xABCD8004)
    (emit-lit 1 #xABCD1234) (emit-lit 0 #x80040000)
    (emit-pkhtb 2 1 0 16)   (emit-str 2 11 #x20) (emit-eor 9 9 2) (emit-chk-reg 2 #xABCD8004)

    ;; STRD / LDRD 64-bit aligned doubleword round-trip in AXI WRAM (#x1FF81208)
    (emit-lit 5 scratch11)
    (emit-lit 2 #xCAFEBABE) (emit-lit 3 #x01234567)
    (emit-strd 2 5 8)
    (emit-mov 6 0)          (emit-mov 7 0)
    (emit-ldrd 6 5 8)
    (emit-str 6 11 #x24)    (emit-eor 9 9 6)     (emit-chk-reg 6 #xCAFEBABE)
    (emit-str 7 11 #x28)    (emit-eor 9 9 7)     (emit-chk-reg 7 #x01234567)

    ;; STMIA! / LDMDB! stack frame round-trip in AXI WRAM (#x1FF81220..#x1FF8122C)
    (emit-lit 5 (+ scratch11 #x20))
    (emit-lit 2 #x1111AAAA) (emit-lit 3 #x2222BBBB)
    (emit-lit 4 #x3333CCCC) (emit-lit 6 #x4444DDDD)
    (emit-stmia-wb 5 #x005C)                        ; store {r2, r3, r4, r6}, r5 -> #x1FF81230
    (emit-mov 2 0) (emit-mov 3 0) (emit-mov 4 0) (emit-mov 6 0)
    (emit-ldmdb-wb 5 #x005C)                        ; reload {r2, r3, r4, r6}, r5 -> #x1FF81220
    (emit-str 2 11 #x2C)    (emit-eor 9 9 2)     (emit-chk-reg 2 #x1111AAAA)
    (emit-str 3 11 #x30)    (emit-eor 9 9 3)     (emit-chk-reg 3 #x2222BBBB)
    (emit-str 4 11 #x34)    (emit-eor 9 9 4)     (emit-chk-reg 4 #x3333CCCC)
    (emit-str 6 11 #x38)    (emit-eor 9 9 6)     (emit-chk-reg 6 #x4444DDDD)
    (emit-str 5 11 #x3C)    (emit-eor 9 9 5)     (emit-chk-reg 5 (+ scratch11 #x20))

    ;; --- Phase 3 (ARM11 side): Send XOR digest to ARM9 over PXI11->9 & verify SHA-1 H0 + ACK ---
    (emit-str 9 11 #x40)                            ; [log11+0x40] = digest (#x3B50E0D4)
    (emit-chk-reg 9 exp-dig)
    (emit-lit 4 #x10163000)                         ; r4 = PXI11 base
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)     ; PXI_CNT11 FIFO enable
    (emit-str 9 4 #x08)                             ; PXI_SEND11 word 0 = ARM11 digest
    (emit-lit 0 #xA000A900) (emit-str 0 4 #x00)     ; PXI_SYNC11: IRQ_EN | ARM9 IRQ 12 | sync #xA9
    (emit-wfi)                                      ; wake on ARM9 PXI_SYNC9 -> GIC SPI #x50

    (emit-ldr 3 10 #x0C)    (emit-str 3 10 #x10)    ; GICC_IAR == #x50, GICC_EOIR = #x50
    (emit-str 3 11 #x44)    (emit-chk-reg 3 #x00000050)
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #x48)    ; PXI_SYNC11 byte 0 == #xA9
    (emit-chk-reg 2 #x000000A9)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x4C)    ; PXI_RECV11 word 0 = SHA-1 H0 (#x8E13CFD2)
    (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x50)    ; PXI_RECV11 word 1 = ACK (#x1090ACE9)
    (emit-chk-reg 2 exp-ack)
    (emit-str 8 11 #x54)                            ; [log11+0x54] = 0 on exact match
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; 4) Assemble Live ARM946E-S Program at #x08000000
    ;;    r4  = PXI9 base (#x10008000)
    ;;    r8  = ARM9 on-CPU mismatch accumulator (must remain 0)
    ;;    r10 = IRQ9 base (#x10001000)
    ;;    r11 = a9-log (#x08001000)
    (setq *emit-arm9* 1 *emit-pc* a9-base *emit-lit* a9-lit)
    (emit-mov 8 0)
    (emit-lit 4  #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 a9-log)
    (emit-lit 1 #x00001000) (emit-str 1 10 #x00)    ; IRQ9_IE = bit 12 (PXI_SYNC11)
    (emit-lit 1 #x00008000) (emit-str 1 4 #x04)     ; PXI_CNT9 FIFO enable
    (emit-lit 1 #x80000000) (emit-str 1 4 #x00)     ; PXI_SYNC9 IRQ_EN
    (emit-wfi)                                      ; wake on ARM11 PXI_SYNC11 -> IRQ9 #12

    (emit-ldr 3 10 #x04)                            ; IRQ9_IF == #x00001000
    (emit-str 3 11 #x00)    (emit-str 3 10 #x04)    ; log & W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #x04)    ; PXI_SYNC9 byte 0 == #xA9
    (emit-chk-reg 2 #x000000A9)
    (emit-ldr 5 4 #x0C)     (emit-str 5 11 #x08)    ; PXI_RECV9 word 0 = ARM11 digest
    (emit-chk-reg 5 exp-dig)

    ;; --- Phase 2a: ARM9 TIMER2 -> TIMER3 Cascade Overflow (IRQ9 #10/#11) ---
    (emit-lit 6 #x10003000)                         ; r6 = ARM9 Timer base
    (emit-lit 1 #x00000C00) (emit-str 1 10 #x00)    ; IRQ9_IE = bits 10 & 11 (TIMER2 + TIMER3)
    (emit-lit 1 #x00C4FFFF) (emit-str 1 6 #x0C)     ; TIMER3: reload=#xFFFF, START|IRQ_EN|CASCADE
    (emit-lit 1 #x00C0FC00) (emit-str 1 6 #x08)     ; TIMER2: reload=#xFC00 (1024 cyc), START|IRQ_EN
    (emit-wfi)                                      ; wake on simultaneous TIMER2->TIMER3 overflow

    (emit-mov 1 0)
    (emit-str 1 6 #x08)                             ; stop TIMER2
    (emit-str 1 6 #x0C)                             ; stop TIMER3
    (emit-ldr 3 10 #x04)                            ; IRQ9_IF == #x00000C00 (IRQ9 #10 + #11)
    (emit-str 3 11 #x0C)    (emit-str 3 10 #x04)    ; log & W1C ack IRQ9 #10/#11
    (emit-chk-reg 3 #x00000C00)

    ;; --- Phase 2b: ARM9 2-Block (128-Byte) SHA-1 Hardware Hash (#x1000A000, IRQ9 #21) ---
    (emit-lit 7 #x1000A000)                         ; r7 = ARM9 SHA1 base
    (emit-lit 1 #x00200000) (emit-str 1 10 #x00)    ; IRQ9_IE = bit 21 (SHA1)
    (emit-lit 1 #x0000002D) (emit-str 1 7 #x00)     ; SHA_CNT = MODE=2 (SHA-1) | OUT_LE | IRQ_EN | INIT
    (emit-lit 5 fcram-msg)                          ; r5 = FCRAM message ptr (#x20004000)
    (emit-mov 6 32)                                 ; r6 = 32 words (128 bytes = 2 SHA-1 blocks)
    (setq a9-loop *emit-pc*)
    (emit-ldr-post 0 5 4)                           ; r0 = *r5++
    (emit-str 0 7 #x80)                             ; SHA_INFIFO = r0
    (emit-subs-imm 6 6 1)                           ; r6--
    (emit-bne-back a9-loop)                         ; loop 32 times
    (emit-lit 1 #x0000002E) (emit-str 1 7 #x00)     ; SHA_CNT = MODE=2 | OUT_LE | IRQ_EN | FINAL -> IRQ9 #21

    (emit-ldr 3 10 #x04)                            ; IRQ9_IF == #x00200000 (IRQ9 #21)
    (emit-str 3 11 #x10)    (emit-str 3 10 #x04)    ; log & W1C ack IRQ9 #21
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 7 #x04)     (emit-str 2 11 #x14)    ; SHA_BLKCNT == 3 (2 data blocks + 1 pad block)
    (emit-chk-reg 2 #x00000003)

    (emit-ldr 9 7 #x40)     (emit-str 9 11 #x18)    ; r9 = SHA-1 H0 (#x8E13CFD2)
    (emit-chk-reg 9 exp-h0)
    (emit-ldr 2 7 #x44)     (emit-str 2 11 #x1C)    ; SHA-1 H1 (#x1092244D)
    (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 7 #x48)     (emit-str 2 11 #x20)    ; SHA-1 H2 (#xE84D3712)
    (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 7 #x4C)     (emit-str 2 11 #x24)    ; SHA-1 H3 (#x8CCAC3FF)
    (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 7 #x50)     (emit-str 2 11 #x28)    ; SHA-1 H4 (#x5DDF9BAA)
    (emit-chk-reg 2 exp-h4)
    (emit-str 8 11 #x2C)                            ; [a9-log+0x2C] = 0 on exact match

    ;; --- Phase 3 (ARM9 side): Send SHA-1 H0 + ACK #x1090ACE9 to ARM11 via PXI9->11 + SPI #x50 ---
    (emit-str 9 4 #x08)                             ; PXI_SEND9 word 0 = SHA-1 H0
    (emit-lit 2 exp-ack)    (emit-str 2 4 #x08)     ; PXI_SEND9 word 1 = ACK #x1090ACE9
    (emit-lit 1 #xA000A900) (emit-str 1 4 #x00)     ; PXI_SYNC9: IRQ_EN | SPI #x50 | sync #xA9
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; 5) Launch ARM11 Core 0 + ARM946E-S live
    (setf (arm-pc *arm11-0*) a11-base (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm9*)    a9-base  (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    0)
    (setq *bus-master* 0)

    ;; Step live dual-CPU execution with generous budget until both CPUs park cleanly
    (dotimes (i 1600) (lle-step))

    ;; 6) Verify both CPUs parked cleanly
    (check-eq 1  (arm-pc *arm11-0*) a11-park)
    (check-eq 2  (arm-halted *arm11-0*) 0)
    (check-eq 3  (arm-pc *arm9*) a9-park)
    (check-eq 4  (arm-halted *arm9*) 0)

    ;; 7) Verify Phase 1: ARM11 Extract/Extend/Byte-Swap/PKHTB/LDRD/STRD/STMIA/LDMDB
    (check-eq 5  (lle-phys-read32 0 (+ log11 #x00)) #xFFFF8056) ; REVSH neg
    (check-eq 6  (lle-phys-read32 0 (+ log11 #x04)) #x0000127F) ; REVSH pos
    (check-eq 7  (lle-phys-read32 0 (+ log11 #x08)) #xFF80007F) ; SXTB16
    (check-eq 8  (lle-phys-read32 0 (+ log11 #x0C)) #x0080007F) ; UXTB16
    (check-eq 9  (lle-phys-read32 0 (+ log11 #x10)) #x00000FF0) ; SXTAB
    (check-eq 10 (lle-phys-read32 0 (+ log11 #x14)) #x000010F0) ; UXTAB
    (check-eq 11 (lle-phys-read32 0 (+ log11 #x18)) #x0001FF80) ; SXTAH
    (check-eq 12 (lle-phys-read32 0 (+ log11 #x1C)) #x0002FF80) ; UXTAH
    (check-eq 13 (lle-phys-read32 0 (+ log11 #x20)) #xABCD8004) ; PKHTB
    (check-eq 14 (lle-phys-read32 0 (+ log11 #x24)) #xCAFEBABE) ; LDRD low
    (check-eq 15 (lle-phys-read32 0 (+ log11 #x28)) #x01234567) ; LDRD high
    (check-eq 16 (lle-phys-read32 0 (+ log11 #x2C)) #x1111AAAA) ; LDMDB r2
    (check-eq 17 (lle-phys-read32 0 (+ log11 #x30)) #x2222BBBB) ; LDMDB r3
    (check-eq 18 (lle-phys-read32 0 (+ log11 #x34)) #x3333CCCC) ; LDMDB r4
    (check-eq 19 (lle-phys-read32 0 (+ log11 #x38)) #x4444DDDD) ; LDMDB r6
    (check-eq 20 (lle-phys-read32 0 (+ log11 #x3C)) (+ scratch11 #x20)) ; LDMDB! writeback ptr
    (check-eq 21 (lle-phys-read32 0 (+ scratch11 #x08)) #xCAFEBABE)     ; STRD phys mem 0
    (check-eq 22 (lle-phys-read32 0 (+ scratch11 #x0C)) #x01234567)     ; STRD phys mem 1

    ;; 8) Verify Phase 2: ARM9 TIMER2->TIMER3 Cascade & 2-Block SHA-1
    (check-eq 23 (lle-phys-read32 1 (+ a9-log #x00)) #x00001000) ; ARM9 IRQ9_IF PXI_SYNC11
    (check-eq 24 (lle-phys-read32 1 (+ a9-log #x04)) #x000000A9) ; ARM9 PXI_SYNC9 byte 0
    (check-eq 25 (lle-phys-read32 1 (+ a9-log #x08)) exp-dig)    ; ARM9 received ARM11 digest
    (check-eq 26 (lle-phys-read32 1 (+ a9-log #x0C)) #x00000C00) ; ARM9 IRQ9_IF TIMER2+TIMER3 (#10+#11)
    (check-eq 27 (lle-phys-read32 1 (+ a9-log #x10)) #x00200000) ; ARM9 IRQ9_IF SHA1 (#21)
    (check-eq 28 (lle-phys-read32 1 (+ a9-log #x14)) #x00000003) ; ARM9 SHA_BLKCNT == 3
    (check-eq 29 (lle-phys-read32 1 (+ a9-log #x18)) exp-h0)     ; SHA-1 H0
    (check-eq 30 (lle-phys-read32 1 (+ a9-log #x1C)) exp-h1)     ; SHA-1 H1
    (check-eq 31 (lle-phys-read32 1 (+ a9-log #x20)) exp-h2)     ; SHA-1 H2
    (check-eq 32 (lle-phys-read32 1 (+ a9-log #x24)) exp-h3)     ; SHA-1 H3
    (check-eq 33 (lle-phys-read32 1 (+ a9-log #x28)) exp-h4)     ; SHA-1 H4
    (check-eq 34 (lle-phys-read32 1 (+ a9-log #x2C)) #x00000000) ; ARM9 on-CPU diff == 0

    ;; 9) Verify Phase 3: Bidirectional PXI Handshake (SPI #x50)
    (check-eq 35 (lle-phys-read32 0 (+ log11 #x40)) exp-dig)     ; ARM11 XOR digest
    (check-eq 36 (lle-phys-read32 0 (+ log11 #x44)) #x00000050)  ; GICC_IAR == #x50
    (check-eq 37 (lle-phys-read32 0 (+ log11 #x48)) #x000000A9)  ; PXI_SYNC11 byte 0
    (check-eq 38 (lle-phys-read32 0 (+ log11 #x4C)) exp-h0)      ; ARM11 received SHA-1 H0
    (check-eq 39 (lle-phys-read32 0 (+ log11 #x50)) exp-ack)     ; ARM11 received ACK #x1090ACE9
    (check-eq 40 (lle-phys-read32 0 (+ log11 #x54)) #x00000000)  ; ARM11 on-CPU diff == 0

    ;; 10) Clean final hardware state
    (check-eq 41 *lle-fault* 0)
    (check-eq 42 (arm-irq-line *arm11-0*) 0)
    (check-eq 43 (arm-irq-line *arm9*) 0)
    (check-eq 44 (lle-phys-read32 1 #x10001004) 0)                ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 45 (lle-phys-read32 0 #x17E0010C) 1023)             ; GICC_IAR == 1023
    (check-eq 46 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-ext-unalign-arm9-tmr23-sha1-stream-batch109)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm11_ext_unalign_arm9_tmr23_sha1_stream_batch109 failed"))
  (say 0 "ctr_lle_live_arm11_ext_unalign_arm9_tmr23_sha1_stream_batch109: PASS")
  nil)

(main)
