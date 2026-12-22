;;;; live_arm9_timers_cascade_arm11_csnd_y2r_pxi_batch102.lisp - 3DS (CTR) LLE Batch 102:
;;;;   Live Dual-CPU ARM11 Core 0 + ARM946E-S Hardware Integration via lle-step:
;;;;   - Live ARM946E-S: wakes from WFI on PXI_SYNC11 IRQ9 #12, pops ARM11 request token (#x1020CAFE)
;;;;     & shared FCRAM base (#x2000A000), then runs:
;;;;     1) Hardware TIMER0 -> TIMER1 Cascade Overflow (#x10003000 / #x10003004):
;;;;        TIMER1 configured in Count-Up / Cascade Mode (#x00C4FFFE: bit 2=1, IRQ_EN, START, reload #xFFFE),
;;;;        TIMER0 configured with prescaler /1 (#x00C0FFFA: IRQ_EN, START, reload #xFFFA).
;;;;        On the 128-cycle ARM9 tick, TIMER0 overflows 21x (#xFFFC) -> cascades into TIMER1 which
;;;;        overflows 10x (#xFFFF), raising both IRQ9 #8 (#x00000100) and IRQ9 #9 (#x00000200).
;;;;        ARM9 stops both timers cleanly, logs exact timer values & IRQ9_IF (#x00000300), W1C-acks
;;;;        IRQ9_IF to 0, writes results to shared FCRAM (#x2000A000..#x2000A00C), and sends timer
;;;;        cascade summary (#xFFFFFFFC) + ACK (#x1020ACE9) over PXI9->11 + PXI_SYNC9 (SPI #x50).
;;;;   - Live ARM11 Core 0: kicks ARM9 via PXI11->9 (#x10163000), then runs:
;;;;     1) Live Y2R (#x10102000) 8x8 YUV420 -> RGBA8888 hardware color conversion (64 pixels from
;;;;        seeded FCRAM Y/U/V planes -> FCRAM RGBA8 buffer #x2000B100) with ITU-R BT.601 coefficients,
;;;;        GIC SPI #x4B ack, and on-CPU RGBA8 pixel verification (including 0 and 255 clamp boundaries).
;;;;     2) Live CSND (#x10103400/#x10103410/#x10103800/#x10103810) Dual-Channel (Ch0 + Ch1) PCM16
;;;;        playback with asymmetric stereo panning (Ch0 L=1.0/R=0.5, Ch1 L=0.5/R=1.0) + Cap0 (Left)
;;;;        & Cap1 (Right) one-shot hardware capture, verifying active status, exact mixed/clamped
;;;;        capture words (#x18001400/#x7FFFF600 Left, #x00001000/#x7FFFF800 Right), and clean stop.
;;;;     3) Receives ARM9 PXI_SYNC9 (GIC SPI #x50) + timer cascade summary (#xFFFFFFFC) + ACK
;;;;        (#x1020ACE9), performs on-CPU XOR verification of Y2R, CSND, and ARM9 timer/IRQ9 outputs,
;;;;        and parks cleanly.
;;;;   - Verifies clean final state: both CPUs parked, *lle-fault* == 0, arm-irq-line == 0 on ARM11
;;;;     Core 0 & ARM9, IRQ9_IF == 0, GICC_IAR == 1023, and *lle-unmapped* == u0.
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

(defun emit-mov-lsr (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00020
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand imm8 #xFF)))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand imm8 #xFF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-orr-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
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

(defun emit-str-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7D00000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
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

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-arm9-timers-cascade-arm11-csnd-y2r-pxi-batch102 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram        #x2000A000)
        (y2r-y-buf    #x2000B000)
        (y2r-u-buf    #x2000B040)
        (y2r-v-buf    #x2000B050)
        (y2r-rgb-buf  #x2000B100)
        (csnd-ch0-src #x2000B300)
        (csnd-ch1-src #x2000B310)
        (csnd-cap0    #x2000B320)
        (csnd-cap1    #x2000B330)
        (a11-log      #x1FF81000)
        (a9-log       #x08001000)
        (a11-park     0)
        (a9-park      0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram y2r-y-buf y2r-u-buf y2r-v-buf y2r-rgb-buf
                   csnd-ch0-src csnd-ch1-src csnd-cap0 csnd-cap1
                   a11-log a9-log a11-park a9-park))

    ;; Enable GIC SPIs on ARM11 Core 0: #x4B (Y2R) and #x50 (PXI_SYNC9)
    (gic-enable-core-id #x4B 0)
    (gic-enable-core-id #x50 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #8 (TIMER0), #9 (TIMER1), #12 (PXI_SYNC11)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 8) (ash 1 9) (ash 1 12)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero FCRAM staging & CPU logs
    (lle-zero-range fcram #x2000)
    (dotimes (i 32)
      (lle-phys-write32 0 (+ a11-log (* i 4)) 0)
      (lle-phys-write32 1 (+ a9-log (* i 4)) 0))

    ;; Seed 8x8 YUV420 block in FCRAM:
    ;;   Y (8x8 = 64 bytes) at y2r-y-buf, U (4x4 = 16 bytes) at y2r-u-buf, V (4x4 = 16 bytes) at y2r-v-buf
    (dotimes (y 8)
      (dotimes (x 8)
        (let ((idx (+ (* y 8) x)))
          (declare (type u32 idx))
          (lle-phys-write8 0 (+ y2r-y-buf idx) (logand (+ 16 (* y 28) (* x 4)) #xFF)))))
    (dotimes (cy 4)
      (dotimes (cx 4)
        (let ((cidx (+ (* cy 4) cx)))
          (declare (type u32 cidx))
          (lle-phys-write8 0 (+ y2r-u-buf cidx) (logand (+ 48 (* cy 48) (* cx 32)) #xFF))
          (lle-phys-write8 0 (+ y2r-v-buf cidx) (logand (- 224 (* cy 40) (* cx 24)) #xFF)))))
    ;; Override bottom-right (7,7) / chroma (3,3) to exercise upper clamp
    (lle-phys-write8 0 (+ y2r-y-buf 63) 240)
    (lle-phys-write8 0 (+ y2r-u-buf 15) 240)
    (lle-phys-write8 0 (+ y2r-v-buf 15) 240)

    ;; Seed CSND Ch0 & Ch1 PCM16 sample buffers in FCRAM (4 samples each):
    ;;   Ch0: +0x1000, +0x2000, -0x0800, +0x6000
    ;;   Ch1: +0x0800, -0x1000, -0x0400, +0x5000
    (lle-phys-write32 0 (+ csnd-ch0-src #x00) #x20001000)
    (lle-phys-write32 0 (+ csnd-ch0-src #x04) #x6000F800)
    (lle-phys-write32 0 (+ csnd-ch1-src #x00) #xF0000800)
    (lle-phys-write32 0 (+ csnd-ch1-src #x04) #x5000FC00)

    ;; ==================================================================================
    ;; Assemble ARM11 Core 0 Program at #x1FF80000 (literal pool at #x1FF80400)
    ;; ==================================================================================
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80400)

    (emit-lit 10 #x17E00100)         ; r10 = GICC base
    (emit-lit 11 a11-log)            ; r11 = ARM11 log base

    ;; 0) Enable ARM11 PXI & kick ARM9 with request token #x1020CAFE + shared FCRAM base
    (emit-lit 4 #x10163000)          ; PXI11 base
    (emit-lit 1 #x00008000)
    (emit-str 1 4 #x004)             ; PXI_CNT11: FIFO_EN
    (emit-lit 1 #x80000000)
    (emit-str 1 4 #x000)             ; PXI_SYNC11: IRQ_EN
    (emit-lit 1 #x1020CAFE)
    (emit-str 1 4 #x008)             ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram)
    (emit-str 1 4 #x008)             ; PXI_SEND11 word 1 = shared FCRAM base
    (emit-lit 1 #xA000A200)          ; IRQ_EN | pulse ARM9 IRQ9 #12 | sync byte #xA2
    (emit-str 1 4 #x000)             ; PXI_SYNC11

    ;; 1) Live Y2R (#x10102000) 8x8 YUV420 -> RGBA8888 hardware conversion + GIC SPI #x4B ack
    (emit-lit 4 #x10102000)          ; r4 = Y2R base
    (emit-lit 1 #x10000000)          ; FIFO flush
    (emit-str 1 4 #x000)             ; Y2R_CNT
    (emit-lit 1 #x00080008)
    (emit-str 1 4 #x004)             ; Y2R_DIM = 8x8
    (emit-mov 1 #xFF)
    (emit-str 1 4 #x008)             ; Y2R_ALPHA = #xFF
    ;; Standard ITU-R BT.601 Y2R coefficients
    (emit-lit 1 #x00000100) (emit-str 1 4 #x010) ; COEFF[0] = +256
    (emit-lit 1 #x00000166) (emit-str 1 4 #x014) ; COEFF[1] = +358
    (emit-lit 1 #x000000B6) (emit-str 1 4 #x018) ; COEFF[2] = +182
    (emit-lit 1 #x00000058) (emit-str 1 4 #x01C) ; COEFF[3] = +88
    (emit-lit 1 #x000001C5) (emit-str 1 4 #x020) ; COEFF[4] = +453
    (emit-lit 1 #x0000E998) (emit-str 1 4 #x024) ; COEFF[5] = -5736
    (emit-lit 1 #x000010E0) (emit-str 1 4 #x028) ; COEFF[6] = +4320
    (emit-lit 1 #x0000E3A8) (emit-str 1 4 #x02C) ; COEFF[7] = -7256

    ;; Feed 64 YUV420 pixels from FCRAM planes into Y2R Y/U/V FIFOs
    (emit-lit 5 y2r-y-buf)           ; r5 = Y plane (8x8)
    (emit-lit 6 y2r-u-buf)           ; r6 = U plane (4x4)
    (emit-lit 7 y2r-v-buf)           ; r7 = V plane (4x4)
    (emit-mov 3 0)                   ; r3 = pixel index 0..63
    (let ((push-loop *emit-pc*))
      (declare (type u32 push-loop))
      (emit-ldrb-reg 0 5 3)          ; r0 = Y[idx]
      (emit-str 0 4 #x030)           ; Y2R_Y_FIFO
      (emit-mov-lsr 1 3 4)           ; r1 = y >> 1
      (emit-and-imm 2 3 6)           ; r2 = x & 6
      (emit-mov-lsr 2 2 1)           ; r2 = x >> 1
      (emit-orr-lsl 1 2 1 2)         ; r1 = ((y >> 1) << 2) | (x >> 1)
      (emit-ldrb-reg 0 6 1)          ; r0 = U[cidx]
      (emit-str 0 4 #x034)           ; Y2R_U_FIFO
      (emit-ldrb-reg 0 7 1)          ; r0 = V[cidx]
      (emit-str 0 4 #x038)           ; Y2R_V_FIFO
      (emit-add-imm 3 3 1)
      (emit-cmp-imm 3 64)
      (emit-bne push-loop))

    ;; Start Y2R conversion: START (bit 31) | IRQ_EN (bit 29) | fmt=0 (RGBA8888) -> GIC SPI #x4B
    (emit-lit 1 #xA0000000)
    (emit-str 1 4 #x000)             ; Y2R_CNT
    (emit-ldr 3 10 #x00C)            ; GICC_IAR -> #x4B
    (emit-str 3 11 #x000)            ; a11-log[0x00] = #x4B
    (emit-ldr 1 4 #x000)             ; Y2R_CNT -> #x60000000 (IRQ_FLAG | IRQ_EN)
    (emit-str 1 11 #x004)            ; a11-log[0x04] = #x60000000
    (emit-lit 1 #x20000000)          ; clear IRQ_FLAG (bit 30 = 0) -> deasserts SPI #x4B
    (emit-str 1 4 #x000)
    (emit-str 3 10 #x010)            ; GICC_EOIR (#x4B)

    ;; Pop all 64 converted RGBA8888 pixel words into FCRAM output buffer (y2r-rgb-buf)
    (emit-lit 8 y2r-rgb-buf)         ; r8 = RGBA8 output pointer
    (emit-mov 3 0)
    (let ((pop-loop *emit-pc*))
      (declare (type u32 pop-loop))
      (emit-ldr 0 4 #x040)           ; pop Y2R_RGB_FIFO
      (emit-str-post 0 8 4)          ; *dst++ = px
      (emit-add-imm 3 3 1)
      (emit-cmp-imm 3 64)
      (emit-bne pop-loop))

    ;; 2) Live CSND (#x10103400 Ch0 + #x10103410 Ch1 + #x10103800 Cap0 + #x10103810 Cap1)
    (emit-lit 4 #x10103400)          ; r4 = CSND Ch0 base (Ch1 at +0x10)
    ;; Configure & start Ch0: PCM16, one-shot, L=1.0 (#x8000), R=0.5 (#x4000)
    (emit-lit 1 #x40008000) (emit-str 1 4 #x004) ; CH0_VOL
    (emit-lit 1 csnd-ch0-src) (emit-str 1 4 #x008) ; CH0_SAD
    (emit-mov 1 #x08) (emit-str 1 4 #x00C)         ; CH0_SIZE = 8 bytes
    (emit-lit 1 #x80001800) (emit-str 1 4 #x000)   ; CH0_CNT = START | PCM16 | one-shot
    ;; Configure & start Ch1: PCM16, one-shot, L=0.5 (#x4000), R=1.0 (#x8000)
    (emit-lit 1 #x80004000) (emit-str 1 4 #x014) ; CH1_VOL
    (emit-lit 1 csnd-ch1-src) (emit-str 1 4 #x018) ; CH1_SAD
    (emit-mov 1 #x08) (emit-str 1 4 #x01C)         ; CH1_SIZE = 8 bytes
    (emit-lit 1 #x80001800) (emit-str 1 4 #x010)   ; CH1_CNT = START | PCM16 | one-shot
    ;; Log active Ch0 & Ch1 status words
    (emit-ldr 1 4 #x000) (emit-str 1 11 #x008)     ; a11-log[0x08] = #x80001800
    (emit-ldr 1 4 #x010) (emit-str 1 11 #x00C)     ; a11-log[0x0C] = #x80001800

    ;; Trigger one-shot PCM16 stereo captures: Cap0 (Left -> csnd-cap0) & Cap1 (Right -> csnd-cap1)
    (emit-lit 5 #x10103800)          ; r5 = CSND Cap0 base (Cap1 at +0x10)
    (emit-lit 1 csnd-cap0) (emit-str 1 5 #x004)    ; CAP0_DAD
    (emit-mov 1 #x08) (emit-str 1 5 #x008)         ; CAP0_SIZE = 8
    (emit-lit 1 #x80000000) (emit-str 1 5 #x000)   ; CAP0_CNT = START one-shot PCM16
    (emit-lit 1 csnd-cap1) (emit-str 1 5 #x014)    ; CAP1_DAD
    (emit-mov 1 #x08) (emit-str 1 5 #x018)         ; CAP1_SIZE = 8
    (emit-lit 1 #x80000000) (emit-str 1 5 #x010)   ; CAP1_CNT = START one-shot PCM16
    (emit-ldr 1 5 #x000) (emit-str 1 11 #x010)     ; a11-log[0x10] = CAP0_CNT readback (0)
    (emit-ldr 1 5 #x010) (emit-str 1 11 #x014)     ; a11-log[0x14] = CAP1_CNT readback (0)

    ;; Stop Ch0 & Ch1 cleanly and log stopped status
    (emit-lit 1 #x00001800)
    (emit-str 1 4 #x000)             ; CH0_CNT stop
    (emit-str 1 4 #x010)             ; CH1_CNT stop
    (emit-ldr 1 4 #x000) (emit-str 1 11 #x018)     ; a11-log[0x18] = #x00001800
    (emit-ldr 1 4 #x010) (emit-str 1 11 #x01C)     ; a11-log[0x1C] = #x00001800

    ;; 3) Poll GICC_IAR for ARM9 PXI_SYNC9 completion (SPI #x50)
    (emit-lit 2 #x000003FF)          ; spurious ID 1023
    (let ((pxi-poll *emit-pc*))
      (declare (type u32 pxi-poll))
      (emit-ldr 3 10 #x00C)          ; GICC_IAR
      (emit-cmp-reg 3 2)
      (emit-beq pxi-poll))
    (emit-str 3 11 #x020)            ; a11-log[0x20] = #x50 (PXI_SYNC9 SPI)
    (emit-lit 4 #x10163000)          ; PXI11 base
    (emit-ldr 1 4 #x000)             ; PXI_SYNC11 -> low byte #x92
    (emit-and-imm 1 1 #xFF)
    (emit-str 1 11 #x024)            ; a11-log[0x24] = #x92
    (emit-ldr 6 4 #x00C)             ; PXI_RECV11 word 0 = ARM9 timer cascade summary (#xFFFFFFFC)
    (emit-str 6 11 #x028)            ; a11-log[0x28] = #xFFFFFFFC
    (emit-ldr 7 4 #x00C)             ; PXI_RECV11 word 1 = ARM9 ACK (#x1020ACE9)
    (emit-str 7 11 #x02C)            ; a11-log[0x2C] = #x1020ACE9
    (emit-str 3 10 #x010)            ; GICC_EOIR (#x50)

    ;; 4) Live ARM11 on-CPU XOR verification of Y2R pixels, CSND captures, and ARM9 PXI + FCRAM
    (emit-mov 8 0)                   ; r8 = XOR error accumulator (must remain 0)
    (emit-lit 5 y2r-rgb-buf)
    (emit-ldr 1 5 #x000) (emit-lit 2 #x960000FF) (emit-eor 1 1 2) (emit-orr 8 8 1) ; px[0]
    (emit-ldr 1 5 #x06C) (emit-lit 2 #x9D5A70FF) (emit-eor 1 1 2) (emit-orr 8 8 1) ; px[27]
    (emit-ldr 1 5 #x090) (emit-lit 2 #x638CFFFF) (emit-eor 1 1 2) (emit-orr 8 8 1) ; px[36]
    (emit-ldr 1 5 #x0FC) (emit-lit 2 #xFF7AFFFF) (emit-eor 1 1 2) (emit-orr 8 8 1) ; px[63]
    (emit-lit 5 csnd-cap0)
    (emit-ldr 1 5 #x000) (emit-lit 2 #x18001400) (emit-eor 1 1 2) (emit-orr 8 8 1) ; Cap0 w0
    (emit-ldr 1 5 #x004) (emit-lit 2 #x7FFFF600) (emit-eor 1 1 2) (emit-orr 8 8 1) ; Cap0 w1
    (emit-ldr 1 5 #x010) (emit-lit 2 #x00001000) (emit-eor 1 1 2) (emit-orr 8 8 1) ; Cap1 w0
    (emit-ldr 1 5 #x014) (emit-lit 2 #x7FFFF800) (emit-eor 1 1 2) (emit-orr 8 8 1) ; Cap1 w1
    (emit-lit 2 #xFFFFFFFC) (emit-eor 1 6 2) (emit-orr 8 8 1)                      ; PXI summary
    (emit-lit 2 #x1020ACE9) (emit-eor 1 7 2) (emit-orr 8 8 1)                      ; PXI ACK
    (emit-lit 5 fcram)
    (emit-ldr 1 5 #x000) (emit-lit 2 #x0000FFFC) (emit-eor 1 1 2) (emit-orr 8 8 1) ; TIMER0 val
    (emit-ldr 1 5 #x004) (emit-lit 2 #x0000FFFF) (emit-eor 1 1 2) (emit-orr 8 8 1) ; TIMER1 val
    (emit-ldr 1 5 #x008) (emit-lit 2 #x00000300) (emit-eor 1 1 2) (emit-orr 8 8 1) ; IRQ9 #8|#9
    (emit-ldr 1 5 #x00C) (emit-orr 8 8 1)                                          ; post-W1C IF==0
    (emit-str 8 11 #x030)            ; a11-log[0x30] = 0 on exact match

    (setq a11-park *emit-pc*)
    (emit-park)

    ;; ==================================================================================
    ;; Assemble ARM946E-S Program at #x08000000 (literal pool at #x08000400)
    ;; ==================================================================================
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000400)

    (emit-lit 10 #x10001000)         ; r10 = IRQ9 base (#x10001000 IE, #x10001004 IF)
    (emit-lit 11 a9-log)             ; r11 = ARM9 log base

    ;; 1) Ack PXI_SYNC11 wake (IRQ9 #12), pop request token & shared FCRAM base
    (emit-ldr 1 10 #x004)            ; IRQ9_IF -> #x00001000
    (emit-str 1 11 #x000)            ; a9-log[0x00] = #x00001000
    (emit-str 1 10 #x004)            ; W1C ack IRQ9 #12
    (emit-lit 0 #x10008000)          ; r0 = PXI9 base
    (emit-ldr 1 0 #x000)             ; PXI_SYNC9 -> low byte #xA2
    (emit-and-imm 1 1 #xFF)
    (emit-str 1 11 #x004)            ; a9-log[0x04] = #xA2
    (emit-ldr 1 0 #x00C)             ; PXI_RECV9 word 0 = request token (#x1020CAFE)
    (emit-str 1 11 #x008)            ; a9-log[0x08] = #x1020CAFE
    (emit-ldr 9 0 #x00C)             ; r9 = PXI_RECV9 word 1 = shared FCRAM base (#x2000A000)
    (emit-str 9 11 #x00C)            ; a9-log[0x0C] = fcram

    ;; 2) Hardware TIMER0 -> TIMER1 Cascade Overflow (#x10003000 / #x10003004) + IRQ9 #8/#9
    ;;    Preload stop words before starting TIMER0 so TIMER0 runs for exactly 1 ARM9 tick (128 cycles)
    (emit-lit 4 #x10003000)          ; r4 = ARM9 Timer base
    (emit-lit 1 #x00C4FFFE)          ; TIMER1: START | IRQ_EN | Cascade (bit 2), reload #xFFFE
    (emit-str 1 4 #x004)             ; start TIMER1 (TIMER0 still stopped -> ovf=0)
    (emit-lit 1 #x00C0FFFA)          ; TIMER0: START | IRQ_EN | prescaler /1, reload #xFFFA
    (emit-lit 2 #x0000FFFA)          ; TIMER0 stop word (CNT=0)
    (emit-lit 3 #x0000FFFE)          ; TIMER1 stop word (CNT=0)
    (emit-str 1 4 #x000)             ; start TIMER0 -> tick(128): T0 wraps 21x (#xFFFC, IRQ9 #8) -> T1 wraps 10x (#xFFFF, IRQ9 #9)
    (emit-str 2 4 #x000)             ; stop TIMER0 immediately (before next tick)
    (emit-str 3 4 #x004)             ; stop TIMER1 cleanly

    ;; Read back stopped TIMER0/TIMER1 values and IRQ9_IF, then W1C-ack IRQ9 #8/#9
    (emit-ldr 5 4 #x000)             ; r5 = TIMER0 readback (#x0000FFFC)
    (emit-ldr 6 4 #x004)             ; r6 = TIMER1 readback (#x0000FFFF)
    (emit-ldr 7 10 #x004)            ; r7 = IRQ9_IF (#x00000300 = bit 8 | bit 9)
    (emit-str 7 10 #x004)            ; W1C ack IRQ9 #8 and #9
    (emit-ldr 8 10 #x004)            ; r8 = post-W1C IRQ9_IF (0)

    ;; Log timer/IRQ9 results to a9-log and shared FCRAM
    (emit-str 5 11 #x010)            ; a9-log[0x10] = #x0000FFFC
    (emit-str 6 11 #x014)            ; a9-log[0x14] = #x0000FFFF
    (emit-str 7 11 #x018)            ; a9-log[0x18] = #x00000300
    (emit-str 8 11 #x01C)            ; a9-log[0x1C] = #x00000000
    (emit-str 5 9 #x000)             ; fcram[0x00] = #x0000FFFC
    (emit-str 6 9 #x004)             ; fcram[0x04] = #x0000FFFF
    (emit-str 7 9 #x008)             ; fcram[0x08] = #x00000300
    (emit-str 8 9 #x00C)             ; fcram[0x0C] = #x00000000

    ;; 3) Send timer cascade summary ((TIMER1 << 16) | TIMER0 = #xFFFFFFFC) + ACK (#x1020ACE9) over PXI9->11
    (emit-orr-lsl 1 5 6 16)          ; r1 = (r6 << 16) | r5 = #xFFFFFFFC
    (emit-str 1 0 #x008)             ; PXI_SEND9 word 0 = #xFFFFFFFC
    (emit-lit 1 #x1020ACE9)
    (emit-str 1 0 #x008)             ; PXI_SEND9 word 1 = ACK (#x1020ACE9)
    (emit-lit 1 #xA0009200)          ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #x92
    (emit-str 1 0 #x000)             ; PXI_SYNC9

    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Launch ARM11 Core 0 running and ARM946E-S halted in WFI waiting for PXI_SYNC11 ----
    (setf (arm-pc *arm11-0*) #x1FF80000
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x08000000
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 1)
    (setq *bus-master* 0)

    ;; Generous dual-CPU step budget so 8x8 Y2R loops, CSND, ARM9 timer cascade, and PXI park cleanly
    (dotimes (i 1800) (lle-step))

    ;; 1) Both CPUs executed live code and parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park)
    (check-eq 4  (arm-pc *arm9*)    a9-park)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*)    0)

    ;; 2) ARM9 PXI_SYNC11 wake + TIMER0->TIMER1 cascade overflow + IRQ9 #8/#9 W1C ack
    (check-eq 7  (lle-phys-read32 1 (+ a9-log #x00)) #x00001000) ; IRQ9_IF bit 12 (PXI_SYNC11)
    (check-eq 8  (lle-phys-read32 1 (+ a9-log #x04)) #x000000A2) ; PXI_SYNC9 byte 0
    (check-eq 9  (lle-phys-read32 1 (+ a9-log #x08)) #x1020CAFE) ; PXI request token
    (check-eq 10 (lle-phys-read32 1 (+ a9-log #x0C)) fcram)      ; Shared FCRAM base
    (check-eq 11 (lle-phys-read32 1 (+ a9-log #x10)) #x0000FFFC) ; TIMER0 val after 21 wraps, stopped
    (check-eq 12 (lle-phys-read32 1 (+ a9-log #x14)) #x0000FFFF) ; TIMER1 val after 10 cascade wraps, stopped
    (check-eq 13 (lle-phys-read32 1 (+ a9-log #x18)) #x00000300) ; IRQ9_IF = bit 8 (TIMER0) | bit 9 (TIMER1)
    (check-eq 14 (lle-phys-read32 1 (+ a9-log #x1C)) #x00000000) ; IRQ9_IF after W1C ack == 0
    (check-eq 15 (lle-phys-read32 0 (+ fcram #x00))  #x0000FFFC) ; FCRAM TIMER0 mirror
    (check-eq 16 (lle-phys-read32 0 (+ fcram #x04))  #x0000FFFF) ; FCRAM TIMER1 mirror
    (check-eq 17 (lle-phys-read32 0 (+ fcram #x08))  #x00000300) ; FCRAM IRQ9_IF mirror
    (check-eq 18 (lle-phys-read32 0 (+ fcram #x0C))  #x00000000) ; FCRAM post-W1C mirror

    ;; 3) ARM11 Live Y2R 8x8 YUV420 -> RGBA8888 conversion + GIC SPI #x4B + exact FCRAM pixel words
    (check-eq 19 (lle-phys-read32 0 (+ a11-log #x00)) #x0000004B) ; Y2R GIC SPI #x4B
    (check-eq 20 (lle-phys-read32 0 (+ a11-log #x04)) #x60000000) ; Y2R_CNT IRQ_FLAG | IRQ_EN
    (check-eq 21 (lle-phys-read32 0 (+ y2r-rgb-buf (* 0 4)))  #x960000FF) ; px[0]  (0,0) G/B=0 clamp
    (check-eq 22 (lle-phys-read32 0 (+ y2r-rgb-buf (* 1 4)))  #x9A0000FF) ; px[1]  (1,0)
    (check-eq 23 (lle-phys-read32 0 (+ y2r-rgb-buf (* 8 4)))  #xB20400FF) ; px[8]  (0,1)
    (check-eq 24 (lle-phys-read32 0 (+ y2r-rgb-buf (* 9 4)))  #xB60800FF) ; px[9]  (1,1)
    (check-eq 25 (lle-phys-read32 0 (+ y2r-rgb-buf (* 27 4))) #x9D5A70FF) ; px[27] (3,3) mid-range
    (check-eq 26 (lle-phys-read32 0 (+ y2r-rgb-buf (* 36 4))) #x638CFFFF) ; px[36] (4,4) B=255 clamp
    (check-eq 27 (lle-phys-read32 0 (+ y2r-rgb-buf (* 56 4))) #xB2CFFFFF) ; px[56] (0,7)
    (check-eq 28 (lle-phys-read32 0 (+ y2r-rgb-buf (* 62 4))) #xFF76FFFF) ; px[62] (6,7) R/B=255 clamp
    (check-eq 29 (lle-phys-read32 0 (+ y2r-rgb-buf (* 63 4))) #xFF7AFFFF) ; px[63] (7,7) R/B=255 clamp

    ;; 4) ARM11 Live CSND Dual-Channel (Ch0 + Ch1) Playback + Cap0/Cap1 Stereo Capture + Clean Stop
    (check-eq 30 (lle-phys-read32 0 (+ a11-log #x08)) #x80001800) ; CH0_CNT active
    (check-eq 31 (lle-phys-read32 0 (+ a11-log #x0C)) #x80001800) ; CH1_CNT active
    (check-eq 32 (lle-phys-read32 0 (+ a11-log #x10)) #x00000000) ; CAP0_CNT auto-cleared after one-shot
    (check-eq 33 (lle-phys-read32 0 (+ a11-log #x14)) #x00000000) ; CAP1_CNT auto-cleared after one-shot
    (check-eq 34 (lle-phys-read32 0 (+ a11-log #x18)) #x00001800) ; CH0_CNT stopped cleanly
    (check-eq 35 (lle-phys-read32 0 (+ a11-log #x1C)) #x00001800) ; CH1_CNT stopped cleanly
    (check-eq 36 (lle-phys-read32 0 (+ csnd-cap0 #x00)) #x18001400) ; Cap0 Left w0 (+0x1400, +0x1800)
    (check-eq 37 (lle-phys-read32 0 (+ csnd-cap0 #x04)) #x7FFFF600) ; Cap0 Left w1 (-0x0A00, +0x7FFF clamp)
    (check-eq 38 (lle-phys-read32 0 (+ csnd-cap1 #x00)) #x00001000) ; Cap1 Right w0 (+0x1000, 0x0000)
    (check-eq 39 (lle-phys-read32 0 (+ csnd-cap1 #x04)) #x7FFFF800) ; Cap1 Right w1 (-0x0800, +0x7FFF clamp)

    ;; 5) ARM11 PXI_SYNC9 Completion (SPI #x50) + On-CPU Cross-Verification
    (check-eq 40 (lle-phys-read32 0 (+ a11-log #x20)) #x00000050) ; PXI_SYNC9 GIC SPI #x50
    (check-eq 41 (lle-phys-read32 0 (+ a11-log #x24)) #x00000092) ; PXI_SYNC11 byte 0
    (check-eq 42 (lle-phys-read32 0 (+ a11-log #x28)) #xFFFFFFFC) ; PXI timer cascade summary
    (check-eq 43 (lle-phys-read32 0 (+ a11-log #x2C)) #x1020ACE9) ; PXI ACK
    (check-eq 44 (lle-phys-read32 0 (+ a11-log #x30)) #x00000000) ; ARM11 on-CPU XOR diff == 0

    ;; 6) Clean final state: zero faults, zero IRQ lines, IRQ9_IF == 0, GICC_IAR == 1023, unmapped == u0
    (check-eq 45 *lle-fault* 0)
    (check-eq 46 (arm-irq-line *arm11-0*) 0)
    (check-eq 47 (arm-irq-line *arm9*) 0)
    (check-eq 48 (lle-read32 1 #x10001004) 0)
    (setq *bus-master* 0)
    (check-eq 49 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 50 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm9-timers-cascade-arm11-csnd-y2r-pxi-batch102)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm9_timers_cascade_arm11_csnd_y2r_pxi_batch102 failed"))
  (say 0 "ctr_lle_live_arm9_timers_cascade_arm11_csnd_y2r_pxi_batch102: PASS")
  nil)

(main)
