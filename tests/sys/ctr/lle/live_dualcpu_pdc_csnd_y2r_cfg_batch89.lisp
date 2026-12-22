;;;; live_dualcpu_pdc_csnd_y2r_cfg_batch89.lisp - 3DS (CTR) LLE Batch 89:
;;;;   Live Dual-CPU ARM11 MPCore + ARM946E-S PDC0/PDC1 + LCD, Y2R, CSND & CFG11/PDN/CFG9/OTP/PRNG
;;;;   Hardware Peripheral Integration via lle-step:
;;;;   - Live ARM11 MPCore:
;;;;     1) Configures live LCD0/LCD1 (#x10202000) backlight & color fill registers and PDC0/PDC1
;;;;        (#x10400400/#x10400500) top/bottom VRAM framebuffers, LUT auto-increment, buffer select,
;;;;        and VBlank IRQ unmasking; halts in WFI waiting for live VBlank (pdc-on-vblank -> GIC SPI #x2A/#x2B),
;;;;        wakes and acknowledges both PDC0 (#x2A) and PDC1 (#x2B) VBlank IRQs cleanly.
;;;;     2) Executes live Y2R (#x10102000) hardware YUV->RGB RGBA8888 conversion (2 pixels including clamp)
;;;;        with completion GIC SPI #x4B ack and RGB FIFO readback (#xA46484FF, #xDCC8FFFF).
;;;;     3) Executes live CSND (#x10103400/#x10103800) Ch0 PCM16 playback with stereo panning (L=1.0, R=0.5)
;;;;        and one-shot stereo hardware capture Cap0 (Left -> #x20009100) & Cap1 (Right -> #x20009120).
;;;;     4) Executes live CFG11/PDN (#x10140FFC/#x10141200..#x10141300) SoC info, peripheral power gates,
;;;;        and New3DS PDN_LGR_SOCMODE transition (0 -> 5) with GIC SPI #x59 ack.
;;;;     5) Kicks ARM9 via PXI11->9 (#x10163000) with request token & shared FCRAM base (#x20008000),
;;;;        halts in WFI waiting for ARM9's PXI_SYNC9 GIC SPI #x50 wake, and performs live on-CPU
;;;;        XOR verification of ARM9 CFG9/OTP/PRNG + ARM11 PDC/Y2R/CSND/CFG11 results.
;;;;   - Live ARM946E-S:
;;;;     Wakes from WFI on PXI_SYNC11 IRQ9 #12, pops ARM11 PXI request token & FCRAM base,
;;;;     reads live OTP (#x10012000..#x10012004), exercises CFG9_CARDPOWER (#x10000010, 1 -> 2),
;;;;     unlocks New3DS extended ARM9 WRAM via CFG9_EXTMEMCNT9 (#x10000200 = 1) and writes/reads back
;;;;     #x08100000 (#x9E3D8901), writes/reads back CFG9_BOOTENV (#x10010000) & CFG9_UNITINFO (#x10010010),
;;;;     reads live ARM9 PRNG (#x10011000) twice (#x87985AA5, #x155B24A3), locks OTP via CFG9_SYSPROT9
;;;;     (#x10000000 = 2), stores all outputs in shared FCRAM (#x20008000..#x2000801C), and sends reply
;;;;     token + OTP word 0 + PRNG word 0 over PXI9->11 (#x10008008) + PXI_SYNC9 -> ARM11 GIC SPI #x50 wake.
;;;;   - Verifies live execution on both CPUs, clean park & IRQ/GIC state, exact PDC/LCD/Y2R/CSND/CFG11/CFG9/OTP/PRNG
;;;;     readbacks, *lle-fault* == 0, and *lle-unmapped* == u0.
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
  (lle-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (lle-write32 *emit-arm9* *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-dualcpu-pdc-csnd-y2r-cfg-batch89 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram-out #x20008000)
        (csnd-src  #x20009000)
        (csnd-capl #x20009100)
        (csnd-capr #x20009120)
        (arm9-log  #x08004000)
        (arm11-log #x1FF80B00)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram-out csnd-src csnd-capl csnd-capr
                       arm9-log arm11-log arm9-park-pc arm11-park-pc))

    ;; Enable MPCore GIC SPIs on ARM11 Core 0:
    ;;   PDC0 (#x2A), PDC1 (#x2B), Y2R (#x4B), PXI_SYNC9 (#x50), PDN_LGR_SOCMODE (#x59)
    (gic-enable-core-id #x2A 0)
    (gic-enable-core-id #x2B 0)
    (gic-enable-core-id #x4B 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x59 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (ash 1 12))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero shared FCRAM outputs, CSND capture buffers, and CPU result logs
    (dotimes (i 32)
      (lle-write32 0 (+ fcram-out (* i 4)) 0)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))
    (dotimes (i 16)
      (lle-write32 0 (+ csnd-src (* i 4)) 0)
      (lle-write32 0 (+ csnd-capl (* i 4)) 0))

    ;; Seed OTP fuse memory (mapped read-only to ARM9 at #x10012000..#x100120FF)
    (mem-write 32 (+ +otp+ #x00) #x4F545039 :le) ; "OTP9"
    (mem-write 32 (+ +otp+ #x04) #x33445389 :le)

    ;; ---- Assemble live ARM11 Core 0 program at #x1FF80100 (literal pool #x1FF80700) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80700)

    ;; r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF80B00)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)

    ;; 1) Live LCD0/LCD1 (#x10202000) backlight & color fill + PDC0/PDC1 (#x10400400/#x10400500)
    ;;    framebuffer setup, LUT auto-increment, VBlank IRQ unmask, and WFI for VBlank
    (emit-lit 4 #x10202000) ; LCD base
    (emit-mov 1 #x40)
    (emit-str 1 4 #x240)    ; LCD0_BL_LVL = #x40
    (emit-lit 1 #x01AABBCC)
    (emit-str 1 4 #x204)    ; LCD0_FILL = #x01AABBCC
    (emit-mov 1 #x28)
    (emit-str 1 4 #xA40)    ; LCD1_BL_LVL = #x28
    (emit-lit 1 #x01112233)
    (emit-str 1 4 #xA04)    ; LCD1_FILL = #x01112233
    (emit-ldr 1 4 #x204)
    (emit-str 1 11 #x000)   ; arm11-log[0] = #x01AABBCC
    (emit-ldr 1 4 #xA40)
    (emit-str 1 11 #x004)   ; arm11-log[1] = #x00000028

    (emit-lit 4 #x10400400) ; PDC0 base (PDC1 at +0x100)
    (emit-lit 1 #x019000F0) ; 400x240
    (emit-str 1 4 #x05C)    ; PDC0_FB_SIZE
    (emit-lit 1 #x18000000)
    (emit-str 1 4 #x068)    ; PDC0_FB_A0
    (emit-lit 1 #x18100000)
    (emit-str 1 4 #x06C)    ; PDC0_FB_A1
    (emit-mov 1 #x01)
    (emit-str 1 4 #x070)    ; PDC0_FB_FMT = RGB888 (1)
    (emit-lit 1 #x000002D0) ; stride 720 (240*3)
    (emit-str 1 4 #x090)    ; PDC0_FB_STEP
    (emit-mov 1 #x01)
    (emit-str 1 4 #x078)    ; PDC0_SEL = 1 (select A1 -> #x18100000)
    ;; PDC0 LUT write auto-increment (idx 0 = #x00123456, idx 1 = #x00ABCDEF), then readback idx 1
    (emit-mov 1 #x00)
    (emit-str 1 4 #x080)    ; PDC0_LUT_IDX = 0
    (emit-lit 1 #x00123456)
    (emit-str 1 4 #x084)    ; LUT[0] -> idx=1
    (emit-lit 1 #x00ABCDEF)
    (emit-str 1 4 #x084)    ; LUT[1] -> idx=2
    (emit-mov 1 #x01)
    (emit-str 1 4 #x080)    ; PDC0_LUT_IDX = 1
    (emit-ldr 1 4 #x084)    ; read LUT[1] -> #x00ABCDEF
    (emit-str 1 11 #x008)   ; arm11-log[2] = #x00ABCDEF
    ;; Unmask VBlank (bit 1) on PDC0 & PDC1 (mask bits 0 & 2 -> #x0500)
    (emit-lit 1 #x00000500)
    (emit-str 1 4 #x074)    ; PDC0_INT
    (emit-lit 1 #x014000F0) ; 320x240
    (emit-str 1 4 #x15C)    ; PDC1_FB_SIZE
    (emit-lit 1 #x18200000)
    (emit-str 1 4 #x168)    ; PDC1_FB_A0
    (emit-mov 1 #x02)
    (emit-str 1 4 #x170)    ; PDC1_FB_FMT = RGB565 (2)
    (emit-lit 1 #x000001E0) ; stride 480 (240*2)
    (emit-str 1 4 #x190)    ; PDC1_FB_STEP
    (emit-lit 1 #x00000500)
    (emit-str 1 4 #x174)    ; PDC1_INT

    ;; Halt in WFI until host VBlank pulse raises PDC0 (#x2A) & PDC1 (#x2B)
    (emit-wfi)
    ;; Ack PDC0 VBlank GIC SPI #x2A
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2A
    (emit-str 3 11 #x00C)   ; arm11-log[3] = #x2A
    (emit-ldr 1 4 #x078)    ; PDC0_SEL -> #x00020011 (sel=1, VBlank stat bit 17)
    (emit-str 1 11 #x010)   ; arm11-log[4] = #x00020011
    (emit-lit 1 #x00020001) ; clear VBlank stat bit 17, keep sel=1 -> deasserts SPI #x2A
    (emit-str 1 4 #x078)
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x2A)
    ;; Ack PDC1 VBlank GIC SPI #x2B
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2B
    (emit-str 3 11 #x014)   ; arm11-log[5] = #x2B
    (emit-ldr 1 4 #x178)    ; PDC1_SEL -> #x00020000 (sel=0, VBlank stat bit 17)
    (emit-str 1 11 #x018)   ; arm11-log[6] = #x00020000
    (emit-lit 1 #x00020000) ; clear VBlank stat bit 17 -> deasserts SPI #x2B
    (emit-str 1 4 #x178)
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x2B)

    ;; 2) Live Y2R (#x10102000) hardware YUV->RGB RGBA8888 conversion + GIC SPI #x4B ack
    (emit-lit 4 #x10102000) ; Y2R base
    (emit-lit 1 #x00020001)
    (emit-str 1 4 #x004)    ; Y2R_DIM = 2x1
    (emit-mov 1 #xFF)
    (emit-str 1 4 #x008)    ; Y2R_ALPHA = #xFF
    (emit-lit 1 #x00000100) ; c0 = c1 = c4 = #x0100 (256), others 0
    (emit-str 1 4 #x010)    ; COEFF[0]
    (emit-str 1 4 #x014)    ; COEFF[1]
    (emit-str 1 4 #x020)    ; COEFF[4]
    ;; Push Pixel 0: Y=100 (#x64), U=32 (#x20), V=64 (#x40) -> RGBA8888 #xA46484FF
    (emit-mov 1 #x64)
    (emit-str 1 4 #x030)    ; Y FIFO
    (emit-mov 1 #x20)
    (emit-str 1 4 #x034)    ; U FIFO
    (emit-mov 1 #x40)
    (emit-str 1 4 #x038)    ; V FIFO
    ;; Push Pixel 1: Y=200 (#xC8), U=100 (#x64), V=20 (#x14) -> RGBA8888 #xDCC8FFFF (B clamped to #xFF)
    (emit-mov 1 #xC8)
    (emit-str 1 4 #x030)    ; Y FIFO
    (emit-mov 1 #x64)
    (emit-str 1 4 #x034)    ; U FIFO
    (emit-mov 1 #x14)
    (emit-str 1 4 #x038)    ; V FIFO
    ;; Trigger conversion: START (bit 31) | IRQ_EN (bit 29) | fmt=0 (RGBA8888) -> raises GIC SPI #x4B
    (emit-lit 1 #xA0000000)
    (emit-str 1 4 #x000)    ; Y2R_CNT
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x4B
    (emit-str 3 11 #x01C)   ; arm11-log[7] = #x4B
    (emit-ldr 1 4 #x000)    ; Y2R_CNT -> #x60000000 (IRQ_FLAG | IRQ_EN)
    (emit-str 1 11 #x020)   ; arm11-log[8] = #x60000000
    (emit-lit 1 #x20000000) ; clear IRQ_FLAG (bit 30 = 0) -> deasserts SPI #x4B
    (emit-str 1 4 #x000)
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x4B)
    ;; Pop 2 converted RGBA8888 pixels from Y2R RGB FIFO (+0x40)
    (emit-ldr 1 4 #x040)    ; pixel 0 = #xA46484FF
    (emit-str 1 11 #x024)   ; arm11-log[9]
    (emit-ldr 2 4 #x040)    ; pixel 1 = #xDCC8FFFF
    (emit-str 2 11 #x028)   ; arm11-log[10]

    ;; 3) Live CSND (#x10103400 Ch0 + #x10103800 Cap0 Left + #x10103810 Cap1 Right)
    ;;    Seed 4 PCM16 samples in FCRAM (#x20009000): +0x1000, +0x2000, -0x0800, -0x0400
    (emit-lit 4 csnd-src)
    (emit-lit 1 #x20001000)
    (emit-str 1 4 #x000)
    (emit-lit 1 #xFC00F800)
    (emit-str 1 4 #x004)
    ;; Configure & start CSND Ch0: PCM16, one-shot, L=1.0 (#x8000), R=0.5 (#x4000)
    (emit-lit 4 #x10103400) ; CSND Ch0 base
    (emit-lit 1 #x40008000)
    (emit-str 1 4 #x004)    ; CH0_VOL
    (emit-lit 1 csnd-src)
    (emit-str 1 4 #x008)    ; CH0_SAD
    (emit-mov 1 #x08)
    (emit-str 1 4 #x00C)    ; CH0_SIZE = 8 bytes (4 PCM16 samples)
    (emit-lit 1 #x80001800) ; START | FMT=PCM16 | LOOP=one-shot
    (emit-str 1 4 #x000)    ; CH0_CNT
    ;; Trigger one-shot PCM16 stereo captures: Cap0 (Left -> #x20009100), Cap1 (Right -> #x20009120)
    (emit-lit 4 #x10103800) ; CSND Cap0 base (Cap1 at +0x10)
    (emit-lit 1 csnd-capl)
    (emit-str 1 4 #x004)    ; CAP0_DAD
    (emit-mov 1 #x08)
    (emit-str 1 4 #x008)    ; CAP0_SIZE = 8
    (emit-lit 1 #x80000000) ; START one-shot PCM16
    (emit-str 1 4 #x000)    ; CAP0_CNT (runs & auto-clears bit 31)
    (emit-lit 1 csnd-capr)
    (emit-str 1 4 #x014)    ; CAP1_DAD
    (emit-mov 1 #x08)
    (emit-str 1 4 #x018)    ; CAP1_SIZE = 8
    (emit-lit 1 #x80000000)
    (emit-str 1 4 #x010)    ; CAP1_CNT (runs & auto-clears bit 31)
    (emit-ldr 1 4 #x000)    ; CAP0_CNT readback -> 0
    (emit-str 1 11 #x02C)   ; arm11-log[11] = 0
    ;; Stop CSND Ch0
    (emit-lit 4 #x10103400)
    (emit-lit 1 #x00001800)
    (emit-str 1 4 #x000)
    ;; Read back captured Left & Right PCM16 words
    (emit-lit 4 csnd-capl)
    (emit-ldr 1 4 #x000)    ; Left word 0 = #x20001000
    (emit-str 1 11 #x030)   ; arm11-log[12]
    (emit-ldr 1 4 #x004)    ; Left word 1 = #xFC00F800
    (emit-str 1 11 #x034)   ; arm11-log[13]
    (emit-ldr 1 4 #x020)    ; Right word 0 = #x10000800
    (emit-str 1 11 #x038)   ; arm11-log[14]
    (emit-ldr 1 4 #x024)    ; Right word 1 = #xFE00FC00
    (emit-str 1 11 #x03C)   ; arm11-log[15]

    ;; 4) Live CFG11 / PDN (#x10140FFC & #x10141200..#x10141300) + PDN_LGR_SOCMODE GIC SPI #x59 ack
    (emit-lit 4 #x10140FFC)
    (emit-ldr 1 4 #x000)    ; CFG11_SOCINFO -> #x00000007
    (emit-str 1 11 #x040)   ; arm11-log[16] = #x00000007
    (emit-lit 4 #x10141200) ; PDN peripheral power gates
    (emit-mov 1 #x07)
    (emit-str 1 4 #x000)    ; PDN_GPU_CNT = 7
    (emit-mov 1 #x03)
    (emit-str 1 4 #x020)    ; PDN_I2S_CNT = 3
    (emit-mov 1 #x01)
    (emit-str 1 4 #x024)    ; PDN_CAMERA_CNT = 1
    (emit-ldr 1 4 #x000)    ; readback PDN_GPU_CNT = 7
    (emit-str 1 11 #x044)   ; arm11-log[17] = 7
    ;; Trigger New3DS PDN_LGR_SOCMODE change (0 -> 5) -> pulses GIC SPI #x59
    (emit-mov 1 #x05)
    (emit-str 1 4 #x100)    ; #x10141300 = 5
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x59
    (emit-str 3 11 #x048)   ; arm11-log[18] = #x59
    (emit-ldr 1 4 #x100)    ; readback PDN_LGR_SOCMODE = 5
    (emit-str 1 11 #x04C)   ; arm11-log[19] = 5
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x59)

    ;; 5) Kick ARM9 via PXI11->9 (#x10163000) & wait for ARM9 CFG9/OTP/PRNG completion on GIC SPI #x50
    (emit-lit 0 #x10163000) ; PXI11 base
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)    ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x000)    ; PXI_SYNC11 IRQ_EN
    (emit-lit 1 #x8900CAFE)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram-out)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 1 = shared FCRAM base (#x20008000)
    (emit-mov 1 #x89)
    (emit-strb 1 0 #x001)   ; PXI_SYNC11 byte 1 = sync byte #x89
    (emit-mov 1 #xA0)
    (emit-strb 1 0 #x003)   ; PXI_SYNC11 byte 3 = IRQ_EN | trigger -> ARM9 IRQ9 #12
    (emit-wfi)              ; wait for ARM9 PXI_SYNC9 -> MPCore GIC SPI #x50
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x50
    (emit-str 3 11 #x050)   ; arm11-log[20] = #x50
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x50)
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC11 byte 0 -> #x8A
    (emit-str 2 11 #x054)   ; arm11-log[21] = #x8A
    (emit-ldr 4 0 #x00C)    ; PXI_RECV11 word 0 = ack token (#x8900ACE9)
    (emit-str 4 11 #x058)   ; arm11-log[22]
    (emit-ldr 5 0 #x00C)    ; PXI_RECV11 word 1 = OTP word 0 (#x4F545039)
    (emit-str 5 11 #x05C)   ; arm11-log[23]
    (emit-ldr 6 0 #x00C)    ; PXI_RECV11 word 2 = PRNG word 0 (#x87985AA5)
    (emit-str 6 11 #x060)   ; arm11-log[24]

    ;; Live on-CPU ARM11 XOR verification of ARM9 FCRAM + ARM11 Y2R/CSND/PDC results (diff == 0)
    (emit-mov 8 0)          ; r8 = diff accumulator
    (emit-lit 9 fcram-out)
    (emit-ldr 1 9 #x000)    ; FCRAM[0] = OTP word 0 (#x4F545039)
    (emit-eor 1 1 5)
    (emit-orr 8 8 1)
    (emit-ldr 1 9 #x00C)    ; FCRAM[3] = N3DS ext WRAM readback (#x9E3D8901)
    (emit-lit 2 #x9E3D8901)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 9 #x018)    ; FCRAM[6] = PRNG word 0 (#x87985AA5)
    (emit-eor 1 1 6)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x024)   ; Y2R pixel 0 (#xA46484FF)
    (emit-lit 2 #xA46484FF)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x038)   ; CSND Right capture word 0 (#x10000800)
    (emit-lit 2 #x10000800)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-str 8 11 #x064)   ; arm11-log[25] = diff (0)

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM946E-S program at #x00000100 (ITCM, literal pool #x00000400) ----
    (setq *emit-arm9* 1
          *emit-pc* #x00000100
          *emit-lit* #x00000400)

    ;; r0 = PXI9 (#x10008000), r10 = IRQ9 (#x10001000), r11 = arm9-log (#x08004000)
    (emit-lit 0 #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 arm9-log)

    ;; 1) Woken from WFI by ARM11 PXI_SYNC11 (IRQ9 #12): read & W1C ack IRQ9_IF, pop PXI request
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x000)   ; arm9-log[0] = #x00001000
    (emit-str 3 10 #x004)   ; W1C ack IRQ9_IF bit 12
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC9 byte 0 -> #x89
    (emit-str 2 11 #x004)   ; arm9-log[1] = #x89
    (emit-ldr 1 0 #x00C)    ; PXI_RECV9 word 0 = token (#x8900CAFE)
    (emit-str 1 11 #x008)   ; arm9-log[2] = #x8900CAFE
    (emit-ldr 9 0 #x00C)    ; r9 = FCRAM output base (#x20008000)
    (emit-str 9 11 #x00C)   ; arm9-log[3] = #x20008000

    ;; 2) Read live OTP fuse memory (#x10012000..#x10012004) before SYSPROT9 lock
    (emit-lit 5 #x10012000)
    (emit-ldr 6 5 #x000)    ; r6 = OTP word 0 (#x4F545039)
    (emit-str 6 9 #x000)    ; FCRAM[0]
    (emit-ldr 1 5 #x004)    ; OTP word 1 (#x33445389)
    (emit-str 1 9 #x004)    ; FCRAM[1]

    ;; 3) Exercise live CFG9_CARDPOWER (#x10000010: write 1 -> reads back 2)
    ;;    and CFG9_EXTMEMCNT9 (#x10000200 = 1 -> unlocks N3DS ext ARM9 WRAM #x08100000)
    (emit-lit 5 #x10000000)
    (emit-mov 1 #x01)
    (emit-strb 1 5 #x010)   ; CFG9_CARDPOWER power-on request (1 -> 2)
    (emit-ldr 1 5 #x010)    ; readback = 2
    (emit-str 1 9 #x008)    ; FCRAM[2] = 2
    (emit-mov 1 #x01)
    (emit-str 1 5 #x200)    ; CFG9_EXTMEMCNT9 = 1 (enable N3DS +512 KiB ARM9 WRAM)
    (emit-lit 4 #x08100000) ; extended ARM9 WRAM base
    (emit-lit 1 #x9E3D8901)
    (emit-str 1 4 #x000)
    (emit-ldr 2 4 #x000)    ; readback #x9E3D8901
    (emit-str 2 9 #x00C)    ; FCRAM[3] = #x9E3D8901

    ;; 4) Exercise live CFG9_BOOTENV (#x10010000), CFG9_UNITINFO (#x10010010), and PRNG (#x10011000)
    (emit-lit 5 #x10010000)
    (emit-mov 1 #x07)
    (emit-str 1 5 #x000)    ; CFG9_BOOTENV = 7
    (emit-ldr 1 5 #x000)
    (emit-str 1 9 #x010)    ; FCRAM[4] = 7
    (emit-mov 1 #x01)
    (emit-str 1 5 #x010)    ; CFG9_UNITINFO = 1
    (emit-ldr 1 5 #x010)
    (emit-str 1 9 #x014)    ; FCRAM[5] = 1
    (emit-lit 5 #x10011000) ; ARM9 PRNG base
    (emit-ldr 7 5 #x000)    ; r7 = PRNG[0] (#x87985AA5)
    (emit-str 7 9 #x018)    ; FCRAM[6] = #x87985AA5
    (emit-ldr 1 5 #x000)    ; PRNG[1] (#x155B24A3)
    (emit-str 1 11 #x010)   ; arm9-log[4] = #x155B24A3

    ;; 5) Lock OTP read access via CFG9_SYSPROT9 (#x10000000 = 2) and log readback
    (emit-lit 5 #x10000000)
    (emit-mov 1 #x02)
    (emit-strb 1 5 #x000)   ; CFG9_SYSPROT9 |= 2 (OTP locked)
    (emit-ldr 1 5 #x000)    ; readback = 2
    (emit-str 1 9 #x01C)    ; FCRAM[7] = 2

    ;; 6) Send reply token + OTP word 0 + PRNG word 0 over PXI9->11 and pulse PXI_SYNC9 -> SPI #x50
    (emit-lit 1 #x8900ACE9)
    (emit-str 1 0 #x008)    ; PXI_SEND9 word 0 = ack token
    (emit-str 6 0 #x008)    ; PXI_SEND9 word 1 = OTP word 0 (#x4F545039)
    (emit-str 7 0 #x008)    ; PXI_SEND9 word 2 = PRNG word 0 (#x87985AA5)
    (emit-lit 1 #xA0008A00) ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #x8A
    (emit-str 1 0 #x000)    ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0

    (setq arm9-park-pc *emit-pc*)
    (emit-park)

    ;; Launch ARM11 Core 0 running and ARM946E-S halted in WFI waiting for ARM11 PXI_SYNC11
    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x00000100
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 1)

    ;; Phase 1: ARM11 configures LCD + PDC0/PDC1 and halts in WFI waiting for VBlank
    (dotimes (i 120) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 1)
    (check-eq 2 (arm-halted *arm9*) 1)

    ;; Trigger live VBlank pulse -> raises PDC0 SPI #x2A & PDC1 SPI #x2B, waking ARM11 Core 0
    (pdc-on-vblank)

    ;; Phase 2: Complete PDC VBlank acks, Y2R, CSND stereo capture, CFG11/PDN, and ARM9 CFG9/OTP/PRNG handshake
    (dotimes (i 400) (lle-step))

    ;; Verify both CPUs executed live code and parked cleanly with zero pending IRQs
    (check-eq 3  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 4  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 5  (arm-pc *arm11-0*) arm11-park-pc)
    (check-eq 6  (arm-pc *arm9*) arm9-park-pc)
    (check-eq 7  (arm-halted *arm11-0*) 0)
    (check-eq 8  (arm-halted *arm9*) 0)
    (check-eq 9  (arm-irq-line *arm11-0*) 0)
    (check-eq 10 (arm-irq-line *arm9*) 0)
    (check-eq 11 (lle-read32 1 #x10001004) 0)
    (check-eq 12 (lle-read32 0 #x17E0010C) 1023)

    ;; Verify ARM11 Core 0 log (LCD, PDC0/PDC1 LUT + VBlank SPI #x2A/#x2B, Y2R SPI #x4B + RGB,
    ;; CSND stereo capture, CFG11/PDN + SOCMODE SPI #x59, PXI SPI #x50, diff==0)
    (check-eq 13 (lle-read32 0 (+ arm11-log #x00)) #x01AABBCC)
    (check-eq 14 (lle-read32 0 (+ arm11-log #x04)) #x00000028)
    (check-eq 15 (lle-read32 0 (+ arm11-log #x08)) #x00ABCDEF)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x0C)) #x0000002A)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x10)) #x00020011)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x14)) #x0000002B)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x18)) #x00020000)
    (check-eq 20 (lle-read32 0 (+ arm11-log #x1C)) #x0000004B)
    (check-eq 21 (lle-read32 0 (+ arm11-log #x20)) #x60000000)
    (check-eq 22 (lle-read32 0 (+ arm11-log #x24)) #xA46484FF)
    (check-eq 23 (lle-read32 0 (+ arm11-log #x28)) #xDCC8FFFF)
    (check-eq 24 (lle-read32 0 (+ arm11-log #x2C)) #x00000000)
    (check-eq 25 (lle-read32 0 (+ arm11-log #x30)) #x20001000)
    (check-eq 26 (lle-read32 0 (+ arm11-log #x34)) #xFC00F800)
    (check-eq 27 (lle-read32 0 (+ arm11-log #x38)) #x10000800)
    (check-eq 28 (lle-read32 0 (+ arm11-log #x3C)) #xFE00FC00)
    (check-eq 29 (lle-read32 0 (+ arm11-log #x40)) #x00000007)
    (check-eq 30 (lle-read32 0 (+ arm11-log #x44)) #x00000007)
    (check-eq 31 (lle-read32 0 (+ arm11-log #x48)) #x00000059)
    (check-eq 32 (lle-read32 0 (+ arm11-log #x4C)) #x00000005)
    (check-eq 33 (lle-read32 0 (+ arm11-log #x50)) #x00000050)
    (check-eq 34 (lle-read32 0 (+ arm11-log #x54)) #x0000008A)
    (check-eq 35 (lle-read32 0 (+ arm11-log #x58)) #x8900ACE9)
    (check-eq 36 (lle-read32 0 (+ arm11-log #x5C)) #x4F545039)
    (check-eq 37 (lle-read32 0 (+ arm11-log #x60)) #x87985AA5)
    (check-eq 38 (lle-read32 0 (+ arm11-log #x64)) #x00000000)

    ;; Verify ARM946E-S log (PXI IRQ9 #12, sync #x89, token, FCRAM addr, PRNG[1])
    (check-eq 39 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 40 (lle-read32 1 (+ arm9-log #x04)) #x00000089)
    (check-eq 41 (lle-read32 1 (+ arm9-log #x08)) #x8900CAFE)
    (check-eq 42 (lle-read32 1 (+ arm9-log #x0C)) fcram-out)
    (check-eq 43 (lle-read32 1 (+ arm9-log #x10)) #x155B24A3)

    ;; Verify ARM9 OTP/CFG9/PRNG outputs in shared FCRAM (#x20008000..#x2000801C)
    (check-eq 44 (lle-read32 0 (+ fcram-out #x00)) #x4F545039)
    (check-eq 45 (lle-read32 0 (+ fcram-out #x04)) #x33445389)
    (check-eq 46 (lle-read32 0 (+ fcram-out #x08)) #x00000002)
    (check-eq 47 (lle-read32 0 (+ fcram-out #x0C)) #x9E3D8901)
    (check-eq 48 (lle-read32 0 (+ fcram-out #x10)) #x00000007)
    (check-eq 49 (lle-read32 0 (+ fcram-out #x14)) #x00000001)
    (check-eq 50 (lle-read32 0 (+ fcram-out #x18)) #x87985AA5)
    (check-eq 51 (lle-read32 0 (+ fcram-out #x1C)) #x00000002)

    ;; Verify hardware state side effects (PDC0 selected FB A1, PDN gates, SYSPROT9 OTP lock)
    (check-eq 52 (aref *pdc-lt1* 0) #x18100000)
    (check-eq 53 (aref *pdc-sel* 0) 1)
    (check-eq 54 *pdn-i2s-cnt* 3)
    (check-eq 55 *pdn-camera-cnt* 1)
    (check-eq 56 *cfg9-sysprot9* 2)

    ;; Verify zero faults and zero unmapped accesses across the entire live dual-CPU run
    (check-eq 57 *lle-fault* 0)
    (check-eq 58 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-dualcpu-pdc-csnd-y2r-cfg-batch89)
  (when (/= *fail* 0)
    (error "ctr_lle_live_dualcpu_pdc_csnd_y2r_cfg_batch89 failed"))
  (say 0 "ctr_lle_live_dualcpu_pdc_csnd_y2r_cfg_batch89: PASS")
  nil)

(main)
