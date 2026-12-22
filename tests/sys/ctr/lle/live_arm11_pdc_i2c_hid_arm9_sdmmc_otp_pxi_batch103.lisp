;;;; live_arm11_pdc_i2c_hid_arm9_sdmmc_otp_pxi_batch103.lisp - 3DS (CTR) LLE Batch 103:
;;;;   Live Dual-CPU ARM11 Core 0 + ARM946E-S Integration via lle-step:
;;;;   - Live ARM11 Core 0 (#x1FF80100):
;;;;     1) Configures PDC0 (Top LCD, #x10400400) & PDC1 (Bottom LCD, #x10400500) dual-screen
;;;;        framebuffer base, stride, format, buffer select, and VBlank IRQ unmask; reads back
;;;;        PDC0/PDC1 config registers on-CPU; halts in WFI waiting for live VBlank
;;;;        (pdc-on-vblank -> GIC SPI #x2A/#x2B), wakes and acknowledges both PDC0 (#x2A) and
;;;;        PDC1 (#x2B) VBlank IRQs cleanly.
;;;;     2) Executes live I2C1 (#x10144000) MCU (#x4A) bus transactions: reads FW major/minor
;;;;        (#x00/#x01) with GIC SPI #x55 ack, reads battery %/voltage (#x0B/#x0D), and reads
;;;;        seeded RTC seconds (#x30 -> BCD #x45).
;;;;     3) Reads seeded HID_PAD (#x10146000 -> #x0BFA), triggers & acknowledges HID_PADIRQ
;;;;        AND-mode GIC SPI #x68, reads GPIO (#x10147000) bank 1 input (#x0001), and writes/reads
;;;;        back GPIO bank 2 (#xA355103C).
;;;;     4) Kicks ARM9 via PXI11->9 (#x10163000) with request token (#x1030CAFE) and FCRAM buffers
;;;;        (#x20008000 SD sector buffer, #x20008400 output struct), halts in WFI waiting for
;;;;        ARM9 PXI_SYNC9 (GIC SPI #x50), and verifies all ARM9 + ARM11 results on-CPU (diff == 0).
;;;;   - Live ARM946E-S (#x00000100):
;;;;     Wakes from WFI on PXI_SYNC11 (IRQ9 #12), pops PXI request & FCRAM addresses, runs live
;;;;     TMIO0 (#x10006000) SD CMD2 (CID) + multi-block CMD18 read of a seeded 512-byte sector
;;;;     (2 x 256B blocks = 128 words -> #x20008000..#x200081FC) with DATA_END IRQ9 #16 ack,
;;;;     verifies sector header (#x53443133) & footer (#xCAFE103F) on-CPU, computes the 32-bit XOR
;;;;     digest (#x992520F1), runs eMMC port 1 CMD2 (CID), reads OTP (#x10012000..#x10012004) and
;;;;     PRNG (#x10011000) words, and sends ACK (#x1030ACE9) + digest + (OTP[0] ^ PRNG[0]) over
;;;;     PXI9->11 + PXI_SYNC9 -> ARM11 GIC SPI #x50 wake.
;;;;   - Verifies clean dual-CPU park, zero pending IRQs/GIC state, *lle-fault* == 0,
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

(defun emit-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE1A00000 (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1C000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-ldrh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1D000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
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

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand imm8 #xFF)))
  nil)

(defun emit-bne-back (target)
  (declare (type u32 target))
  (let* ((back (ash (- (+ *emit-pc* 8) target) -2))
         (imm24 (logand (- #x01000000 back) #x00FFFFFF)))
    (declare (type u32 back imm24))
    (emit-w (logior #x1A000000 imm24)))
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun sd-write-word (off val)
  (declare (type u32 off val))
  (tmio-sd-write-byte (+ off 0) (logand val #xFF))
  (tmio-sd-write-byte (+ off 1) (logand (ash val -8) #xFF))
  (tmio-sd-write-byte (+ off 2) (logand (ash val -16) #xFF))
  (tmio-sd-write-byte (+ off 3) (logand (ash val -24) #xFF))
  nil)

(defun test-live-arm11-pdc-i2c-hid-arm9-sdmmc-otp-pxi-batch103 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram-sd  #x20008000)
        (fcram-out #x20008400)
        (arm9-log  #x08004000)
        (arm11-log #x1FF80B00)
        (arm9-loop-pc 0)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram-sd fcram-out arm9-log arm11-log
                       arm9-loop-pc arm9-park-pc arm11-park-pc))

    ;; Enable MPCore GIC SPIs on ARM11 Core 0:
    ;;   PDC0 (#x2A), PDC1 (#x2B), PXI_SYNC9 (#x50), I2C1/MCU (#x55), HID_PADIRQ (#x68)
    (gic-enable-core-id #x2A 0)
    (gic-enable-core-id #x2B 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x55 0)
    (gic-enable-core-id #x68 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11) and #16 (TMIO0 SD/eMMC)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 12) (ash 1 16)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero shared FCRAM buffers and CPU result logs
    (dotimes (i 128)
      (lle-write32 0 (+ fcram-sd (* i 4)) 0))
    (dotimes (i 32)
      (lle-write32 0 (+ fcram-out (* i 4)) 0)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))

    ;; Seed TMIO0 SD card image sector 2 (LBA 2 -> byte offset #x400..#x5FF, 512 bytes = 128 words)
    ;; Full 128-word XOR digest = #x992520F1
    (tmio-sd-clear)
    (sd-write-word #x400 #x53443133) ; header "SD13"
    (dotimes (i 126)
      (let ((idx (+ i 1)))
        (declare (type u32 idx))
        (sd-write-word (+ #x400 (* idx 4)) (+ #x10300000 (* idx #x00010003)))))
    (sd-write-word #x5FC #xCAFE103F) ; footer
    (tmio-sd-set-inserted 1)

    ;; Seed OTP fuse memory (mapped read-only to ARM9 at #x10012000..#x100120FF)
    (mem-write 32 (+ +otp+ #x00) #x4F545033 :le) ; "OTP3"
    (mem-write 32 (+ +otp+ #x04) #x334453A3 :le)

    ;; Seed MCU RTC epoch = 12:34:45 UTC (BCD seconds #x45 at MCU reg #x30)
    (rtc-set-epoch *rtc* (+ (* 12 3600) (* 34 60) 45))

    ;; Seed HID button state (bits 0, 2, 10 -> active-low HID_PAD = #x0BFA)
    ;; and GPIO bank 1 bit 0 input = 1
    (hid-set-buttons #x0405)
    (gpio-set-input 1 0 1)

    ;; ---- Assemble live ARM11 Core 0 program at #x1FF80100 (literal pool #x1FF80700) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80700)

    ;; r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF80B00)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)

    ;; 1) Live PDC0 (Top LCD, #x10400400) & PDC1 (Bottom LCD, #x10400500) dual-screen
    ;;    framebuffer base/stride/format config, on-CPU readbacks, and VBlank SPI #x2A/#x2B
    (emit-lit 4 #x10400400) ; PDC0 base (PDC1 at +0x100)
    (emit-lit 1 #x019000F0) ; Top 400x240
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
    (emit-str 1 4 #x078)    ; PDC0_SEL = 1 (select A1)
    (emit-lit 1 #x00000500) ; unmask VBlank (bit 1), mask HBlank/Err (bits 0,2)
    (emit-str 1 4 #x074)    ; PDC0_INT

    (emit-lit 1 #x014000F0) ; Bottom 320x240
    (emit-str 1 4 #x15C)    ; PDC1_FB_SIZE
    (emit-lit 1 #x18200000)
    (emit-str 1 4 #x168)    ; PDC1_FB_A0
    (emit-mov 1 #x02)
    (emit-str 1 4 #x170)    ; PDC1_FB_FMT = RGB565 (2)
    (emit-lit 1 #x000001E0) ; stride 480 (240*2)
    (emit-str 1 4 #x190)    ; PDC1_FB_STEP
    (emit-lit 1 #x00000500)
    (emit-str 1 4 #x174)    ; PDC1_INT

    ;; Read back PDC0/PDC1 config registers on-CPU before VBlank WFI
    (emit-ldr 1 4 #x06C)    ; PDC0_FB_A1 = #x18100000
    (emit-str 1 11 #x000)   ; arm11-log[0]
    (emit-ldr 1 4 #x090)    ; PDC0_FB_STEP = #x000002D0
    (emit-str 1 11 #x004)   ; arm11-log[1]
    (emit-ldr 1 4 #x168)    ; PDC1_FB_A0 = #x18200000
    (emit-str 1 11 #x008)   ; arm11-log[2]
    (emit-ldr 1 4 #x170)    ; PDC1_FB_FMT = #x00000002
    (emit-str 1 11 #x00C)   ; arm11-log[3]
    (emit-ldr 1 4 #x190)    ; PDC1_FB_STEP = #x000001E0
    (emit-str 1 11 #x010)   ; arm11-log[4]

    ;; Halt in WFI until live VBlank raises PDC0 SPI #x2A & PDC1 SPI #x2B
    (emit-wfi)
    ;; Ack PDC0 VBlank GIC SPI #x2A
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2A
    (emit-str 3 11 #x014)   ; arm11-log[5] = #x2A
    (emit-ldr 1 4 #x078)    ; PDC0_SEL -> #x00020011 (sel=1, VBlank stat bit 17)
    (emit-str 1 11 #x018)   ; arm11-log[6] = #x00020011
    (emit-lit 1 #x00020001) ; clear VBlank stat bit 17, keep sel=1 -> deasserts SPI #x2A
    (emit-str 1 4 #x078)
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x2A)
    ;; Ack PDC1 VBlank GIC SPI #x2B
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2B
    (emit-str 3 11 #x01C)   ; arm11-log[7] = #x2B
    (emit-ldr 1 4 #x178)    ; PDC1_SEL -> #x00020000 (sel=0, VBlank stat bit 17)
    (emit-str 1 11 #x020)   ; arm11-log[8] = #x00020000
    (emit-lit 1 #x00020000) ; clear VBlank stat bit 17 -> deasserts SPI #x2B
    (emit-str 1 4 #x178)
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x2B)

    ;; 2) Live I2C1 (#x10144000) MCU (#x4A) FW version (#x00/#x01 + SPI #x55),
    ;;    battery %/voltage (#x0B/#x0D), and RTC seconds (#x30)
    (emit-lit 4 #x10144000) ; I2C1 base
    (emit-lit 1 #x00008294) ; DATA=#x94 (0x4A<<1|0), CNT=#x82 (ENABLE|START)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008000) ; DATA=#x00 (FW major reg), CNT=#x80 (ENABLE)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) ; DATA=#x95 (0x4A<<1|1), CNT=#x82 (ENABLE|START)
    (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0)       ; ENABLE|DIR_READ|ACK
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; FW major = #x01
    (emit-str 1 11 #x028)   ; arm11-log[10]
    (emit-mov 1 #xE1)       ; ENABLE|IRQ_EN|DIR_READ|STOP -> raises GIC SPI #x55
    (emit-strb 1 4 #x01)
    (emit-ldrb 2 4 #x00)    ; FW minor = #x00
    (emit-str 2 11 #x02C)   ; arm11-log[11]
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x55
    (emit-str 3 11 #x024)   ; arm11-log[9] = #x55
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x55)

    ;; Multi-byte read reg #x0B (battery %=#x50), #x0C (frac=#x00), #x0D (voltage=#x26)
    (emit-lit 1 #x00008294)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000800B)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295)
    (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0)
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; battery % = #x50
    (emit-str 1 11 #x030)   ; arm11-log[12]
    (emit-mov 1 #xB0)
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; battery frac (discard)
    (emit-mov 1 #xA1)       ; ENABLE|DIR_READ|STOP
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; battery voltage = #x26
    (emit-str 1 11 #x034)   ; arm11-log[13]

    ;; Read MCU RTC seconds (#x30 -> BCD #x45)
    (emit-lit 1 #x00008294)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008030)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295)
    (emit-strh 1 4 #x00)
    (emit-mov 1 #xA1)
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; RTC seconds = #x45
    (emit-str 1 11 #x038)   ; arm11-log[14]

    ;; 3) Live HID_PAD (#x10146000) button read + HID_PADIRQ AND-mode GIC SPI #x68 ack
    ;;    and live GPIO (#x10147000) bank 1 input + bank 2 32-bit R/W
    (emit-lit 4 #x10146000)
    (emit-ldrh 1 4 #x00)    ; HID_PAD -> #x0BFA
    (emit-str 1 11 #x03C)   ; arm11-log[15]
    (emit-lit 1 #x0000C405) ; HID_PADIRQ: AND | EN | mask #x0405 -> raises GIC SPI #x68
    (emit-strh 1 4 #x02)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x68
    (emit-str 3 11 #x040)   ; arm11-log[16] = #x68
    (emit-mov 1 0)
    (emit-strh 1 4 #x02)    ; clear HID_PADIRQ -> deasserts SPI #x68
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x68)

    (emit-lit 4 #x10147000) ; GPIO base
    (emit-ldrh 1 4 #x10)    ; GPIO bank 1 data -> #x0001
    (emit-str 1 11 #x044)   ; arm11-log[17]
    (emit-lit 1 #xA355103C)
    (emit-str 1 4 #x20)     ; GPIO bank 2 data/dir
    (emit-ldr 2 4 #x20)     ; read back #xA355103C
    (emit-str 2 11 #x048)   ; arm11-log[18]

    ;; 4) Kick ARM9 via PXI11->9 (#x10163000) & wait in WFI for ARM9 completion on GIC SPI #x50
    (emit-lit 0 #x10163000) ; PXI11 base
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)    ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x000)    ; PXI_SYNC11 IRQ_EN
    (emit-lit 1 #x1030CAFE)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram-sd)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 1 = SD 512B FCRAM buffer (#x20008000)
    (emit-lit 1 fcram-out)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 2 = output struct (#x20008400)
    (emit-mov 1 #xA3)
    (emit-strb 1 0 #x001)   ; PXI_SYNC11 byte 1 = sync byte #xA3
    (emit-mov 1 #xA0)
    (emit-strb 1 0 #x003)   ; PXI_SYNC11 byte 3 = IRQ_EN | trigger -> ARM9 IRQ9 #12
    (emit-wfi)              ; wait for ARM9 PXI_SYNC9 -> MPCore GIC SPI #x50
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x50
    (emit-str 3 11 #x04C)   ; arm11-log[19] = #x50
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x50)
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC11 byte 0 -> #xA4
    (emit-str 2 11 #x050)   ; arm11-log[20] = #xA4
    (emit-ldr 4 0 #x00C)    ; PXI_RECV11 word 0 = ACK (#x1030ACE9)
    (emit-str 4 11 #x054)   ; arm11-log[21]
    (emit-ldr 5 0 #x00C)    ; PXI_RECV11 word 1 = SD 512B sector XOR digest (#x992520F1)
    (emit-str 5 11 #x058)   ; arm11-log[22]
    (emit-ldr 6 0 #x00C)    ; PXI_RECV11 word 2 = OTP[0] ^ PRNG[0] (#xC8CC0A96)
    (emit-str 6 11 #x05C)   ; arm11-log[23]

    ;; 5) Live on-CPU ARM11 verification (accumulate XOR diff into r8 -> must be 0)
    (emit-lit 2 #x1030ACE9) ; ACK token
    (emit-eor 8 4 2)
    (emit-lit 2 #x992520F1) ; expected 512B SD sector XOR digest
    (emit-eor 1 5 2)
    (emit-orr 8 8 1)
    (emit-lit 2 #xC8CC0A96) ; expected OTP[0] ^ PRNG[0]
    (emit-eor 1 6 2)
    (emit-orr 8 8 1)
    ;; Check FCRAM SD sector header (#x20008000) & footer (#x200081FC)
    (emit-lit 7 fcram-sd)
    (emit-ldr 1 7 #x000)    ; header = #x53443133
    (emit-lit 2 #x53443133)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x1FC)    ; footer = #xCAFE103F
    (emit-lit 2 #xCAFE103F)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    ;; Check FCRAM output struct (CIDs, OTP[0], PRNG[0], digest, ARM9 hdr/ftr diff == 0)
    (emit-lit 7 fcram-out)
    (emit-ldr 1 7 #x000)    ; SD CID word 0 (#x53444843)
    (emit-lit 2 #x53444843)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x004)    ; eMMC CID word 0 (#x12345678)
    (emit-lit 2 #x12345678)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x008)    ; OTP[0] (#x4F545033)
    (emit-ldr 2 7 #x010)    ; PRNG[0] (#x87985AA5)
    (emit-eor 1 1 2)        ; OTP[0] ^ PRNG[0]
    (emit-eor 1 1 6)        ; must match PXI word 2
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x018)    ; FCRAM SD digest
    (emit-eor 1 1 5)        ; must match PXI word 1
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x01C)    ; ARM9 on-CPU header/footer diff (must be 0)
    (emit-orr 8 8 1)
    ;; Spot-check ARM11 PDC0, I2C1 MCU, HID, GPIO readbacks
    (emit-ldr 1 11 #x000)   ; PDC0_FB_A1 = #x18100000
    (emit-lit 2 #x18100000)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x030)   ; MCU battery % = #x50
    (emit-mov 2 #x50)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x038)   ; MCU RTC sec = #x45
    (emit-mov 2 #x45)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x03C)   ; HID_PAD = #x0BFA
    (emit-lit 2 #x00000BFA)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x048)   ; GPIO bank 2 = #xA355103C
    (emit-lit 2 #xA355103C)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-str 8 11 #x060)   ; arm11-log[24] = 0 on bit-for-bit match

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM946E-S program at #x00000100 (ITCM, literal pool #x00000500) ----
    (setq *emit-arm9* 1
          *emit-pc* #x00000100
          *emit-lit* #x00000500)

    ;; r0 = PXI9 (#x10008000), r10 = IRQ9 (#x10001000), r11 = arm9-log (#x08004000)
    (emit-lit 0 #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 arm9-log)

    ;; 1) Woken from WFI on IRQ9 #12: ack IRQ9_IF, read PXI_SYNC9 byte 0, pop request & FCRAM bases
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x000)   ; arm9-log[0]
    (emit-str 3 10 #x004)   ; W1C ack IRQ9_IF bit 12
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC9 byte 0 -> #xA3
    (emit-str 2 11 #x004)   ; arm9-log[1]
    (emit-ldr 1 0 #x00C)    ; PXI_RECV9 word 0 = #x1030CAFE
    (emit-str 1 11 #x008)   ; arm9-log[2]
    (emit-ldr 6 0 #x00C)    ; r6 = fcram-sd (#x20008000)
    (emit-str 6 11 #x00C)   ; arm9-log[3]
    (emit-ldr 9 0 #x00C)    ; r9 = fcram-out (#x20008400)
    (emit-str 9 11 #x010)   ; arm9-log[4]

    ;; 2) Live TMIO0 (#x10006000) SD CMD2 (CID) + Multi-Block CMD18 512B Sector Read (2 x 256B = 128 words)
    (emit-lit 5 #x10006000) ; TMIO0 base
    (emit-lit 1 #x0000FFFA) ; unmask bit 0 (CMD_RESP_END) & bit 2 (DATA_END)
    (emit-strh 1 5 #x20)    ; SD_MASK0
    (emit-strh 1 5 #x1C)    ; clear SD_STAT0 bits 0 & 2
    (emit-mov 1 0)
    (emit-strh 1 5 #x02)    ; SD_PORTSEL = 0 (SD)
    (emit-str 1 5 #x004)    ; SD_ARG0/1 = 0
    (emit-mov 1 2)
    (emit-strh 1 5 #x00)    ; SD_CMD = CMD2 (ALL_SEND_CID) -> raises IRQ9 #16
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00010000 (bit 16)
    (emit-str 3 11 #x014)   ; arm9-log[5]
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)    ; clear SD_STAT0 bit 0
    (emit-str 3 10 #x004)   ; W1C ack IRQ9_IF bit 16
    (emit-ldr 1 5 #x00C)    ; SD_RESP0/1 = #x53444843 ("SDHC")
    (emit-str 1 9 #x000)    ; fcram-out[0]

    ;; Configure DATA32 multi-block read: 2 blocks x 256 bytes = 512 bytes (128 words) from LBA 2
    (emit-mov 1 2)
    (emit-str 1 5 #x100)    ; SD_DATA32_CTL = bit 1 (DATA32 enable)
    (emit-lit 1 #x00000100)
    (emit-str 1 5 #x104)    ; SD_DATA32_BLKLEN = 256 bytes
    (emit-mov 1 2)
    (emit-str 1 5 #x108)    ; SD_DATA32_BLKCNT = 2 blocks (total = 512 bytes)
    (emit-mov 1 2)
    (emit-str 1 5 #x004)    ; SD_ARG0/1 = 2 (LBA 2 -> byte offset #x400)
    (emit-mov 1 18)
    (emit-strh 1 5 #x00)    ; SD_CMD = CMD18 (READ_MULTIPLE_BLOCK) -> raises IRQ9 #16
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x004)   ; W1C ack CMD_RESP_END IRQ9 #16

    ;; Drain 128 words (512 bytes) into fcram-sd (r2) and accumulate XOR digest in r8 (unrolled x4)
    (emit-mov-reg 2 6)      ; r2 = write pointer starting at fcram-sd (#x20008000)
    (emit-mov 8 0)          ; r8 = XOR digest = 0
    (emit-mov 7 32)         ; r7 = 32 iterations x 4 words = 128 words (512 bytes)
    (setq arm9-loop-pc *emit-pc*)
    (dotimes (u 4)
      (emit-ldr 1 5 #x10C)
      (emit-str-post 1 2 4)
      (emit-eor 8 8 1))
    (emit-subs-imm 7 7 1)
    (emit-bne-back arm9-loop-pc)

    ;; Verify multi-block countdown (SD_DATA32_BLKCNT == 0) and DATA_END IRQ9 #16
    (emit-ldr 1 5 #x108)    ; SD_DATA32_BLKCNT -> 0
    (emit-str 1 11 #x018)   ; arm9-log[6]
    (emit-ldrh 1 5 #x1C)    ; SD_STAT0 (bit 2 DATA_END set)
    (emit-str 1 11 #x01C)   ; arm9-log[7]
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00010000 (bit 16)
    (emit-str 3 11 #x020)   ; arm9-log[8]
    (emit-lit 1 #x0000FFFA)
    (emit-strh 1 5 #x1C)    ; clear SD_STAT0 bits 0 & 2
    (emit-str 3 10 #x004)   ; W1C ack IRQ9_IF bit 16

    ;; Store XOR digest and verify sector header/footer on-CPU on ARM9
    (emit-str 8 9 #x018)    ; fcram-out[6] = SD sector XOR digest (#x992520F1)
    (emit-ldr 1 6 #x000)    ; fcram-sd[0] = header (#x53443133)
    (emit-lit 2 #x53443133)
    (emit-eor 4 1 2)
    (emit-ldr 1 6 #x1FC)    ; fcram-sd[127] = footer (#xCAFE103F)
    (emit-lit 2 #xCAFE103F)
    (emit-eor 1 1 2)
    (emit-orr 4 4 1)
    (emit-str 4 9 #x01C)    ; fcram-out[7] = 0 on header/footer match

    ;; Live TMIO0 port 1 (eMMC): CMD2 (ALL_SEND_CID)
    (emit-mov 1 1)
    (emit-strh 1 5 #x02)    ; SD_PORTSEL = 1 (eMMC)
    (emit-mov 1 0)
    (emit-str 1 5 #x004)    ; SD_ARG0/1 = 0
    (emit-mov 1 2)
    (emit-strh 1 5 #x00)    ; SD_CMD = CMD2 -> raises IRQ9 #16
    (emit-ldr 1 5 #x00C)    ; eMMC CID word 0 (#x12345678)
    (emit-str 1 9 #x004)    ; fcram-out[1]
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x004)   ; W1C ack IRQ9_IF bit 16

    ;; 3) Read live OTP (#x10012000..#x10012004) & PRNG (#x10011000) words
    (emit-lit 5 #x10012000)
    (emit-ldr 3 5 #x000)    ; r3 = OTP[0] (#x4F545033)
    (emit-str 3 9 #x008)    ; fcram-out[2]
    (emit-ldr 1 5 #x004)    ; OTP[1] (#x334453A3)
    (emit-str 1 9 #x00C)    ; fcram-out[3]
    (emit-lit 5 #x10011000)
    (emit-ldr 2 5 #x000)    ; r2 = PRNG[0] (#x87985AA5)
    (emit-str 2 9 #x010)    ; fcram-out[4]
    (emit-ldr 1 5 #x000)    ; PRNG[1] (#x155B24A3)
    (emit-str 1 9 #x014)    ; fcram-out[5]
    (emit-eor 3 3 2)        ; r3 = OTP[0] ^ PRNG[0] (#xC8CC0A96)

    ;; 4) Send ACK + SD digest + (OTP[0] ^ PRNG[0]) over PXI9->11 and pulse PXI_SYNC9 -> SPI #x50
    (emit-lit 1 #x1030ACE9)
    (emit-str 1 0 #x008)    ; PXI_SEND9 word 0 = ACK (#x1030ACE9)
    (emit-str 8 0 #x008)    ; PXI_SEND9 word 1 = SD 512B sector XOR digest (#x992520F1)
    (emit-str 3 0 #x008)    ; PXI_SEND9 word 2 = OTP[0] ^ PRNG[0] (#xC8CC0A96)
    (emit-lit 1 #xA000A400) ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #xA4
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

    ;; Phase 1: ARM11 configures PDC0/PDC1, reads back config registers, and halts in WFI for VBlank
    (dotimes (i 120) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 1)
    (check-eq 2 (arm-halted *arm9*) 1)

    ;; Trigger live VBlank pulse -> raises PDC0 SPI #x2A & PDC1 SPI #x2B, waking ARM11 Core 0
    (pdc-on-vblank)

    ;; Phase 2: Complete PDC VBlank acks, I2C1 MCU, HID/GPIO, ARM9 TMIO0 512B SD/eMMC + OTP + PRNG + PXI
    (dotimes (i 1800) (lle-step))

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

    ;; Verify ARM11 Core 0 log (PDC0/PDC1 config + VBlank #x2A/#x2B, I2C1 MCU #x55, HID #x68, GPIO, PXI #x50, diff==0)
    (check-eq 13 (lle-read32 0 (+ arm11-log #x00)) #x18100000)
    (check-eq 14 (lle-read32 0 (+ arm11-log #x04)) #x000002D0)
    (check-eq 15 (lle-read32 0 (+ arm11-log #x08)) #x18200000)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x0C)) #x00000002)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x10)) #x000001E0)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x14)) #x0000002A)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x18)) #x00020011)
    (check-eq 20 (lle-read32 0 (+ arm11-log #x1C)) #x0000002B)
    (check-eq 21 (lle-read32 0 (+ arm11-log #x20)) #x00020000)
    (check-eq 22 (lle-read32 0 (+ arm11-log #x24)) #x00000055)
    (check-eq 23 (lle-read32 0 (+ arm11-log #x28)) #x00000001)
    (check-eq 24 (lle-read32 0 (+ arm11-log #x2C)) #x00000000)
    (check-eq 25 (lle-read32 0 (+ arm11-log #x30)) #x00000050)
    (check-eq 26 (lle-read32 0 (+ arm11-log #x34)) #x00000026)
    (check-eq 27 (lle-read32 0 (+ arm11-log #x38)) #x00000045)
    (check-eq 28 (lle-read32 0 (+ arm11-log #x3C)) #x00000BFA)
    (check-eq 29 (lle-read32 0 (+ arm11-log #x40)) #x00000068)
    (check-eq 30 (lle-read32 0 (+ arm11-log #x44)) #x00000001)
    (check-eq 31 (lle-read32 0 (+ arm11-log #x48)) #xA355103C)
    (check-eq 32 (lle-read32 0 (+ arm11-log #x4C)) #x00000050)
    (check-eq 33 (lle-read32 0 (+ arm11-log #x50)) #x000000A4)
    (check-eq 34 (lle-read32 0 (+ arm11-log #x54)) #x1030ACE9)
    (check-eq 35 (lle-read32 0 (+ arm11-log #x58)) #x992520F1)
    (check-eq 36 (lle-read32 0 (+ arm11-log #x5C)) #xC8CC0A96)
    (check-eq 37 (lle-read32 0 (+ arm11-log #x60)) #x00000000)

    ;; Verify ARM946E-S log (PXI IRQ9 #12, sync #xA3, token, FCRAM addrs, TMIO0 CMD2 & CMD18 BLKCNT==0 + DATA_END IRQ9 #16)
    (check-eq 38 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 39 (lle-read32 1 (+ arm9-log #x04)) #x000000A3)
    (check-eq 40 (lle-read32 1 (+ arm9-log #x08)) #x1030CAFE)
    (check-eq 41 (lle-read32 1 (+ arm9-log #x0C)) fcram-sd)
    (check-eq 42 (lle-read32 1 (+ arm9-log #x10)) fcram-out)
    (check-eq 43 (lle-read32 1 (+ arm9-log #x14)) #x00010000)
    (check-eq 44 (lle-read32 1 (+ arm9-log #x18)) #x00000000)
    (check-eq 45 (logand (lle-read32 1 (+ arm9-log #x1C)) #x0004) #x0004)
    (check-eq 46 (lle-read32 1 (+ arm9-log #x20)) #x00010000)

    ;; Verify ARM9 TMIO0 SD/eMMC CIDs, OTP, PRNG, SD 512B sector header/mid/footer & digest in shared FCRAM
    (check-eq 47 (lle-read32 0 (+ fcram-out #x00)) #x53444843)
    (check-eq 48 (lle-read32 0 (+ fcram-out #x04)) #x12345678)
    (check-eq 49 (lle-read32 0 (+ fcram-out #x08)) #x4F545033)
    (check-eq 50 (lle-read32 0 (+ fcram-out #x0C)) #x334453A3)
    (check-eq 51 (lle-read32 0 (+ fcram-out #x10)) #x87985AA5)
    (check-eq 52 (lle-read32 0 (+ fcram-out #x14)) #x155B24A3)
    (check-eq 53 (lle-read32 0 (+ fcram-out #x18)) #x992520F1)
    (check-eq 54 (lle-read32 0 (+ fcram-out #x1C)) #x00000000)
    (check-eq 55 (lle-read32 0 (+ fcram-sd #x000)) #x53443133)
    (check-eq 56 (lle-read32 0 (+ fcram-sd #x100)) (+ #x10300000 (* 64 #x00010003)))
    (check-eq 57 (lle-read32 0 (+ fcram-sd #x1FC)) #xCAFE103F)

    ;; Verify PDC hardware state, zero faults, and zero unmapped accesses
    (check-eq 58 (aref *pdc-lt1* 0) #x18100000)
    (check-eq 59 (aref *pdc-sel* 0) 1)
    (check-eq 60 *lle-fault* 0)
    (check-eq 61 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-pdc-i2c-hid-arm9-sdmmc-otp-pxi-batch103)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm11_pdc_i2c_hid_arm9_sdmmc_otp_pxi_batch103 failed"))
  (say 0 "ctr_lle_live_arm11_pdc_i2c_hid_arm9_sdmmc_otp_pxi_batch103: PASS")
  nil)

(main)
