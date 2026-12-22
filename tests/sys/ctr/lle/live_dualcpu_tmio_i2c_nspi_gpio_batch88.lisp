;;;; live_dualcpu_tmio_i2c_nspi_gpio_batch88.lisp - 3DS (CTR) LLE Batch 88:
;;;;   Live Dual-CPU ARM11 MPCore + ARM946E-S TMIO (SD/eMMC), I2C (MCU FW/Battery/RTC),
;;;;   NSPI (NVRAM/CODEC/FIFO) & GPIO/HID Hardware Integration via lle-step:
;;;;   - Live ARM11 MPCore:
;;;;     1) Executes live I2C Bus 1 (#x10144000, MCU #x4A) transfers: reads MCU FW major/minor (#x00/#x01)
;;;;        with transfer-complete GIC SPI #x55 ack, reads battery %/voltage (#x0B/#x0D), reads RTC seconds (#x30),
;;;;        and writes/reads back MCU free RAM (#x7F = #x88).
;;;;     2) Executes live NSPI1 (#x10142000) dev 1 NVRAM RDID (#x9F -> JEDEC #x00124020) with GIC SPI #x58 ack,
;;;;        live NSPI1 dev 0 CODEC register write/readback (page 0 reg 5 = #xA7),
;;;;        and live NSPI2 (#x10143000) generic FIFO transfer (#x501288CC).
;;;;     3) Executes live HID_PAD (#x10146000) active-low button read (#x0BFA) + HID_PADIRQ AND-mode GIC SPI #x68 ack,
;;;;        and live GPIO (#x10147000) bank 1 input readback (#x0001) + bank 2 32-bit R/W (#x55AA1357).
;;;;     4) Kicks ARM9 via PXI11->9 (#x10163000) with request token & shared FCRAM base (#x20008000),
;;;;        halts in WFI waiting for ARM9's PXI_SYNC9 GIC SPI #x50 wake, and performs live on-CPU
;;;;        verification of all ARM9 TMIO + ARM11 I2C/MCU + NSPI + HID + GPIO results.
;;;;   - Live ARM946E-S:
;;;;     Wakes from WFI on PXI_SYNC11 IRQ9 #12, pops ARM11 PXI request token & FCRAM base,
;;;;     executes live TMIO0 (#x10006000) SD CMD2 (CID -> #x20008000..#x20008004) + IRQ9 #16 ack,
;;;;     live TMIO0 SD CMD17 single-block read of LBA 2 via DATA32 FIFO (#x1000610C -> #x20008010..#x2000801C)
;;;;     + DATA_END IRQ9 #16 ack, live TMIO0 port 1 eMMC CMD2 (CID -> #x20008008..#x2000800C),
;;;;     and sends reply token + SD block words over PXI9->11 (#x10008008) + PXI_SYNC9 -> ARM11 GIC SPI #x50 wake.
;;;;   - Verifies live execution on both CPUs, clean park & IRQ/GIC state, exact TMIO/I2C/NSPI/HID/GPIO readbacks,
;;;;     *lle-fault* == 0, and *lle-unmapped* == u0.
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

(defun test-live-dualcpu-tmio-i2c-nspi-gpio-batch88 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram-out #x20008000)
        (arm9-log  #x08004000)
        (arm11-log #x1FF80800)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram-out arm9-log arm11-log arm9-park-pc arm11-park-pc))

    ;; Enable MPCore GIC SPIs on ARM11 Core 0:
    ;;   PXI_SYNC9 (#x50), I2C1/MCU (#x55), NSPI1 (#x58), HID_PADIRQ (#x68)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x55 0)
    (gic-enable-core-id #x58 0)
    (gic-enable-core-id #x68 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11) and #16 (TMIO0 SD/eMMC)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 12) (ash 1 16)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero shared FCRAM outputs and CPU result logs
    (dotimes (i 24)
      (lle-write32 0 (+ fcram-out (* i 4)) 0)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))

    ;; Seed TMIO0 SD card image sector 2 (byte offset #x400) with 4 known 32-bit words
    (tmio-sd-clear)
    (sd-write-word #x400 #x53443838) ; "SD88"
    (sd-write-word #x404 #x11223344)
    (sd-write-word #x408 #x55667788)
    (sd-write-word #x40C #xCAFE8801)
    (tmio-sd-set-inserted 1)

    ;; Seed MCU RTC epoch = 12:34:45 UTC (BCD seconds #x45 at MCU reg #x30)
    (rtc-set-epoch *rtc* (+ (* 12 3600) (* 34 60) 45))

    ;; Inject host HID button state (bits 0, 2, 10 -> active-low HID_PAD = #x0BFA)
    ;; and GPIO bank 1 bit 0 input = 1
    (hid-set-buttons #x0405)
    (gpio-set-input 1 0 1)

    ;; ---- Assemble live ARM11 Core 0 program at #x1FF80100 (literal pool #x1FF80600) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80600)

    ;; r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF80800)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)

    ;; 1) Live I2C1 (#x10144000) MCU (#x4A) reads: FW major/minor (#x00/#x01) + GIC SPI #x55 ack,
    ;;    battery %/voltage (#x0B/#x0D), RTC seconds (#x30), and free RAM (#x7F) write/readback
    (emit-lit 4 #x10144000) ; I2C1 (MCU bus)
    ;; Multi-byte read reg #x00 (FW major=#x01) & #x01 (FW minor=#x00) with IRQ_EN on final STOP -> SPI #x55
    (emit-lit 1 #x00008294) ; DATA=#x94 (0x4A<<1|0), CNT=#x82 (ENABLE|START)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008000) ; DATA=#x00 (FW major reg), CNT=#x80 (ENABLE)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) ; DATA=#x95 (0x4A<<1|1), CNT=#x82 (ENABLE|START)
    (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0)       ; ENABLE|DIR_READ|ACK
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; FW major = #x01
    (emit-str 1 11 #x004)   ; arm11-log[1]
    (emit-mov 1 #xE1)       ; ENABLE|IRQ_EN|DIR_READ|STOP -> raises GIC SPI #x55
    (emit-strb 1 4 #x01)
    (emit-ldrb 2 4 #x00)    ; FW minor = #x00
    (emit-str 2 11 #x008)   ; arm11-log[2]
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x55
    (emit-str 3 11 #x000)   ; arm11-log[0] = #x55
    (emit-str 3 10 #x010)   ; GICC_EOIR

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
    (emit-str 1 11 #x00C)   ; arm11-log[3]
    (emit-mov 1 #xB0)
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; battery frac = #x00 (discard)
    (emit-mov 1 #xA1)       ; ENABLE|DIR_READ|STOP
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; battery voltage = #x26
    (emit-str 1 11 #x010)   ; arm11-log[4]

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
    (emit-str 1 11 #x014)   ; arm11-log[5]

    ;; Write MCU free RAM (#x7F = #x88) and read back
    (emit-lit 1 #x00008294)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000807F)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008188) ; DATA=#x88, CNT=#x81 (ENABLE|STOP)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008294)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000807F)
    (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295)
    (emit-strh 1 4 #x00)
    (emit-mov 1 #xA1)
    (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    ; free RAM = #x88
    (emit-str 1 11 #x018)   ; arm11-log[6]

    ;; 2) Live NSPI1 (#x10142000) NVRAM RDID + GIC SPI #x58 ack, CODEC reg write/readback,
    ;;    and NSPI2 (#x10143000) FIFO transfer
    (emit-lit 4 #x10142000) ; NSPI1
    (emit-lit 1 #x0000A040) ; START | DIR=write | dev=1 (NVRAM) -> raises GIC SPI #x58
    (emit-str 1 4 #x000)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x58
    (emit-str 3 11 #x01C)   ; arm11-log[7] = #x58
    (emit-mov 1 1)
    (emit-str 1 4 #x01C)    ; W1C NSPI1 INT_STAT bit 0 -> deasserts SPI #x58
    (emit-str 3 10 #x010)   ; GICC_EOIR
    (emit-mov 1 #x9F)       ; NVRAM RDID -> pushes JEDEC ID #x00124020
    (emit-strb 1 4 #x00C)
    (emit-mov 1 1)
    (emit-str 1 4 #x004)    ; NSPI1 CS deassert
    (emit-ldr 1 4 #x00C)    ; pop JEDEC ID #x00124020
    (emit-str 1 11 #x020)   ; arm11-log[8]

    ;; NSPI1 dev 0 (CODEC TSC2117): mask NSPI1 IRQ, write page 0 reg 5 = #xA7, read back
    (emit-mov 1 #x0F)
    (emit-str 1 4 #x018)    ; NSPI1 INT_MASK = #x0F
    (emit-mov 1 2)
    (emit-str 1 4 #x008)    ; NSPI1 BLKLEN = 2
    (emit-lit 1 #x0000A000) ; START | DIR=write | dev=0 (CODEC)
    (emit-str 1 4 #x000)
    (emit-lit 1 #x0000A70A) ; byte 0 = (5<<1)|0 (#x0A), byte 1 = #xA7
    (emit-strh 1 4 #x00C)
    (emit-mov 1 1)
    (emit-str 1 4 #x004)    ; CS deassert
    (emit-mov 1 1)
    (emit-str 1 4 #x008)    ; NSPI1 BLKLEN = 1
    (emit-lit 1 #x00008000) ; START | DIR=read | dev=0 (CODEC)
    (emit-str 1 4 #x000)
    (emit-mov 1 #x0B)       ; (5<<1)|1 (#x0B) -> queues reg 5 (#xA7)
    (emit-strb 1 4 #x00C)
    (emit-mov 1 1)
    (emit-str 1 4 #x004)    ; CS deassert
    (emit-ldr 1 4 #x00C)    ; pop #x000000A7
    (emit-str 1 11 #x024)   ; arm11-log[9]
    (emit-mov 1 #x0F)
    (emit-str 1 4 #x01C)    ; W1C NSPI1 INT_STAT

    ;; NSPI2 (#x10143000) generic FIFO transfer
    (emit-lit 4 #x10143000)
    (emit-lit 1 #x501288CC)
    (emit-str 1 4 #x00C)
    (emit-ldr 1 4 #x00C)
    (emit-str 1 11 #x028)   ; arm11-log[10] = #x501288CC

    ;; 3) Live HID_PAD (#x10146000) button read + HID_PADIRQ AND-mode GIC SPI #x68 ack
    (emit-lit 4 #x10146000)
    (emit-ldrh 1 4 #x00)    ; HID_PAD -> #x0BFA
    (emit-str 1 11 #x030)   ; arm11-log[12]
    (emit-lit 1 #x0000C405) ; HID_PADIRQ: AND | EN | mask #x0405 -> raises GIC SPI #x68
    (emit-strh 1 4 #x02)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x68
    (emit-str 3 11 #x02C)   ; arm11-log[11] = #x68
    (emit-mov 1 0)
    (emit-strh 1 4 #x02)    ; clear HID_PADIRQ -> deasserts SPI #x68
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 4) Live GPIO (#x10147000) bank 1 input readback & bank 2 32-bit R/W
    (emit-lit 4 #x10147000)
    (emit-ldrh 1 4 #x10)    ; GPIO bank 1 data -> #x0001
    (emit-str 1 11 #x034)   ; arm11-log[13]
    (emit-lit 1 #x55AA1357)
    (emit-str 1 4 #x20)     ; GPIO bank 2 data/dir
    (emit-ldr 2 4 #x20)     ; read back #x55AA1357
    (emit-str 2 11 #x038)   ; arm11-log[14]

    ;; 5) Kick ARM9 via PXI11->9 (#x10163000) & wait for ARM9 TMIO completion on GIC SPI #x50
    (emit-lit 0 #x10163000) ; PXI11 base
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)    ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x000)    ; PXI_SYNC11 IRQ_EN
    (emit-lit 1 #x8800CAFE)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram-out)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 1 = shared FCRAM base (#x20008000)
    (emit-mov 1 #x88)
    (emit-strb 1 0 #x001)   ; PXI_SYNC11 byte 1 = sync byte #x88
    (emit-mov 1 #xA0)
    (emit-strb 1 0 #x003)   ; PXI_SYNC11 byte 3 = IRQ_EN | trigger -> ARM9 IRQ9 #12
    (emit-wfi)              ; wait for ARM9 PXI_SYNC9 -> MPCore GIC SPI #x50
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x50
    (emit-str 3 11 #x03C)   ; arm11-log[15] = #x50
    (emit-str 3 10 #x010)   ; GICC_EOIR
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC11 byte 0 -> #x89
    (emit-str 2 11 #x040)   ; arm11-log[16] = #x89
    (emit-ldr 4 0 #x00C)    ; PXI_RECV11 word 0 = ack token (#x8800ACE9)
    (emit-str 4 11 #x044)   ; arm11-log[17]
    (emit-ldr 5 0 #x00C)    ; PXI_RECV11 word 1 = SD block word 0 (#x53443838)
    (emit-str 5 11 #x048)   ; arm11-log[18]
    (emit-ldr 6 0 #x00C)    ; PXI_RECV11 word 2 = SD block word 3 (#xCAFE8801)
    (emit-str 6 11 #x04C)   ; arm11-log[19]

    ;; 6) Live on-CPU verification of ARM9 TMIO + ARM11 I2C/MCU + NSPI + HID + GPIO + PXI
    ;; Accumulate XOR diff into r8 -> must be 0
    (emit-lit 7 fcram-out)
    (emit-ldr 1 7 #x000)    ; SD CID word 0
    (emit-lit 2 #x53444843)
    (emit-eor 8 1 2)
    (emit-ldr 1 7 #x008)    ; eMMC CID word 0
    (emit-lit 2 #x12345678)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x010)    ; SD block 2 word 0
    (emit-eor 2 1 5)        ; must match PXI word 1
    (emit-orr 8 8 2)
    (emit-lit 2 #x53443838)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x01C)    ; SD block 2 word 3
    (emit-eor 2 1 6)        ; must match PXI word 2
    (emit-orr 8 8 2)
    (emit-lit 2 #xCAFE8801)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x00C)   ; MCU battery % (#x50)
    (emit-mov 2 #x50)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x014)   ; MCU RTC seconds (#x45)
    (emit-mov 2 #x45)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x020)   ; NSPI1 NVRAM JEDEC ID (#x00124020)
    (emit-lit 2 #x00124020)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x024)   ; NSPI1 CODEC reg 5 (#x000000A7)
    (emit-mov 2 #xA7)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x030)   ; HID_PAD (#x0BFA)
    (emit-lit 2 #x00000BFA)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 11 #x038)   ; GPIO bank 2 (#x55AA1357)
    (emit-lit 2 #x55AA1357)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 2 #x8800ACE9) ; PXI ack token
    (emit-eor 1 4 2)
    (emit-orr 8 8 1)
    (emit-str 8 11 #x050)   ; arm11-log[20] = 0 on bit-for-bit match

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM946E-S program at #x00000100 (literal pool #x00000500) ----
    (setq *emit-arm9* 1
          *emit-pc* #x00000100
          *emit-lit* #x00000500)

    ;; r0 = PXI9 (#x10008000), r10 = IRQ9 (#x10001000), r11 = arm9-log (#x08004000)
    (emit-lit 0 #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 arm9-log)

    ;; 1) Woke from WFI on IRQ9 #12: ack IRQ9_IF, read PXI_SYNC9 byte 0, pop token & FCRAM base
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x000)   ; arm9-log[0]
    (emit-str 3 10 #x004)   ; W1C ack
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC9 byte 0 -> #x88
    (emit-str 2 11 #x004)   ; arm9-log[1]
    (emit-ldr 4 0 #x00C)    ; PXI_RECV9 word 0 = #x8800CAFE
    (emit-str 4 11 #x008)   ; arm9-log[2]
    (emit-ldr 9 0 #x00C)    ; PXI_RECV9 word 1 = shared FCRAM base (#x20008000)
    (emit-str 9 11 #x00C)   ; arm9-log[3]

    ;; 2) Live TMIO0 (#x10006000) port 0 (SD card): unmask CMD_RESP_END + DATA_END, issue CMD2 (CID)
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
    (emit-str 3 11 #x010)   ; arm9-log[4]
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)    ; clear SD_STAT0 bit 0
    (emit-str 3 10 #x004)   ; W1C ack IRQ9_IF bit 16
    (emit-ldr 1 5 #x00C)    ; SD_RESP0/1 = #x53444843 ("SDHC")
    (emit-str 1 9 #x000)    ; FCRAM #x20008000
    (emit-ldr 1 5 #x010)    ; SD_RESP2/3 = #x33445300 ("3DS\0")
    (emit-str 1 9 #x004)    ; FCRAM #x20008004

    ;; 3) Live TMIO0 SD CMD17 (READ_SINGLE_BLOCK) LBA 2 via DATA32 FIFO (16 bytes -> #x20008010..#x2000801C)
    (emit-mov 1 2)
    (emit-str 1 5 #x100)    ; SD_DATA32_CTL = bit 1 (DATA32 enable)
    (emit-mov 1 16)
    (emit-str 1 5 #x104)    ; SD_DATA32_BLKLEN = 16 bytes (4 words)
    (emit-mov 1 2)
    (emit-str 1 5 #x004)    ; SD_ARG0/1 = 2 (LBA 2 -> byte offset #x400)
    (emit-mov 1 17)
    (emit-strh 1 5 #x00)    ; SD_CMD = CMD17 (READ_SINGLE_BLOCK) -> raises IRQ9 #16
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x004)   ; W1C ack CMD_RESP_END IRQ9 #16
    (emit-ldr 6 5 #x10C)    ; r6 = SD_DATA32_FIFO word 0 (#x53443838)
    (emit-str 6 9 #x010)    ; FCRAM #x20008010
    (emit-ldr 1 5 #x10C)    ; word 1 (#x11223344)
    (emit-str 1 9 #x014)    ; FCRAM #x20008014
    (emit-ldr 1 5 #x10C)    ; word 2 (#x55667788)
    (emit-str 1 9 #x018)    ; FCRAM #x20008018
    (emit-ldr 7 5 #x10C)    ; r7 = word 3 (#xCAFE8801) -> finishes block, sets DATA_END & IRQ9 #16
    (emit-str 7 9 #x01C)    ; FCRAM #x2000801C
    (emit-ldrh 1 5 #x1C)    ; SD_STAT0 (bit 2 DATA_END set)
    (emit-str 1 11 #x014)   ; arm9-log[5]
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00010000 (bit 16)
    (emit-str 3 11 #x018)   ; arm9-log[6]
    (emit-lit 1 #x0000FFFA)
    (emit-strh 1 5 #x1C)    ; clear SD_STAT0 bits 0 & 2
    (emit-str 3 10 #x004)   ; W1C ack IRQ9_IF bit 16

    ;; 4) Live TMIO0 port 1 (eMMC): CMD2 (ALL_SEND_CID -> #x20008008..#x2000800C)
    (emit-mov 1 1)
    (emit-strh 1 5 #x02)    ; SD_PORTSEL = 1 (eMMC)
    (emit-mov 1 0)
    (emit-str 1 5 #x004)    ; SD_ARG0/1 = 0
    (emit-mov 1 2)
    (emit-strh 1 5 #x00)    ; SD_CMD = CMD2 -> raises IRQ9 #16
    (emit-ldr 1 5 #x00C)    ; eMMC CID word 0 (#x12345678)
    (emit-str 1 9 #x008)    ; FCRAM #x20008008
    (emit-ldr 1 5 #x018)    ; eMMC CID word 3 (#x44334453)
    (emit-str 1 9 #x00C)    ; FCRAM #x2000800C
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x004)   ; W1C ack IRQ9_IF bit 16

    ;; 5) Send reply token + SD block word 0 + SD block word 3 over PXI9->11 and pulse PXI_SYNC9 -> SPI #x50
    (emit-lit 1 #x8800ACE9)
    (emit-str 1 0 #x008)    ; PXI_SEND9 word 0 = ack token
    (emit-str 6 0 #x008)    ; PXI_SEND9 word 1 = SD block word 0
    (emit-str 7 0 #x008)    ; PXI_SEND9 word 2 = SD block word 3
    (emit-lit 1 #xA0008900) ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #x89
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

    ;; Step live dual-CPU loop until full I2C/MCU + NSPI + HID + GPIO + TMIO + PXI handshake completes
    (dotimes (i 400) (lle-step))

    ;; Verify both CPUs executed live code and parked cleanly with zero pending IRQs
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) arm11-park-pc)
    (check-eq 4  (arm-pc *arm9*) arm9-park-pc)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*) 0)
    (check-eq 7  (arm-irq-line *arm11-0*) 0)
    (check-eq 8  (arm-irq-line *arm9*) 0)
    (check-eq 9  (lle-read32 1 #x10001004) 0)
    (check-eq 10 (lle-read32 0 #x17E0010C) 1023)

    ;; Verify ARM11 Core 0 log (I2C1 SPI #x55, MCU FW/battery/RTC/RAM, NSPI1/2, HID SPI #x68, GPIO, PXI #x50, diff==0)
    (check-eq 11 (lle-read32 0 (+ arm11-log #x00)) #x00000055)
    (check-eq 12 (lle-read32 0 (+ arm11-log #x04)) #x00000001)
    (check-eq 13 (lle-read32 0 (+ arm11-log #x08)) #x00000000)
    (check-eq 14 (lle-read32 0 (+ arm11-log #x0C)) #x00000050)
    (check-eq 15 (lle-read32 0 (+ arm11-log #x10)) #x00000026)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x14)) #x00000045)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x18)) #x00000088)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x1C)) #x00000058)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x20)) #x00124020)
    (check-eq 20 (lle-read32 0 (+ arm11-log #x24)) #x000000A7)
    (check-eq 21 (lle-read32 0 (+ arm11-log #x28)) #x501288CC)
    (check-eq 22 (lle-read32 0 (+ arm11-log #x2C)) #x00000068)
    (check-eq 23 (lle-read32 0 (+ arm11-log #x30)) #x00000BFA)
    (check-eq 24 (lle-read32 0 (+ arm11-log #x34)) #x00000001)
    (check-eq 25 (lle-read32 0 (+ arm11-log #x38)) #x55AA1357)
    (check-eq 26 (lle-read32 0 (+ arm11-log #x3C)) #x00000050)
    (check-eq 27 (lle-read32 0 (+ arm11-log #x40)) #x00000089)
    (check-eq 28 (lle-read32 0 (+ arm11-log #x44)) #x8800ACE9)
    (check-eq 29 (lle-read32 0 (+ arm11-log #x48)) #x53443838)
    (check-eq 30 (lle-read32 0 (+ arm11-log #x4C)) #xCAFE8801)
    (check-eq 31 (lle-read32 0 (+ arm11-log #x50)) #x00000000)

    ;; Verify ARM946E-S log (PXI IRQ9 #12, sync #x88, token, FCRAM addr, TMIO0 CMD2 & DATA_END IRQ9 #16)
    (check-eq 32 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 33 (lle-read32 1 (+ arm9-log #x04)) #x00000088)
    (check-eq 34 (lle-read32 1 (+ arm9-log #x08)) #x8800CAFE)
    (check-eq 35 (lle-read32 1 (+ arm9-log #x0C)) fcram-out)
    (check-eq 36 (lle-read32 1 (+ arm9-log #x10)) #x00010000)
    (check-eq 37 (logand (lle-read32 1 (+ arm9-log #x14)) #x0004) #x0004)
    (check-eq 38 (lle-read32 1 (+ arm9-log #x18)) #x00010000)

    ;; Verify ARM9 TMIO0 SD/eMMC CID and SD sector 2 block readbacks in shared FCRAM (#x20008000..#x2000801C)
    (check-eq 39 (lle-read32 0 (+ fcram-out #x00)) #x53444843)
    (check-eq 40 (lle-read32 0 (+ fcram-out #x04)) #x33445300)
    (check-eq 41 (lle-read32 0 (+ fcram-out #x08)) #x12345678)
    (check-eq 42 (lle-read32 0 (+ fcram-out #x0C)) #x44334453)
    (check-eq 43 (lle-read32 0 (+ fcram-out #x10)) #x53443838)
    (check-eq 44 (lle-read32 0 (+ fcram-out #x14)) #x11223344)
    (check-eq 45 (lle-read32 0 (+ fcram-out #x18)) #x55667788)
    (check-eq 46 (lle-read32 0 (+ fcram-out #x1C)) #xCAFE8801)

    ;; Verify zero faults and zero unmapped accesses across the entire live dual-CPU run
    (check-eq 47 *lle-fault* 0)
    (check-eq 48 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-dualcpu-tmio-i2c-nspi-gpio-batch88)
  (when (/= *fail* 0)
    (error "ctr_lle_live_dualcpu_tmio_i2c_nspi_gpio_batch88 failed"))
  (say 0 "ctr_lle_live_dualcpu_tmio_i2c_nspi_gpio_batch88: PASS")
  nil)

(main)
