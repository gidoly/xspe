;;;; coupled_arm9_arm11_card_nspi_sd_ndma.lisp - Batch 54 live coupled ARM9+ARM11 LLE integration test:
;;;;   Live ARM9 + ARM11 Core 0 integration via lle-step:
;;;;   - TMIO0 (#x10006000) SD 2-sector CMD25 write + NDMA ch0 (mode 6) and CMD18 readback + NDMA ch1 (mode 6) into FCRAM
;;;;   - NTRCARD (#x10004000) Chip ID (#x90) + ROM read (#xB7) + IRQ9 #23 ack
;;;;   - CTRCARD (#x10164000) Chip ID (#x82) + 1-sector ROM read (#xBF) via NDMA ch2 (mode 5 armed post-START) + IRQ9 #23/#2 ack
;;;;   - PXI9->11 (#x10008000 -> #x10163000) handoff & PXI_SYNC9 -> GIC SPI #x50 wake
;;;;   - Live ARM11 Core 0 wakes from WFI, acks GIC SPI #x50, verifies ARM9's FCRAM SD readback buffer,
;;;;     exercises NSPI bus 0 (#x10160000 CODEC), bus 1 (#x10142000 NVRAM Flash + AUTOPOLL), and bus 2 (#x10143000 FIFO)
;;;;     with GIC SPI #x57/#x58/#x59 acks, and parks cleanly
;;;;   Verifies zero faults (*lle-fault* == 0), clean IRQ/GIC (arm-irq-line == 0, IRQ9_IF == 0, GICC_IAR == 1023),
;;;;   and zero unmapped accesses (*lle-unmapped* == u0).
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

(defun tmio0-cmd (cmd arg)
  (declare (type u16 cmd) (type u32 arg))
  (lle-write32 1 #x10006004 arg)
  (lle-write16 1 #x10006000 cmd)
  nil)

(defun init-sd-port0 (sectors)
  (declare (type u32 sectors))
  (let ((img #x20004000)
        (words (* sectors 128)))
    (declare (type u32 img words))
    (dotimes (i words)
      (mem-write 32 (+ img (* i 4)) 0 :le))
    (tmio-load-sd img (* sectors 512)))
  (lle-write16 1 #x10006002 0) ; SDPORTSEL = 0 (SD card)
  (lle-write16 1 #x10006020 0) ; SDIR_MASK0 = unmask all
  (lle-write16 1 #x10006022 0) ; SDIR_MASK1 = unmask all
  (tmio0-cmd 0 0)
  (tmio0-cmd 8 #x000001AA)
  (tmio0-cmd #x0069 #x40FF8000) ; ACMD41 (HCS=1)
  (tmio0-cmd 2 0)
  (tmio0-cmd 3 0)
  (tmio0-cmd 7 #x12340000)
  (tmio0-cmd 16 512)
  (lle-write16 1 #x1000601C #xFFFA)
  (lle-write16 1 #x1000601E #x0000)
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

(defun test-coupled-arm9-arm11-card-nspi-sd-ndma ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (arm9-log #x08004000)
        (arm11-log #x1FF80400)
        (sd-src #x08005000)
        (sd-fcram #x20010000)
        (ctr-dst #x08005800)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0)
             (type u32 arm9-log arm11-log sd-src sd-fcram ctr-dst arm9-park-pc arm11-park-pc))

    ;; Enable GIC SPIs on ARM11 Core 0: #x50 (PXI_SYNC9), #x57/#x58/#x59 (NSPI 0/1/2)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x57 0)
    (gic-enable-core-id #x58 0)
    (gic-enable-core-id #x59 0)

    ;; Initialize TMIO0 SD Port 0 (4 sectors = 2048 bytes)
    (init-sd-port0 4)

    ;; Seed 2-sector SD source pattern in ARM9 WRAM + zero FCRAM readback buffer & guard
    (dotimes (i 256)
      (lle-write32 1 (+ sd-src (* i 4)) (+ #x5D000000 i)))
    (dotimes (i 257)
      (lle-write32 0 (+ sd-fcram (* i 4)) 0))

    ;; Seed 1024-byte gamecard ROM and load with custom chip ID; zero CTRCARD DMA dst & guard
    (dotimes (i 256)
      (lle-write32 0 (+ #x20006000 (* i 4)) (+ #xCA000000 i)))
    (check-eq 1 (card-load-rom #x20006000 1024 1) 1024)
    (card-set-chip-id #xC254CAFE)
    (dotimes (i 129)
      (lle-write32 1 (+ ctr-dst (* i 4)) 0))

    ;; Clear ARM9 IRQ_IF and enable IRQ9 #0/#1/#2 (NDMA ch0..2), #16 (TMIO0), #23 (NTRCARD/CTRCARD)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000
                 (logior (ash 1 0) (ash 1 1) (ash 1 2) (ash 1 16) (ash 1 23)))

    ;; Zero ARM9 and ARM11 result log buffers
    (dotimes (i 16)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))

    ;; ---- Assemble live ARM11 Core 0 program at #x1FF80100 (literal pool #x1FF80300) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80300)

    ;; r0 = PXI11 (#x10163000), r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF80400)
    (emit-lit 0 #x10163000)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)
    ;; Enable PXI11 FIFO (bit 15) and PXI_SYNC11 IRQ_EN (bit 31), then halt in WFI
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x000)
    (emit-wfi)

    ;; Woke on GIC SPI #x50 from ARM9 PXI_SYNC9: ack IAR/EOIR, pop 4 PXI words, verify FCRAM SD readback
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x50
    (emit-str 3 11 #x000)   ; arm11-log[0] = #x50
    (emit-str 3 10 #x010)   ; GICC_EOIR
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC11 byte 0 -> #x54
    (emit-str 2 11 #x004)   ; arm11-log[1] = #x54
    (emit-ldr 4 0 #x00C)    ; PXI_RECV11 word 0: FCRAM SD readback base (#x20010000)
    (emit-str 4 11 #x008)   ; arm11-log[2]
    (emit-ldr 5 0 #x00C)    ; PXI_RECV11 word 1: expected SD word 0 (#x5D000000)
    (emit-ldr 6 0 #x00C)    ; PXI_RECV11 word 2: expected SD word 255 (#x5D0000FF)
    (emit-ldr 7 0 #x00C)    ; PXI_RECV11 word 3: gamecard chip ID (#xC254CAFE)
    (emit-str 7 11 #x00C)   ; arm11-log[3]

    ;; Read ARM9's FCRAM SD readback buffer directly from ARM11 and verify match on-CPU
    (emit-ldr 8 4 #x000)    ; FCRAM[0] = #x5D000000
    (emit-str 8 11 #x010)   ; arm11-log[4]
    (emit-ldr 9 4 #x3FC)    ; FCRAM[255] = #x5D0000FF
    (emit-str 9 11 #x014)   ; arm11-log[5]
    (emit-eor 8 8 5)
    (emit-eor 9 9 6)
    (emit-orr 8 8 9)
    (emit-str 8 11 #x018)   ; arm11-log[6] = 0 on match

    ;; NSPI Bus 0 (#x10160000): CODEC page #xFF reg #x05 ID (#x12) + GIC SPI #x57
    (emit-lit 0 #x10160000)
    (emit-mov 1 2)
    (emit-str 1 0 #x008)    ; BLKLEN = 2
    (emit-lit 1 #x0000A000)
    (emit-str 1 0 #x000)    ; CNT = START | WRITE | dev 0 -> raises SPI #x57
    (emit-lit 1 #x0000FF00)
    (emit-str 1 0 #x00C)    ; FIFO = page reg 0 write #xFF
    (emit-mov 1 1)
    (emit-str 1 0 #x004)    ; CS deassert
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x57
    (emit-str 3 11 #x01C)   ; arm11-log[7] = #x57
    (emit-mov 2 #x0F)
    (emit-str 2 0 #x01C)    ; INT_STAT W1C
    (emit-str 3 10 #x010)   ; GICC_EOIR
    ;; 1-xfer read of CODEC page #xFF reg #x05
    (emit-mov 1 1)
    (emit-str 1 0 #x008)    ; BLKLEN = 1
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x000)    ; CNT = START | READ | dev 0 -> raises SPI #x57
    (emit-mov 1 #x0B)       ; (5 << 1) | 1
    (emit-str 1 0 #x00C)    ; FIFO tx cmd
    (emit-ldr 4 0 #x00C)    ; FIFO rx -> #x12
    (emit-str 4 11 #x020)   ; arm11-log[8] = #x00000012
    (emit-mov 1 1)
    (emit-str 1 0 #x004)    ; CS deassert
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x57
    (emit-mov 2 #x0F)
    (emit-str 2 0 #x01C)    ; INT_STAT W1C
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; NSPI Bus 1 (#x10142000): NVRAM dev 1 JEDEC ID (#x9F) + WREN (#x06) + AUTOPOLL (#x05 WEL=1) + GIC SPI #x58
    (emit-lit 0 #x10142000)
    (emit-lit 1 #x0000A040)
    (emit-str 1 0 #x000)    ; CNT = START | WRITE | dev 1 -> raises SPI #x58
    (emit-mov 1 #x9F)
    (emit-strb 1 0 #x00C)   ; JEDEC ID cmd
    (emit-ldr 4 0 #x00C)    ; FIFO -> #x00124020
    (emit-str 4 11 #x024)   ; arm11-log[9] = #x00124020
    (emit-mov 1 1)
    (emit-str 1 0 #x004)    ; CS deassert
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x58
    (emit-mov 2 #x0F)
    (emit-str 2 0 #x01C)    ; INT_STAT W1C
    (emit-str 3 10 #x010)   ; GICC_EOIR
    ;; WREN (#x06) -> sets WEL bit 1 in NVRAM SR, then AUTOPOLL bit 1 == 1
    (emit-mov 1 #x06)
    (emit-strb 1 0 #x00C)
    (emit-mov 1 1)
    (emit-str 1 0 #x004)    ; CS deassert
    (emit-lit 1 #x80010105) ; START | WANT=1 | BIT=1 | CMD=#x05 -> matches WEL=1, INT_STAT bit 1, SPI #x58
    (emit-str 1 0 #x014)    ; NSPI_AUTOPOLL
    (emit-ldr 4 0 #x01C)    ; INT_STAT -> #x02
    (emit-str 4 11 #x028)   ; arm11-log[10] = #x00000002
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x58
    (emit-str 3 11 #x02C)   ; arm11-log[11] = #x58
    (emit-mov 2 #x0F)
    (emit-str 2 0 #x01C)    ; INT_STAT W1C
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; NSPI Bus 2 (#x10143000): generic FIFO push/pop + GIC SPI #x59
    (emit-lit 0 #x10143000)
    (emit-lit 1 #x0000A000)
    (emit-str 1 0 #x000)    ; CNT = START | WRITE -> raises SPI #x59
    (emit-lit 1 #x59A55A02)
    (emit-str 1 0 #x00C)    ; FIFO push
    (emit-ldr 4 0 #x00C)    ; FIFO pop -> #x59A55A02
    (emit-str 4 11 #x030)   ; arm11-log[12] = #x59A55A02
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x59
    (emit-str 3 11 #x034)   ; arm11-log[13] = #x59
    (emit-mov 2 #x0F)
    (emit-str 2 0 #x01C)    ; INT_STAT W1C
    (emit-str 3 10 #x010)   ; GICC_EOIR

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM9 program at #x00000100 (literal pool #x00000500) ----
    (setq *emit-arm9* 1
          *emit-pc* #x00000100
          *emit-lit* #x00000500)

    ;; r10 = IRQ9 (#x10001000), r11 = arm9-log (#x08004000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 arm9-log)

    ;; Enable global NDMA (#x10002000 = 1)
    (emit-lit 0 #x10002000)
    (emit-mov 1 1)
    (emit-str 1 0 #x000)

    ;; 1) TMIO0 SD 2-sector CMD25 write at LBA 1 + NDMA ch0 (mode 6: WRAM -> DATA32_FIFO)
    (emit-lit 0 #x10006000)
    (emit-mov 1 2)
    (emit-str 1 0 #x100)    ; SD_DATA32_CTL = DATA32_EN
    (emit-lit 1 512)
    (emit-str 1 0 #x104)    ; SD_DATA32_BLKLEN = 512
    (emit-mov 1 2)
    (emit-str 1 0 #x108)    ; SD_DATA32_BLKCNT = 2
    (emit-lit 1 #x0000FFFB)
    (emit-strh 1 0 #x01C)   ; clear STAT0 DATA_END
    (emit-mov 1 1)
    (emit-str 1 0 #x004)    ; SD_ARG = LBA 1
    (emit-mov 1 25)
    (emit-strh 1 0 #x000)   ; SD_CMD = CMD25
    (emit-ldr 2 0 #x100)    ; SD_DATA32_CTL -> #x0202 (TXRQ | DATA32_EN)
    (emit-str 2 11 #x000)   ; arm9-log[0]
    (emit-lit 1 #xFFFFFFFF)
    (emit-str 1 10 #x004)   ; clear IRQ_IF before DMA

    (emit-lit 2 #x10002004) ; NDMA ch0 base
    (emit-lit 1 sd-src)
    (emit-str 1 2 #x000)    ; SAD = sd-src (#x08005000)
    (emit-lit 1 #x1000610C)
    (emit-str 1 2 #x004)    ; DAD = TMIO0 DATA32_FIFO
    (emit-lit 1 256)
    (emit-str 1 2 #x008)    ; TCNT = 256 words (2 sectors)
    (emit-mov 1 128)
    (emit-str 1 2 #x00C)    ; WCNT = 128 words/burst
    (emit-lit 1 #xC6000800) ; ENABLE | IRQ_EN | MODE=6 (TMIO0) | DST_FIXED
    (emit-str 1 2 #x018)    ; start NDMA ch0 -> pumps 2 sectors into SD
    (emit-ldr 3 10 #x004)   ; IRQ_IF -> #x00010001 (TMIO0 #16 | NDMA ch0 #0)
    (emit-str 3 11 #x004)   ; arm9-log[1]
    (emit-str 3 10 #x004)   ; W1C ack
    (emit-ldr 2 0 #x108)    ; SD_DATA32_BLKCNT -> 0 after 2-block countdown
    (emit-str 2 11 #x008)   ; arm9-log[2]

    ;; 2) TMIO0 SD 2-sector CMD18 readback at LBA 1 + NDMA ch1 (mode 6: DATA32_FIFO -> FCRAM)
    (emit-mov 1 2)
    (emit-str 1 0 #x108)    ; reload SD_DATA32_BLKCNT = 2
    (emit-lit 1 #x0000FFFB)
    (emit-strh 1 0 #x01C)   ; clear STAT0 DATA_END
    (emit-mov 1 1)
    (emit-str 1 0 #x004)    ; SD_ARG = LBA 1
    (emit-mov 1 18)
    (emit-strh 1 0 #x000)   ; SD_CMD = CMD18
    (emit-ldr 2 0 #x100)    ; SD_DATA32_CTL -> #x0102 (RXRDY | DATA32_EN)
    (emit-str 2 11 #x00C)   ; arm9-log[3]
    (emit-lit 1 #xFFFFFFFF)
    (emit-str 1 10 #x004)   ; clear IRQ_IF before DMA

    (emit-lit 2 #x10002020) ; NDMA ch1 base
    (emit-lit 1 #x1000610C)
    (emit-str 1 2 #x000)    ; SAD = TMIO0 DATA32_FIFO
    (emit-lit 1 sd-fcram)
    (emit-str 1 2 #x004)    ; DAD = FCRAM (#x20010000)
    (emit-lit 1 256)
    (emit-str 1 2 #x008)    ; TCNT = 256 words
    (emit-mov 1 128)
    (emit-str 1 2 #x00C)    ; WCNT = 128 words/burst
    (emit-lit 1 #xC6004000) ; ENABLE | IRQ_EN | MODE=6 (TMIO0) | SRC_FIXED
    (emit-str 1 2 #x018)    ; start NDMA ch1 -> pumps 2 sectors into FCRAM
    (emit-ldr 3 10 #x004)   ; IRQ_IF -> #x00010002 (TMIO0 #16 | NDMA ch1 #1)
    (emit-str 3 11 #x010)   ; arm9-log[4]
    (emit-str 3 10 #x004)   ; W1C ack

    ;; Verify first & last words of FCRAM SD readback on ARM9
    (emit-lit 3 sd-fcram)
    (emit-ldr 4 3 #x000)    ; r4 = #x5D000000
    (emit-str 4 11 #x014)   ; arm9-log[5]
    (emit-ldr 5 3 #x3FC)    ; r5 = #x5D0000FF
    (emit-str 5 11 #x018)   ; arm9-log[6]
    (emit-lit 1 #x5D000000)
    (emit-eor 8 4 1)
    (emit-lit 1 #x5D0000FF)
    (emit-eor 9 5 1)
    (emit-orr 8 8 9)
    (emit-str 8 11 #x01C)   ; arm9-log[7] = 0 on match

    ;; 3) NTRCARD (#x10004000): Chip ID (#x90) + 1-word ROM read (#xB7 @ #x200) + IRQ9 #23 ack
    (emit-lit 0 #x10004000)
    (emit-lit 1 #x0000C000)
    (emit-strh 1 0 #x000)   ; AUXSPICNT = SLOT_EN | IRQ_EN (bit 14)
    (emit-mov 1 #x90)
    (emit-str 1 0 #x008)    ; CMD_LO = #x90 (Chip ID)
    (emit-mov 1 0)
    (emit-str 1 0 #x00C)    ; CMD_HI = 0
    (emit-lit 1 #xA0000000)
    (emit-str 1 0 #x004)    ; ROMCTRL START
    (emit-ldr 6 0 #x010)    ; r6 = ROMDATA -> #xC254CAFE (triggers IRQ9 #23)
    (emit-str 6 11 #x020)   ; arm9-log[8]
    (emit-ldr 3 10 #x004)   ; IRQ_IF -> #x00800000 (IRQ9 #23)
    (emit-str 3 11 #x024)   ; arm9-log[9]
    (emit-str 3 10 #x004)   ; W1C ack

    (emit-lit 1 #x020000B7) ; CMD #xB7 @ offset #x00000200 (word 128 -> #xCA000080)
    (emit-str 1 0 #x008)
    (emit-mov 1 0)
    (emit-str 1 0 #x00C)
    (emit-lit 1 #xA7000000) ; START | 1-word block
    (emit-str 1 0 #x004)
    (emit-ldr 7 0 #x010)    ; r7 = #xCA000080 (triggers IRQ9 #23)
    (emit-str 7 11 #x028)   ; arm9-log[10]
    (emit-ldr 3 10 #x004)   ; IRQ_IF -> #x00800000 (IRQ9 #23)
    (emit-str 3 11 #x02C)   ; arm9-log[11]
    (emit-str 3 10 #x004)   ; W1C ack

    ;; 4) CTRCARD (#x10164000): Chip ID (#x82) + 1-sector #xBF ROM read via NDMA ch2 (mode 5 post-START)
    (emit-lit 0 #x10164000)
    (emit-lit 1 #x82000000)
    (emit-str 1 0 #x020)    ; CARDCMD[0] = #x82 (Chip ID)
    (emit-mov 1 0)
    (emit-str 1 0 #x024)    ; CARDCMD[1] = 0
    (emit-lit 1 #xC0000000)
    (emit-str 1 0 #x000)    ; CARDCNT = START | IRQ_EN -> IRQ9 #23
    (emit-ldr 8 0 #x030)    ; CARDFIFO -> #xC254CAFE
    (emit-str 8 11 #x030)   ; arm9-log[12]
    (emit-ldr 3 10 #x004)   ; IRQ_IF -> #x00800000 (IRQ9 #23)
    (emit-str 3 11 #x034)   ; arm9-log[13]
    (emit-str 3 10 #x004)   ; W1C ack

    ;; Start CTRCARD #xBF 1-sector read @ #x200 BEFORE arming NDMA ch2 mode 5 (tests ndma-pump mode 5)
    (emit-mov 1 0)
    (emit-str 1 0 #x00C)    ; BLKCNT = 0 (1 sector = 128 words)
    (emit-lit 1 #xBF000002) ; CMD #xBF @ BE offset #x00000200
    (emit-str 1 0 #x020)
    (emit-mov 1 0)
    (emit-str 1 0 #x024)
    (emit-lit 1 #xC0000000)
    (emit-str 1 0 #x000)    ; START | IRQ_EN -> DRQ=1, IRQ9 #23

    (emit-lit 2 #x1000203C) ; NDMA ch2 base
    (emit-lit 1 #x10164030)
    (emit-str 1 2 #x000)    ; SAD = CTRCARD CARDFIFO
    (emit-lit 1 ctr-dst)
    (emit-str 1 2 #x004)    ; DAD = ctr-dst (#x08005800)
    (emit-mov 1 128)
    (emit-str 1 2 #x008)    ; TCNT = 128 words
    (emit-str 1 2 #x00C)    ; WCNT = 128 words
    (emit-lit 1 #xC5004000) ; ENABLE | IRQ_EN | MODE=5 (CTRCARD) | SRC_FIXED
    (emit-str 1 2 #x018)    ; start NDMA ch2 -> drains CARDFIFO, clears DRQ, raises IRQ9 #2
    (emit-ldr 3 10 #x004)   ; IRQ_IF -> #x00800004 (IRQ9 #23 | NDMA ch2 #2)
    (emit-str 3 11 #x038)   ; arm9-log[14]
    (emit-str 3 10 #x004)   ; W1C ack
    (emit-lit 2 ctr-dst)
    (emit-ldr 9 2 #x1FC)    ; ctr-dst[127] = #xCA0000FF
    (emit-str 9 11 #x03C)   ; arm9-log[15]

    ;; 5) Notify ARM11 Core 0 via PXI9->11 + PXI_SYNC9 (GIC SPI #x50) and park
    (emit-lit 0 #x10008000)
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)    ; PXI_CNT9 FIFO enable
    (emit-lit 1 sd-fcram)
    (emit-str 1 0 #x008)    ; PXI_SEND9 word 0 = FCRAM SD readback addr (#x20010000)
    (emit-str 4 0 #x008)    ; PXI_SEND9 word 1 = SD word 0 (#x5D000000)
    (emit-str 5 0 #x008)    ; PXI_SEND9 word 2 = SD word 255 (#x5D0000FF)
    (emit-str 6 0 #x008)    ; PXI_SEND9 word 3 = gamecard chip ID (#xC254CAFE)
    (emit-lit 1 #x20005400) ; bit 29 = pulse ARM11 GIC SPI #x50, sync byte = #x54
    (emit-str 1 0 #x000)    ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0

    (setq arm9-park-pc *emit-pc*)
    (emit-park)

    ;; Launch both CPUs live in Supervisor mode (IRQ/FIQ masked so WFI wakes inline)
    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x00000100
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 0)

    ;; Phase 1: after 16 lle-steps, ARM11 Core 0 is halted in WFI while ARM9 is running
    (dotimes (i 16) (lle-step))
    (check-eq 2 (arm-halted *arm11-0*) 1)
    (check-eq 3 (arm-halted *arm9*) 0)

    ;; Phase 2: step until ARM9 finishes SD+NDMA+Card+PXI and ARM11 wakes, verifies, runs NSPI, and parks
    (dotimes (i 450) (lle-step))

    ;; Verify both CPUs reached their park loops with clean IRQ/GIC state
    (check-eq 4  (arm-pc *arm9*) arm9-park-pc)
    (check-eq 5  (arm-pc *arm11-0*) arm11-park-pc)
    (check-eq 6  (arm-halted *arm9*) 0)
    (check-eq 7  (arm-halted *arm11-0*) 0)
    (check-eq 8  (arm-irq-line *arm9*) 0)
    (check-eq 9  (arm-irq-line *arm11-0*) 0)
    (check-eq 10 (lle-read32 1 #x10001004) 0)
    (check-eq 11 (lle-read32 0 #x17E0010C) 1023)

    ;; Verify ARM9 log: TMIO0 SD CMD25/CMD18 + NDMA ch0/ch1, NTRCARD, CTRCARD + NDMA ch2
    (check-eq 12 (lle-read32 1 (+ arm9-log #x00)) #x00000202) ; CMD25 DATA32 TXRQ | EN
    (check-eq 13 (lle-read32 1 (+ arm9-log #x04)) #x00010001) ; IRQ9 #16 (TMIO0) | #0 (NDMA ch0)
    (check-eq 14 (lle-read32 1 (+ arm9-log #x08)) #x00000000) ; SD_DATA32_BLKCNT == 0
    (check-eq 15 (lle-read32 1 (+ arm9-log #x0C)) #x00000102) ; CMD18 DATA32 RXRDY | EN
    (check-eq 16 (lle-read32 1 (+ arm9-log #x10)) #x00010002) ; IRQ9 #16 (TMIO0) | #1 (NDMA ch1)
    (check-eq 17 (lle-read32 1 (+ arm9-log #x14)) #x5D000000) ; FCRAM SD readback word 0
    (check-eq 18 (lle-read32 1 (+ arm9-log #x18)) #x5D0000FF) ; FCRAM SD readback word 255
    (check-eq 19 (lle-read32 1 (+ arm9-log #x1C)) #x00000000) ; ARM9 on-CPU match diff == 0
    (check-eq 20 (lle-read32 1 (+ arm9-log #x20)) #xC254CAFE) ; NTRCARD #x90 chip ID
    (check-eq 21 (lle-read32 1 (+ arm9-log #x24)) #x00800000) ; NTRCARD #x90 IRQ9 #23
    (check-eq 22 (lle-read32 1 (+ arm9-log #x28)) #xCA000080) ; NTRCARD #xB7 word @ #x200
    (check-eq 23 (lle-read32 1 (+ arm9-log #x2C)) #x00800000) ; NTRCARD #xB7 IRQ9 #23
    (check-eq 24 (lle-read32 1 (+ arm9-log #x30)) #xC254CAFE) ; CTRCARD #x82 chip ID
    (check-eq 25 (lle-read32 1 (+ arm9-log #x34)) #x00800000) ; CTRCARD #x82 IRQ9 #23
    (check-eq 26 (lle-read32 1 (+ arm9-log #x38)) #x00800004) ; CTRCARD #xBF IRQ9 #23 | NDMA ch2 #2
    (check-eq 27 (lle-read32 1 (+ arm9-log #x3C)) #xCA0000FF) ; CTRCARD DMA last word

    ;; Verify full 256-word SD FCRAM readback + guard, and full 128-word CTRCARD DMA buffer + guard
    (let ((sd-mism 0)
          (ctr-mism 0))
      (declare (type u32 sd-mism ctr-mism))
      (dotimes (i 256)
        (when (/= (lle-read32 0 (+ sd-fcram (* i 4))) (+ #x5D000000 i))
          (setq sd-mism (+ sd-mism 1))))
      (dotimes (i 128)
        (when (/= (lle-read32 1 (+ ctr-dst (* i 4))) (+ #xCA000080 i))
          (setq ctr-mism (+ ctr-mism 1))))
      (check-eq 28 sd-mism 0)
      (check-eq 29 (lle-read32 0 (+ sd-fcram #x400)) 0)
      (check-eq 30 ctr-mism 0)
      (check-eq 31 (lle-read32 1 (+ ctr-dst #x200)) 0))

    ;; Verify ARM11 log: PXI wake, FCRAM readback match, NSPI bus 0/1/2 + AUTOPOLL + GIC SPIs
    (check-eq 32 (lle-read32 0 (+ arm11-log #x00)) #x00000050) ; GICC_IAR SPI #x50
    (check-eq 33 (lle-read32 0 (+ arm11-log #x04)) #x00000054) ; PXI_SYNC11 byte 0
    (check-eq 34 (lle-read32 0 (+ arm11-log #x08)) sd-fcram)   ; FCRAM SD readback addr
    (check-eq 35 (lle-read32 0 (+ arm11-log #x0C)) #xC254CAFE) ; gamecard chip ID via PXI
    (check-eq 36 (lle-read32 0 (+ arm11-log #x10)) #x5D000000) ; ARM11 FCRAM[0]
    (check-eq 37 (lle-read32 0 (+ arm11-log #x14)) #x5D0000FF) ; ARM11 FCRAM[255]
    (check-eq 38 (lle-read32 0 (+ arm11-log #x18)) #x00000000) ; ARM11 on-CPU match diff == 0
    (check-eq 39 (lle-read32 0 (+ arm11-log #x1C)) #x00000057) ; NSPI0 GIC SPI #x57
    (check-eq 40 (lle-read32 0 (+ arm11-log #x20)) #x00000012) ; CODEC page #xFF reg #x05 ID
    (check-eq 41 (lle-read32 0 (+ arm11-log #x24)) #x00124020) ; NVRAM JEDEC ID
    (check-eq 42 (lle-read32 0 (+ arm11-log #x28)) #x00000002) ; NSPI1 AUTOPOLL done bit 1
    (check-eq 43 (lle-read32 0 (+ arm11-log #x2C)) #x00000058) ; NSPI1 GIC SPI #x58
    (check-eq 44 (lle-read32 0 (+ arm11-log #x30)) #x59A55A02) ; NSPI2 FIFO loopback word
    (check-eq 45 (lle-read32 0 (+ arm11-log #x34)) #x00000059) ; NSPI2 GIC SPI #x59

    ;; Verify zero faults and zero unmapped accesses across the entire live coupled run
    (check-eq 46 *lle-fault* 0)
    (check-eq 47 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-coupled-arm9-arm11-card-nspi-sd-ndma)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_arm9_arm11_card_nspi_sd_ndma failed"))
  (say 0 "ctr_lle_coupled_arm9_arm11_card_nspi_sd_ndma: PASS")
  nil)

(main)
