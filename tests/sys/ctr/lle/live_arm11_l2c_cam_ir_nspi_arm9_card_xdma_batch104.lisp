;;;; live_arm11_l2c_cam_ir_nspi_arm9_card_xdma_batch104.lisp - 3DS (CTR) LLE Batch 104:
;;;;   Live Dual-CPU ARM11 Core 0 + ARM946E-S Integration via lle-step:
;;;;   - Live ARM11 Core 0 (#x1FF80100, System mode #xDF):
;;;;     1) L2C-310 (#x17E10000, New3DS L2 cache controller): verifies CACHE_ID (#x410000C8) &
;;;;        CACHE_TYPE (#x1C100100), configures AUX_CTRL/TAG_LAT/DATA_LAT/PREFETCH/POWER/CTRL,
;;;;        reads back CTRL (1) & AUX_CTRL (#x00020000), runs cache maintenance INV_BY_WAY
;;;;        (#x77C) & CACHE_SYNC (#x730), saturates EV_VAL0 (#xFFFFFFFF) -> GIC SPI #x76, acks.
;;;;     2) CAM (#x10205000, Camera interface): configures trim window, enables CAM_MCNT/CAM_CNT
;;;;        -> GIC SPI #x4E, verifies FIFO-ready status (#x89000022), drains 4 seeded pixel words
;;;;        (#xCA104001..#xCA104004), verifies post-drain status (#x81000022) & SPI #x4E deassert.
;;;;     3) IR (#x1014B000, Infrared transceiver): configures IR_BAUD (#x73) & IR_CNT loopback +
;;;;        RX IRQ enable (#x0103), transmits 4 bytes -> GIC SPI #x6D, verifies IR_STAT
;;;;        (#x80000405), drains & assembles #x5B4A1004, acks SPI #x6D & disables IR.
;;;;     4) NSPI1 (#x10142000) & NSPI2 (#x10143000): NSPI1 dev 1 NVRAM RDID (#x9F -> JEDEC
;;;;        #x00124020) with GIC SPI #x58 ack, NSPI1 dev 0 CODEC TSC2117 reg 5 write/readback
;;;;        (#xB4), and NSPI2 generic FIFO round-trip (#x1042AA55).
;;;;     5) CFG11/PDN (#x10140FFC, #x10141200..#x10141300): reads CFG11_SOCINFO (#x00000007),
;;;;        configures PDN_GPU/I2S/CAMERA power gates, triggers New3DS PDN_LGR_SOCMODE (0 -> 5)
;;;;        with GIC SPI #x59 ack.
;;;;     6) Sends PXI11->9 request (#x1040CAFE, FCRAM #x2000A000) + PXI_SYNC11 -> ARM9 IRQ9 #12,
;;;;        halts in WFI waiting for ARM9 PXI_SYNC9 (GIC SPI #x50), and verifies ACK (#x1040ACE9),
;;;;        AES CT0 (#x2463D295), digest (#x41456709), XDMA, AES-128-ECB, and CFG9 outputs on-CPU.
;;;;   - Live ARM946E-S (#x00000100 in ITCM):
;;;;     1) Wakes from WFI on PXI_SYNC11 (IRQ9 #12), pops PXI request & FCRAM base.
;;;;     2) CTRCARD (#x10164000) & NTRCARD (#x10004000): reads CTRCARD Chip ID (#x82000000 ->
;;;;        #xC2FA1041), enables NTRCARD AUXSPICNT IRQ9 #23, reads NTRCARD Chip ID (#x90 ->
;;;;        #xC2FA1041) & 2 seeded ROM words (#xB7 @ +0x200/+0x204 -> #x104E0100/#x104E0104).
;;;;     3) PL330 XDMA (#x1000C000): reads CR0/CR3, runs live PL330 microcode copying 4 words
;;;;        from ARM9 WRAM #x08001100 to shared FCRAM #x2000A000 with event 3 -> IRQ9 #28 ack.
;;;;     4) AES Hardware Keyslot Scrambler (#x10009000, slot #x2C): derives NormalKey from
;;;;        KeyX + KeyY via KEYXFIFO/KEYYFIFO, runs live AES-128-ECB encrypt + decrypt with
;;;;        IRQ9 #15 acks, verifying bit-for-bit plaintext recovery on-CPU.
;;;;     5) CFG9 (#x10000000/#x10010000): exercises CFG9_CARDPOWER (1 -> 2), unlocks New3DS
;;;;        extended ARM9 WRAM via CFG9_EXTMEMCNT9 (= 1) and verifies #x08100000 R/W (#x9E3D1041),
;;;;        and verifies CFG9_BOOTENV (7) & CFG9_UNITINFO (1).
;;;;     6) Replies with ACK (#x1040ACE9) + CT0 (#x2463D295) + digest (#x41456709) over PXI9->11
;;;;        + PXI_SYNC9 -> ARM11 GIC SPI #x50 wake.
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

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

(defun emit-orr-lsl (rd rn rm shift)
  (declare (type u32 rd rn rm shift))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand shift 31) 7)
                  (logand rm #xF)))
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-arm11-l2c-cam-ir-nspi-arm9-card-xdma-batch104 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram-buf #x2000A000)
        (rom-stage #x20010000)
        (xdma-mc   #x08001000)
        (xdma-src  #x08001100)
        (arm9-log  #x08002000)
        (arm11-log #x1FF82000)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram-buf rom-stage xdma-mc xdma-src arm9-log arm11-log
                       arm9-park-pc arm11-park-pc))

    ;; Enable MPCore GIC SPIs on ARM11 Core 0:
    ;;   #x4E (CAM), #x50 (PXI_SYNC9), #x58 (NSPI1), #x59 (PDN_LGR_SOCMODE),
    ;;   #x6D (IR), #x76 (L2C-310)
    (gic-enable-core-id #x4E 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x58 0)
    (gic-enable-core-id #x59 0)
    (gic-enable-core-id #x6D 0)
    (gic-enable-core-id #x76 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI11->9), #15 (AES),
    ;; #23 (NTRCARD/CTRCARD), #28 (XDMA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 23) (ash 1 28)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero shared FCRAM buffer and CPU result logs
    (dotimes (i 32)
      (lle-write32 0 (+ fcram-buf (* i 4)) 0)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))

    ;; Stage 1024-byte test Gamecard ROM and insert CTR/NTR card with custom Chip ID
    (dotimes (i 256)
      (lle-write32 0 (+ rom-stage (* i 4)) 0))
    (lle-write32 0 (+ rom-stage #x000) #x104CA001)
    (lle-write32 0 (+ rom-stage #x004) #x104CA002)
    (lle-write32 0 (+ rom-stage #x200) #x104E0100)
    (lle-write32 0 (+ rom-stage #x204) #x104E0104)
    (card-load-rom rom-stage #x400 1)
    (card-set-chip-id #xC2FA1041)

    ;; Pre-push 4 camera pixel words into CAM FIFO (IRQ stays low until ARM11 enables CAM_CNT)
    (cam-push-word #xCA104001)
    (cam-push-word #xCA104002)
    (cam-push-word #xCA104003)
    (cam-push-word #xCA104004)

    ;; =======================================================================
    ;; Live ARM11 Core 0 Program (#x1FF80100, literal pool #x1FF80800)
    ;; =======================================================================
    (setq *emit-arm9* 0 *emit-pc* #x1FF80100 *emit-lit* #x1FF80800)

    (emit-lit 11 arm11-log)          ; r11 = arm11-log (#x1FF82000)
    (emit-lit 10 #x17E00100)         ; r10 = MPCore GICC base

    ;; 1) L2C-310 (#x17E10000): ID/type/config, cache maintenance sync/inv, EV_VAL0 -> SPI #x76
    (emit-lit 4 #x17E10000)          ; r4 = L2C-310 base
    (emit-ldr 1 4 #x000)             ; CACHE_ID = #x410000C8
    (emit-str 1 11 #x000)            ; arm11-log[0]
    (emit-ldr 1 4 #x004)             ; CACHE_TYPE = #x1C100100
    (emit-str 1 11 #x004)            ; arm11-log[1]
    (emit-lit 1 #x00020000) (emit-str 1 4 #x104) ; AUX_CTRL
    (emit-lit 1 #x00000111) (emit-str 1 4 #x108) ; TAG_LAT
    (emit-lit 1 #x00000121) (emit-str 1 4 #x10C) ; DATA_LAT
    (emit-lit 1 #x30000007) (emit-str 1 4 #xF60) ; PREFETCH_CTRL
    (emit-mov 1 3)          (emit-str 1 4 #xF80) ; POWER_CTRL
    (emit-mov 1 1)          (emit-str 1 4 #x100) ; CTRL = 1 (enable L2C)
    (emit-ldr 1 4 #x100)             ; readback CTRL = 1
    (emit-str 1 11 #x008)            ; arm11-log[2]
    (emit-ldr 1 4 #x104)             ; readback AUX_CTRL = #x00020000
    (emit-str 1 11 #x00C)            ; arm11-log[3]
    ;; Cache maintenance: INV_BY_WAY (#x77C) & CACHE_SYNC (#x730)
    (emit-lit 1 #x0000FFFF) (emit-str 1 4 #x77C) ; INV_BY_WAY (all ways)
    (emit-ldr 1 4 #x77C)             ; completes immediately -> 0
    (emit-mov 2 0)          (emit-str 2 4 #x730) ; CACHE_SYNC
    (emit-ldr 2 4 #x730)             ; completes immediately -> 0
    (emit-orr 1 1 2)
    (emit-str 1 11 #x010)            ; arm11-log[4] = 0 (sync/inv complete)
    ;; Event counter overflow -> GIC SPI #x76
    (emit-mov 1 1)          (emit-str 1 4 #x214) ; INT_MASK = 1 (ECNTR)
    (emit-mov 1 5)          (emit-str 1 4 #x208) ; EV_CFG0 = source 1, int mode 1
    (emit-mov 1 1)          (emit-str 1 4 #x200) ; EV_CTRL = 1 (enable)
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 4 #x210) ; EV_VAL0 saturate -> GIC SPI #x76
    (emit-ldr 1 4 #x218)             ; INT_MASK_STAT = 1
    (emit-str 1 11 #x014)            ; arm11-log[5]
    (emit-ldr 2 10 #x00C)            ; GICC_IAR -> #x76
    (emit-str 2 11 #x018)            ; arm11-log[6] = #x76
    (emit-mov 1 1)          (emit-str 1 4 #x220) ; INT_CLR = 1 -> deasserts SPI #x76
    (emit-str 2 10 #x010)            ; GICC_EOIR = #x76
    (emit-ldr 1 4 #x21C)             ; INT_RAW = 0
    (emit-str 1 11 #x01C)            ; arm11-log[7] = 0

    ;; 2) CAM (#x10205000): trim + enable -> GIC SPI #x4E, drain 4 pixel words
    (emit-lit 4 #x10205000)          ; r4 = CAM base
    (emit-lit 1 #x00100020) (emit-str 1 4 #x010) ; CAM_TRIM_START
    (emit-lit 1 #x00EF013F) (emit-str 1 4 #x014) ; CAM_TRIM_END
    (emit-lit 1 #x81000002) (emit-str 1 4 #x000) ; CAM_MCNT=#x0002, CAM_CNT=#x8100 -> SPI #x4E
    (emit-ldr 1 4 #x000)             ; status with FIFO ready = #x89000022
    (emit-str 1 11 #x020)            ; arm11-log[8]
    (emit-ldr 2 10 #x00C)            ; GICC_IAR -> #x4E
    (emit-str 2 11 #x024)            ; arm11-log[9] = #x4E
    (emit-ldr 5 4 #x004)             ; CAM pixel 0 = #xCA104001
    (emit-ldr 6 4 #x004)             ; CAM pixel 1 = #xCA104002
    (emit-ldr 7 4 #x004)             ; CAM pixel 2 = #xCA104003
    (emit-ldr 8 4 #x004)             ; CAM pixel 3 = #xCA104004 (empties FIFO -> SPI #x4E low)
    (emit-str 2 10 #x010)            ; GICC_EOIR = #x4E
    (emit-str 5 11 #x028)            ; arm11-log[10] = #xCA104001
    (emit-str 8 11 #x02C)            ; arm11-log[11] = #xCA104004
    (emit-ldr 1 4 #x000)             ; status after drain = #x81000022
    (emit-str 1 11 #x030)            ; arm11-log[12]

    ;; 3) IR (#x1014B000): baud + loopback 4 bytes -> GIC SPI #x6D, assemble #x5B4A1004
    (emit-lit 4 #x1014B000)          ; r4 = IR base
    (emit-mov 1 #x73)       (emit-str 1 4 #x00C) ; IR_BAUD = #x73
    (emit-lit 1 #x00000103) (emit-str 1 4 #x000) ; IR_CNT = EN | LOOPBACK | RX_IRQ_EN
    (emit-mov 1 #x04)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x10)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x4A)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x5B)       (emit-strb 1 4 #x008)
    (emit-ldr 1 4 #x004)             ; IR_STAT = #x80000405
    (emit-str 1 11 #x034)            ; arm11-log[13]
    (emit-ldr 2 10 #x00C)            ; GICC_IAR -> #x6D
    (emit-str 2 11 #x038)            ; arm11-log[14] = #x6D
    (emit-ldrb 5 4 #x008)            ; byte 0 = #x04
    (emit-ldrb 6 4 #x008)            ; byte 1 = #x10
    (emit-orr-lsl 5 5 6 8)
    (emit-ldrb 6 4 #x008)            ; byte 2 = #x4A
    (emit-orr-lsl 5 5 6 16)
    (emit-ldrb 6 4 #x008)            ; byte 3 = #x5B (empties RX FIFO -> SPI #x6D low)
    (emit-orr-lsl 5 5 6 24)          ; r5 = #x5B4A1004
    (emit-str 2 10 #x010)            ; GICC_EOIR = #x6D
    (emit-mov 1 0)          (emit-str 1 4 #x000) ; disable IR
    (emit-str 5 11 #x03C)            ; arm11-log[15] = #x5B4A1004

    ;; 4) NSPI1 (#x10142000) NVRAM RDID + GIC SPI #x58 ack, CODEC reg write/readback,
    ;;    and NSPI2 (#x10143000) generic FIFO transfer
    (emit-lit 4 #x10142000)          ; NSPI1 base
    (emit-lit 1 #x0000A040) (emit-str 1 4 #x000) ; START | DIR=write | dev=1 (NVRAM) -> SPI #x58
    (emit-ldr 2 10 #x00C)            ; GICC_IAR -> #x58
    (emit-str 2 11 #x040)            ; arm11-log[16] = #x58
    (emit-mov 1 1)          (emit-str 1 4 #x01C) ; W1C NSPI1 INT_STAT bit 0 -> deasserts SPI #x58
    (emit-str 2 10 #x010)            ; GICC_EOIR = #x58
    (emit-mov 1 #x9F)       (emit-strb 1 4 #x00C) ; NVRAM RDID -> queues JEDEC #x00124020
    (emit-mov 1 1)          (emit-str 1 4 #x004) ; NSPI1 CS deassert
    (emit-ldr 1 4 #x00C)             ; pop JEDEC ID #x00124020
    (emit-str 1 11 #x044)            ; arm11-log[17]
    ;; NSPI1 dev 0 (CODEC TSC2117): mask IRQ, write page 0 reg 5 = #xB4, read back
    (emit-mov 1 #x0F)       (emit-str 1 4 #x018) ; NSPI1 INT_MASK = #x0F
    (emit-mov 1 2)          (emit-str 1 4 #x008) ; NSPI1 BLKLEN = 2
    (emit-lit 1 #x0000A000) (emit-str 1 4 #x000) ; START | DIR=write | dev=0 (CODEC)
    (emit-lit 1 #x0000B40A) (emit-strh 1 4 #x00C) ; byte 0 = (5<<1)|0 (#x0A), byte 1 = #xB4
    (emit-mov 1 1)          (emit-str 1 4 #x004) ; CS deassert
    (emit-mov 1 1)          (emit-str 1 4 #x008) ; NSPI1 BLKLEN = 1
    (emit-lit 1 #x00008000) (emit-str 1 4 #x000) ; START | DIR=read | dev=0 (CODEC)
    (emit-mov 1 #x0B)       (emit-strb 1 4 #x00C) ; (5<<1)|1 (#x0B) -> queues reg 5 (#xB4)
    (emit-mov 1 1)          (emit-str 1 4 #x004) ; CS deassert
    (emit-ldr 1 4 #x00C)             ; pop #x000000B4
    (emit-str 1 11 #x048)            ; arm11-log[18]
    (emit-mov 1 #x0F)       (emit-str 1 4 #x01C) ; W1C NSPI1 INT_STAT
    ;; NSPI2 (#x10143000) generic FIFO round-trip
    (emit-lit 4 #x10143000)
    (emit-lit 1 #x1042AA55) (emit-str 1 4 #x00C)
    (emit-ldr 1 4 #x00C)
    (emit-str 1 11 #x04C)            ; arm11-log[19] = #x1042AA55

    ;; 5) CFG11 (#x10140FFC) & PDN (#x10141200..#x10141300) + PDN_LGR_SOCMODE GIC SPI #x59 ack
    (emit-lit 4 #x10140FFC)
    (emit-ldr 1 4 #x000)             ; CFG11_SOCINFO -> #x00000007 (New3DS bit 2 set)
    (emit-str 1 11 #x050)            ; arm11-log[20]
    (emit-lit 4 #x10141200)          ; PDN peripheral power gates
    (emit-mov 1 #x07)       (emit-str 1 4 #x000) ; PDN_GPU_CNT = 7
    (emit-mov 1 #x03)       (emit-str 1 4 #x020) ; PDN_I2S_CNT = 3
    (emit-mov 1 #x01)       (emit-str 1 4 #x024) ; PDN_CAMERA_CNT = 1
    (emit-ldr 1 4 #x000)             ; readback PDN_GPU_CNT = 7
    (emit-str 1 11 #x054)            ; arm11-log[21]
    (emit-mov 1 #x05)       (emit-str 1 4 #x100) ; PDN_LGR_SOCMODE (0 -> 5) -> GIC SPI #x59
    (emit-ldr 2 10 #x00C)            ; GICC_IAR -> #x59
    (emit-str 2 11 #x058)            ; arm11-log[22] = #x59
    (emit-ldr 1 4 #x100)             ; readback PDN_LGR_SOCMODE = 5
    (emit-str 1 11 #x05C)            ; arm11-log[23] = 5
    (emit-str 2 10 #x010)            ; GICC_EOIR = #x59

    ;; 6) Send PXI11->9 request (#x1040CAFE, fcram-buf) & wake ARM9 via PXI_SYNC11 -> IRQ9 #12
    (emit-lit 4 #x10163000)          ; r4 = PXI11 base
    (emit-lit 1 #x00008000) (emit-str 1 4 #x004) ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x1040CAFE) (emit-str 1 4 #x008) ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram-buf)  (emit-str 1 4 #x008) ; PXI_SEND11 word 1 = FCRAM base
    (emit-lit 1 #xA000A300) (emit-str 1 4 #x000) ; PXI_SYNC11 -> ARM9 IRQ9 #12, sync byte #xA3

    ;; Halt ARM11 Core 0 in WFI until ARM9 completes CTRCARD/NTRCARD + XDMA + AES #x2C + CFG9
    (emit-wfi)

    ;; Wakeup: ack GIC SPI #x50, pop PXI9->11 reply, verify ACK/CT0/digest + FCRAM outputs on-CPU
    (emit-ldr 1 10 #x00C)            ; GICC_IAR -> #x50
    (emit-str 1 11 #x060)            ; arm11-log[24] = #x50
    (emit-str 1 10 #x010)            ; GICC_EOIR = #x50
    (emit-ldr 1 4 #x000)             ; PXI_SYNC11 low byte = #xA4
    (emit-and-imm 1 1 #xFF)
    (emit-str 1 11 #x064)            ; arm11-log[25] = #xA4
    (emit-ldr 5 4 #x00C) (emit-str 5 11 #x068) ; arm11-log[26] = #x1040ACE9 (ACK token)
    (emit-ldr 6 4 #x00C) (emit-str 6 11 #x06C) ; arm11-log[27] = #x2463D295 (AES CT0)
    (emit-ldr 7 4 #x00C) (emit-str 7 11 #x070) ; arm11-log[28] = #x41456709 (ARM9 digest)

    ;; Live on-CPU verification of PXI reply, FCRAM XDMA block, AES-128-ECB CT, and CFG9 outputs
    (emit-lit 9 fcram-buf)
    (emit-mov 8 0)
    (emit-lit 2 #x1040ACE9) (emit-eor 1 5 2) (emit-orr 8 8 1)
    (emit-lit 2 #x2463D295) (emit-eor 1 6 2) (emit-orr 8 8 1)
    (emit-lit 2 #x41456709) (emit-eor 1 7 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x000) (emit-lit 2 #x104E0100) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x004) (emit-lit 2 #x104E0104) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x008) (emit-lit 2 #xC2FA1041) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x00C) (emit-lit 2 #x104D0A01) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x020) (emit-lit 2 #x2463D295) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x024) (emit-lit 2 #x6F29BD31) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x028) (emit-lit 2 #xC02860C3) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x02C) (emit-lit 2 #x08DD782B) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x030) (emit-mov 2 2)         (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x034) (emit-lit 2 #x9E3D1041) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x038) (emit-mov 2 7)         (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x03C) (emit-mov 2 1)         (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-str 8 11 #x074)            ; arm11-log[29] = 0 on exact on-CPU match

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; =======================================================================
    ;; Live ARM946E-S Program (#x00000100 in ITCM, literal pool #x00000800)
    ;; =======================================================================
    (setq *emit-arm9* 1 *emit-pc* #x00000100 *emit-lit* #x00000800)

    (emit-lit 11 arm9-log)           ; r11 = arm9-log (#x08002000)
    (emit-lit 10 #x10001000)         ; r10 = IRQ9 base
    (emit-lit 0  #x10008000)         ; r0  = PXI9 base

    ;; 1) Acknowledge PXI_SYNC11 wakeup IRQ9 #12 and pop PXI11->9 request
    (emit-ldr 1 10 #x004)            ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 1 11 #x000)            ; arm9-log[0] = #x00001000
    (emit-str 1 10 #x004)            ; W1C ack IRQ9 #12
    (emit-ldr 1 0 #x000)             ; PXI_SYNC9 low byte = #xA3
    (emit-and-imm 1 1 #xFF)
    (emit-str 1 11 #x004)            ; arm9-log[1] = #xA3
    (emit-ldr 1 0 #x00C)             ; token = #x1040CAFE
    (emit-str 1 11 #x008)            ; arm9-log[2] = #x1040CAFE
    (emit-ldr 9 0 #x00C)             ; r9 = fcram-buf (#x2000A000)
    (emit-str 9 11 #x00C)            ; arm9-log[3] = fcram-buf

    ;; 2) CTRCARD (#x10164000) Chip-ID + NTRCARD (#x10004000) Chip-ID & ROM reads + IRQ9 #23
    (emit-lit 4 #x10164000)          ; r4 = CTRCARD base
    (emit-lit 1 #x82000000) (emit-str 1 4 #x020) ; CTRCARD_CMD0 = #x82000000 (Chip ID)
    (emit-mov 1 0)          (emit-str 1 4 #x024) ; CTRCARD_CMD1 = 0
    (emit-lit 1 #x80000000) (emit-str 1 4 #x000) ; CTRCARD_CNT START (IRQ_EN=0)
    (emit-ldr 1 4 #x000)             ; DRQ bit 27 set (#x08000000)
    (emit-str 1 11 #x010)            ; arm9-log[4] = #x08000000
    (emit-ldr 5 4 #x030)             ; r5 = CTRCARD_FIFO -> #xC2FA1041
    (emit-str 5 11 #x014)            ; arm9-log[5] = #xC2FA1041

    (emit-lit 4 #x10004000)          ; r4 = NTRCARD base
    (emit-lit 1 #x0000C000) (emit-str 1 4 #x000) ; AUXSPICNT = EN | IRQ9 #23 EN
    ;; NTRCARD Chip ID (#x90)
    (emit-mov 1 #x90)       (emit-str 1 4 #x008) ; CMD_LO = #x00000090
    (emit-mov 1 0)          (emit-str 1 4 #x00C) ; CMD_HI = 0
    (emit-lit 1 #x80000000) (emit-str 1 4 #x004) ; ROMCTRL START
    (emit-ldr 6 4 #x010)             ; r6 = NTRCARD Chip ID (#xC2FA1041), fires IRQ9 #23
    (emit-str 6 11 #x018)            ; arm9-log[6] = #xC2FA1041
    (emit-ldr 1 10 #x004)            ; IRQ9_IF -> #x00800000 (bit 23)
    (emit-str 1 11 #x01C)            ; arm9-log[7] = #x00800000
    (emit-str 1 10 #x004)            ; W1C ack IRQ9 #23
    ;; NTRCARD ROM Read 0 (#xB7 @ offset #x00000200, 1 word = code 7)
    (emit-lit 1 #x020000B7) (emit-str 1 4 #x008)
    (emit-mov 1 0)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x87000000) (emit-str 1 4 #x004)
    (emit-ldr 7 4 #x010)             ; r7 = #x104E0100, fires IRQ9 #23
    (emit-str 7 11 #x020)            ; arm9-log[8] = #x104E0100
    (emit-ldr 1 10 #x004) (emit-str 1 10 #x004) ; ack IRQ9 #23
    ;; NTRCARD ROM Read 1 (#xB7 @ offset #x00000204, 1 word = code 7)
    (emit-lit 1 #x020000B7) (emit-str 1 4 #x008)
    (emit-mov 1 4)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x87000000) (emit-str 1 4 #x004)
    (emit-ldr 8 4 #x010)             ; r8 = #x104E0104, fires IRQ9 #23
    (emit-str 8 11 #x024)            ; arm9-log[9] = #x104E0104
    (emit-ldr 1 10 #x004) (emit-str 1 10 #x004) ; ack IRQ9 #23

    ;; 3) PL330 XDMA (#x1000C000): copy 4 words from WRAM #x08001100 -> FCRAM #x2000A000
    ;; Populate PL330 microcode at #x08001000 (SAR=#x08001100, DAR=#x2000A000, CCR=#x000D4035,
    ;; DMALD, DMAST, DMASEV 3, DMAEND)
    (emit-lit 4 xdma-mc)
    (emit-lit 1 #x110000BC) (emit-str 1 4 #x000)
    (emit-lit 1 #x02BC0800) (emit-str 1 4 #x004)
    (emit-lit 1 #x2000A000) (emit-str 1 4 #x008)
    (emit-lit 1 #x403501BC) (emit-str 1 4 #x00C)
    (emit-lit 1 #x0804000D) (emit-str 1 4 #x010)
    (emit-lit 1 #x00001834) (emit-str 1 4 #x014)
    ;; Populate 4-word source block at #x08001100: [ROM0, ROM1, ChipID, #x104D0A01]
    (emit-lit 4 xdma-src)
    (emit-str 7 4 #x000)             ; #x104E0100
    (emit-str 8 4 #x004)             ; #x104E0104
    (emit-str 5 4 #x008)             ; #xC2FA1041
    (emit-lit 1 #x104D0A01) (emit-str 1 4 #x00C)
    ;; Read XDMA CR0/CR3 and launch PL330 channel 2 via DBGINST0/DBGINST1/DBGCMD
    (emit-lit 4 #x1000C000)          ; r4 = XDMA base
    (emit-ldr 1 4 #xE00) (emit-str 1 11 #x028) ; arm9-log[10] = CR0 (#x00038171)
    (emit-ldr 1 4 #xE0C) (emit-str 1 11 #x02C) ; arm9-log[11] = CR3 (#x000000FF)
    (emit-mov 1 8)          (emit-str 1 4 #x020) ; INTEN = bit 3 (event 3)
    (emit-lit 1 #x02A00000) (emit-str 1 4 #xD08) ; DBGINST0 = DMAGO ch=2, op=#xA0
    (emit-lit 1 xdma-mc)    (emit-str 1 4 #xD0C) ; DBGINST1 = #x08001000
    (emit-mov 1 0)          (emit-str 1 4 #xD04) ; DBGCMD = 0 -> runs PL330 + IRQ9 #28
    (emit-ldr 1 4 #x024) (emit-str 1 11 #x030) ; arm9-log[12] = INT_EVENT_RIS (#x08)
    (emit-mov 1 8)          (emit-str 1 4 #x02C) ; INTCLR = #x08
    (emit-ldr 1 10 #x004) (emit-str 1 11 #x034) ; arm9-log[13] = IRQ9_IF (#x10000000, bit 28)
    (emit-str 1 10 #x004)            ; W1C ack IRQ9 #28

    ;; 4) AES Hardware Keyslot Scrambler (#x10009000, 3DS slot #x2C) + live AES-128-ECB enc/dec
    (emit-lit 4 #x10009000)          ; r4 = AES base
    ;; KEYSEL=#x2C, KEYCNT=#xAC (flush FIFOs | 3DS scrambler | slot #x2C)
    (emit-lit 1 #x0000AC2C) (emit-str 1 4 #x010)
    ;; KeyX -> KEYXFIFO (#x104)
    (emit-lit 1 #x10402345) (emit-str 1 4 #x104)
    (emit-lit 1 #x6789ABCD) (emit-str 1 4 #x104)
    (emit-lit 1 #xEFFEDCBA) (emit-str 1 4 #x104)
    (emit-lit 1 #x98765432) (emit-str 1 4 #x104)
    ;; KeyY -> KEYYFIFO (#x108) -> triggers 3DS hardware scrambler into slot #x2C
    (emit-lit 1 #x10401122) (emit-str 1 4 #x108)
    (emit-lit 1 #x33445566) (emit-str 1 4 #x108)
    (emit-lit 1 #x778899AA) (emit-str 1 4 #x108)
    (emit-lit 1 #xBBCCDDEE) (emit-str 1 4 #x108)
    ;; AES-128-ECB Encrypt (MODE=7, IN_BE=1, OUT_BE=1, IRQ_EN=1, START=1, FLUSH=1)
    (emit-lit 1 #x00010000) (emit-str 1 4 #x004) ; BLKCNT = 1
    (emit-lit 1 #xF8C00C00) (emit-str 1 4 #x000) ; AES_CNT ECB encrypt
    ;; Feed 4 plaintext words from XDMA output in FCRAM (#x2000A000..#x2000A00C)
    (dotimes (i 4)
      (emit-ldr 1 9 (* i 4))
      (emit-str 1 4 #x008))
    ;; Ack AES IRQ9 #15
    (emit-ldr 1 10 #x004) (emit-str 1 11 #x038) ; arm9-log[14] = #x00008000 (bit 15)
    (emit-str 1 10 #x004)
    ;; Pop 4 ciphertext words -> FCRAM +0x20..+0x2C, keep CT0 in r6, accumulate digest in r3
    ;; digest = CT0 ^ CT1 ^ CT2 ^ CT3 ^ ROM0 (r7) ^ ROM1 (r8) ^ ChipID (r5) = #x41456709
    (emit-eor 3 7 8)
    (emit-eor 3 3 5)
    (emit-ldr 6 4 #x00C) (emit-str 6 9 #x020) (emit-eor 3 3 6)
    (emit-ldr 1 4 #x00C) (emit-str 1 9 #x024) (emit-eor 3 3 1)
    (emit-ldr 1 4 #x00C) (emit-str 1 9 #x028) (emit-eor 3 3 1)
    (emit-ldr 1 4 #x00C) (emit-str 1 9 #x02C) (emit-eor 3 3 1)
    ;; AES-128-ECB Decrypt (MODE=6, IN_BE=1, OUT_BE=1, IRQ_EN=1, START=1, FLUSH=1)
    (emit-lit 1 #x00010000) (emit-str 1 4 #x004) ; BLKCNT = 1
    (emit-lit 1 #xF0C00C00) (emit-str 1 4 #x000) ; AES_CNT ECB decrypt
    (dotimes (i 4)
      (emit-ldr 1 9 (+ #x020 (* i 4)))
      (emit-str 1 4 #x008))
    (emit-ldr 1 10 #x004) (emit-str 1 10 #x004) ; ack AES IRQ9 #15
    ;; Verify bit-for-bit plaintext recovery against FCRAM +0x00..+0x0C on-CPU
    (emit-mov 8 0)
    (dotimes (i 4)
      (emit-ldr 1 4 #x00C)
      (emit-ldr 2 9 (* i 4))
      (emit-eor 1 1 2)
      (emit-orr 8 8 1))
    (emit-str 8 11 #x03C)            ; arm9-log[15] = 0 on exact ECB round-trip match

    ;; 5) CFG9 (#x10000000 & #x10010000): CARDPOWER, EXTMEMCNT9 + #x08100000 R/W, BOOTENV, UNITINFO
    (emit-lit 5 #x10000000)
    (emit-mov 1 #x01)       (emit-strb 1 5 #x010) ; CFG9_CARDPOWER (1 -> 2)
    (emit-ldr 1 5 #x010)    (emit-str 1 9 #x030)  ; fcram-buf[12] = 2
    (emit-mov 1 #x01)       (emit-str 1 5 #x200)  ; CFG9_EXTMEMCNT9 = 1 (unlock N3DS ext WRAM)
    (emit-lit 4 #x08100000)
    (emit-lit 1 #x9E3D1041) (emit-str 1 4 #x000)
    (emit-ldr 2 4 #x000)    (emit-str 2 9 #x034)  ; fcram-buf[13] = #x9E3D1041
    (emit-lit 5 #x10010000)
    (emit-mov 1 #x07)       (emit-str 1 5 #x000)  ; CFG9_BOOTENV = 7
    (emit-ldr 1 5 #x000)    (emit-str 1 9 #x038)  ; fcram-buf[14] = 7
    (emit-mov 1 #x01)       (emit-str 1 5 #x010)  ; CFG9_UNITINFO = 1
    (emit-ldr 1 5 #x010)    (emit-str 1 9 #x03C)  ; fcram-buf[15] = 1

    ;; 6) Reply to ARM11 via PXI9->11 (#x1040ACE9, AES CT0, digest) + PXI_SYNC9 -> SPI #x50
    (emit-lit 1 #x1040ACE9) (emit-str 1 0 #x008) ; PXI_SEND9 word 0 = ACK (#x1040ACE9)
    (emit-str 6 0 #x008)             ; PXI_SEND9 word 1 = AES-128-ECB CT0 (#x2463D295)
    (emit-str 3 0 #x008)             ; PXI_SEND9 word 2 = digest (#x41456709)
    (emit-lit 1 #xA000A400) (emit-str 1 0 #x000) ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0

    (setq arm9-park-pc *emit-pc*)
    (emit-park)

    ;; Launch ARM11 Core 0 in System mode (#xDF) and ARM946E-S halted in WFI (#xD3)
    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xDF
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x00000100
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 1)

    ;; Step live dual-CPU loop until full peripheral sequence + PXI handshake completes
    (dotimes (i 1800) (lle-step))

    ;; Verify both CPUs executed live instructions and reached their park loops cleanly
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

    ;; Verify ARM11 Core 0 log (L2C-310, CAM, IR, NSPI1/2, CFG11/PDN, PXI #x50, on-CPU diff==0)
    (check-eq 11 (lle-read32 0 (+ arm11-log #x00)) #x410000C8)
    (check-eq 12 (lle-read32 0 (+ arm11-log #x04)) #x1C100100)
    (check-eq 13 (lle-read32 0 (+ arm11-log #x08)) #x00000001)
    (check-eq 14 (lle-read32 0 (+ arm11-log #x0C)) #x00020000)
    (check-eq 15 (lle-read32 0 (+ arm11-log #x10)) #x00000000)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x14)) #x00000001)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x18)) #x00000076)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x1C)) #x00000000)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x20)) #x89000022)
    (check-eq 20 (lle-read32 0 (+ arm11-log #x24)) #x0000004E)
    (check-eq 21 (lle-read32 0 (+ arm11-log #x28)) #xCA104001)
    (check-eq 22 (lle-read32 0 (+ arm11-log #x2C)) #xCA104004)
    (check-eq 23 (lle-read32 0 (+ arm11-log #x30)) #x81000022)
    (check-eq 24 (lle-read32 0 (+ arm11-log #x34)) #x80000405)
    (check-eq 25 (lle-read32 0 (+ arm11-log #x38)) #x0000006D)
    (check-eq 26 (lle-read32 0 (+ arm11-log #x3C)) #x5B4A1004)
    (check-eq 27 (lle-read32 0 (+ arm11-log #x40)) #x00000058)
    (check-eq 28 (lle-read32 0 (+ arm11-log #x44)) #x00124020)
    (check-eq 29 (lle-read32 0 (+ arm11-log #x48)) #x000000B4)
    (check-eq 30 (lle-read32 0 (+ arm11-log #x4C)) #x1042AA55)
    (check-eq 31 (lle-read32 0 (+ arm11-log #x50)) #x00000007)
    (check-eq 32 (lle-read32 0 (+ arm11-log #x54)) #x00000007)
    (check-eq 33 (lle-read32 0 (+ arm11-log #x58)) #x00000059)
    (check-eq 34 (lle-read32 0 (+ arm11-log #x5C)) #x00000005)
    (check-eq 35 (lle-read32 0 (+ arm11-log #x60)) #x00000050)
    (check-eq 36 (lle-read32 0 (+ arm11-log #x64)) #x000000A4)
    (check-eq 37 (lle-read32 0 (+ arm11-log #x68)) #x1040ACE9)
    (check-eq 38 (lle-read32 0 (+ arm11-log #x6C)) #x2463D295)
    (check-eq 39 (lle-read32 0 (+ arm11-log #x70)) #x41456709)
    (check-eq 40 (lle-read32 0 (+ arm11-log #x74)) #x00000000)

    ;; Verify ARM946E-S log (PXI #12, CTRCARD, NTRCARD + IRQ9 #23, XDMA + IRQ9 #28, AES + IRQ9 #15)
    (check-eq 41 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 42 (lle-read32 1 (+ arm9-log #x04)) #x000000A3)
    (check-eq 43 (lle-read32 1 (+ arm9-log #x08)) #x1040CAFE)
    (check-eq 44 (lle-read32 1 (+ arm9-log #x0C)) fcram-buf)
    (check-eq 45 (lle-read32 1 (+ arm9-log #x10)) #x08000000)
    (check-eq 46 (lle-read32 1 (+ arm9-log #x14)) #xC2FA1041)
    (check-eq 47 (lle-read32 1 (+ arm9-log #x18)) #xC2FA1041)
    (check-eq 48 (lle-read32 1 (+ arm9-log #x1C)) #x00800000)
    (check-eq 49 (lle-read32 1 (+ arm9-log #x20)) #x104E0100)
    (check-eq 50 (lle-read32 1 (+ arm9-log #x24)) #x104E0104)
    (check-eq 51 (lle-read32 1 (+ arm9-log #x28)) #x00038171)
    (check-eq 52 (lle-read32 1 (+ arm9-log #x2C)) #x000000FF)
    (check-eq 53 (lle-read32 1 (+ arm9-log #x30)) #x00000008)
    (check-eq 54 (lle-read32 1 (+ arm9-log #x34)) #x10000000)
    (check-eq 55 (lle-read32 1 (+ arm9-log #x38)) #x00008000)
    (check-eq 56 (lle-read32 1 (+ arm9-log #x3C)) #x00000000)

    ;; Verify shared FCRAM XDMA block, AES-128-ECB ciphertext, and CFG9 outputs
    (check-eq 57 (lle-read32 0 (+ fcram-buf #x00)) #x104E0100)
    (check-eq 58 (lle-read32 0 (+ fcram-buf #x04)) #x104E0104)
    (check-eq 59 (lle-read32 0 (+ fcram-buf #x08)) #xC2FA1041)
    (check-eq 60 (lle-read32 0 (+ fcram-buf #x0C)) #x104D0A01)
    (check-eq 61 (lle-read32 0 (+ fcram-buf #x20)) #x2463D295)
    (check-eq 62 (lle-read32 0 (+ fcram-buf #x24)) #x6F29BD31)
    (check-eq 63 (lle-read32 0 (+ fcram-buf #x28)) #xC02860C3)
    (check-eq 64 (lle-read32 0 (+ fcram-buf #x2C)) #x08DD782B)
    (check-eq 65 (lle-read32 0 (+ fcram-buf #x30)) #x00000002)
    (check-eq 66 (lle-read32 0 (+ fcram-buf #x34)) #x9E3D1041)
    (check-eq 67 (lle-read32 0 (+ fcram-buf #x38)) #x00000007)
    (check-eq 68 (lle-read32 0 (+ fcram-buf #x3C)) #x00000001)

    ;; Verify zero faults and zero unmapped accesses
    (check-eq 69 *lle-fault* 0)
    (check-eq 70 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-l2c-cam-ir-nspi-arm9-card-xdma-batch104)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm11_l2c_cam_ir_nspi_arm9_card_xdma_batch104 failed"))
  (say 0 "ctr_lle_live_arm11_l2c_cam_ir_nspi_arm9_card_xdma_batch104: PASS")
  nil)

(main)
