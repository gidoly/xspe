;;;; live_dualcpu_cart_xdma_l2c_keyslot_batch94.lisp - 3DS (CTR) LLE Batch 94:
;;;;   Live Dual-CPU ARM11 MPCore + ARM946E-S Remaining CTR Hardware Peripherals via lle-step:
;;;;   - Live ARM11 Core 0 (System mode #xDF):
;;;;     1) L2C-310 (#x17E10000, New3DS L2 cache controller): verifies CACHE_ID (#x410000C8) &
;;;;        CACHE_TYPE (#x1C100100), configures AUX/TAG_LAT/DATA_LAT/PREFETCH/POWER/CTRL, saturates
;;;;        EV_VAL0 (#xFFFFFFFF) to raise ECNTR -> GIC SPI #x76 (118), acks/clears cleanly.
;;;;     2) CAM (#x10205000, Camera interface): configures trim window, enables CAM_MCNT/CAM_CNT
;;;;        with IRQ enable -> GIC SPI #x4E (78), drains 4 pixel words from CAM_DATA FIFO, verifies
;;;;        FIFO-ready bit clears and GIC SPI #x4E deasserts.
;;;;     3) IR (#x1014B000, Infrared transceiver): configures IR_BAUD (#x73) & IR_CNT loopback +
;;;;        RX IRQ enable (#x0103), transmits 4 bytes through hardware loopback -> GIC SPI #x6D (109),
;;;;        reads IR_STAT (#x80000405), drains 4 bytes into assembled word #x3C2B1A94, acks GIC SPI #x6D.
;;;;     4) CTRCARD (#x10164000, 3DS gamecard): issues Chip-ID command (#x82000000), verifies DRQ
;;;;        bit 27, reads Chip ID #xC2FA9401 from CTRCARD_FIFO (#x10164030).
;;;;     5) Sends PXI11->9 request (#x9400CAFE, FCRAM #x2000A000, CTRCARD Chip ID #xC2FA9401),
;;;;        triggers PXI_SYNC11 -> ARM9 IRQ9 #12, halts in WFI, wakes on GIC SPI #x50, and performs
;;;;        live on-CPU verification of ARM9 XDMA + AES-keyslot-scrambled ciphertext in FCRAM.
;;;;   - Live ARM946E-S:
;;;;     1) Wakes from WFI on IRQ9 #12, pops PXI11->9 request token, FCRAM base, and Chip ID.
;;;;     2) NTRCARD (#x10004000, ARM9 gamecard): enables AUXSPICNT IRQ9 #23 (#xC000), issues
;;;;        Chip-ID (#x90 -> #xC2FA9401) and two 1-word ROM reads (#xB7 at +0x200/#x204 ->
;;;;        #x945E0100, #x945E0104), acking IRQ9 #23 cleanly.
;;;;     3) XDMA (#x1000C000, ARM9 PL330 DMA): verifies CR0 (#x00038171) & CR3 (#x000000FF),
;;;;        executes live PL330 microcode (DMAMOV SAR/DAR/CCR + DMALD + DMAST + DMASEV 3 + DMAEND)
;;;;        copying 4 words from ARM9 WRAM #x08001100 to shared FCRAM #x2000A000, raising & acking
;;;;        XDMA event 3 -> ARM9 IRQ9 #28.
;;;;     4) AES Hardware Keyslot Scrambler (#x10009000, 3DS slot #x2C): writes KeyX + KeyY via
;;;;        KEYXFIFO/KEYYFIFO to derive NormalKey = ROL128((ROL128(KeyX, 2) ^ KeyY) + C_3DS, 87),
;;;;        runs live AES-128-ECB encrypt (MODE=7, IN_BE/OUT_BE) over the 4 XDMA words -> FCRAM
;;;;        #x2000A020 + IRQ9 #15 ack, then live AES-128-ECB decrypt (MODE=6) + IRQ9 #15 ack
;;;;        verifying bit-for-bit plaintext recovery on-CPU.
;;;;     5) Sends summary reply (#x9400ACE9, AES CT0 #x2DA7E104, NTRCARD ROM0 #x945E0100) back to
;;;;        ARM11 via PXI9->11 + PXI_SYNC9 -> GIC SPI #x50.
;;;;   - Verifies live execution on both CPUs, zero unexpected faults (*lle-fault* == 0),
;;;;     clean IRQ/GIC state, and zero unmapped accesses (*lle-unmapped* == u0).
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

(defun test-live-dualcpu-cart-xdma-l2c-keyslot-batch94 ()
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
    ;;   #x4E (CAM/CTRCARD), #x50 (PXI_SYNC9), #x6D (IR), #x76 (L2C-310)
    (gic-enable-core-id #x4E 0)
    (gic-enable-core-id #x50 0)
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
    (dotimes (i 24)
      (lle-write32 0 (+ fcram-buf (* i 4)) 0)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))

    ;; Stage 1024-byte test Gamecard ROM and insert CTR/NTR card with custom Chip ID
    (dotimes (i 256)
      (lle-write32 0 (+ rom-stage (* i 4)) 0))
    (lle-write32 0 (+ rom-stage #x000) #x94CA0001)
    (lle-write32 0 (+ rom-stage #x004) #x94CA0002)
    (lle-write32 0 (+ rom-stage #x200) #x945E0100)
    (lle-write32 0 (+ rom-stage #x204) #x945E0104)
    (card-load-rom rom-stage #x400 1)
    (card-set-chip-id #xC2FA9401)

    ;; Pre-push 4 camera pixel words into CAM FIFO (IRQ stays low until ARM11 enables CAM_CNT)
    (cam-push-word #xCA009401)
    (cam-push-word #xCA009402)
    (cam-push-word #xCA009403)
    (cam-push-word #xCA009404)

    ;; =======================================================================
    ;; Live ARM11 Core 0 Program (#x1FF80100, literal pool #x1FF80800)
    ;; =======================================================================
    (setq *emit-arm9* 0 *emit-pc* #x1FF80100 *emit-lit* #x1FF80800)

    (emit-lit 11 arm11-log)          ; r11 = arm11-log (#x1FF82000)
    (emit-lit 10 #x17E00100)         ; r10 = MPCore GICC base

    ;; 1) L2C-310 (#x17E10000): ID/type/config + EV_VAL0 overflow -> GIC SPI #x76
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
    (emit-mov 1 1)          (emit-str 1 4 #x214) ; INT_MASK = 1 (ECNTR)
    (emit-mov 1 5)          (emit-str 1 4 #x208) ; EV_CFG0 = source 1, int mode 1
    (emit-mov 1 1)          (emit-str 1 4 #x200) ; EV_CTRL = 1 (enable)
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 4 #x210) ; EV_VAL0 saturate -> GIC SPI #x76
    (emit-ldr 1 4 #x218)             ; INT_MASK_STAT = 1
    (emit-str 1 11 #x008)            ; arm11-log[2]
    (emit-ldr 2 10 #x00C)            ; GICC_IAR -> #x76
    (emit-str 2 11 #x00C)            ; arm11-log[3] = #x76
    (emit-mov 1 1)          (emit-str 1 4 #x220) ; INT_CLR = 1 -> deasserts SPI #x76
    (emit-str 2 10 #x010)            ; GICC_EOIR = #x76
    (emit-ldr 1 4 #x21C)             ; INT_RAW = 0
    (emit-str 1 11 #x010)            ; arm11-log[4] = 0

    ;; 2) CAM (#x10205000): trim + enable -> GIC SPI #x4E, drain 4 pixel words
    (emit-lit 4 #x10205000)          ; r4 = CAM base
    (emit-lit 1 #x00100020) (emit-str 1 4 #x010) ; CAM_TRIM_START
    (emit-lit 1 #x00EF013F) (emit-str 1 4 #x014) ; CAM_TRIM_END
    (emit-lit 1 #x81000002) (emit-str 1 4 #x000) ; CAM_MCNT=#x0002, CAM_CNT=#x8100 -> SPI #x4E
    (emit-ldr 1 4 #x000)             ; status with FIFO ready = #x89000022
    (emit-str 1 11 #x014)            ; arm11-log[5]
    (emit-ldr 2 10 #x00C)            ; GICC_IAR -> #x4E
    (emit-str 2 11 #x018)            ; arm11-log[6] = #x4E
    (emit-ldr 5 4 #x004)             ; CAM pixel 0 = #xCA009401
    (emit-ldr 6 4 #x004)             ; CAM pixel 1 = #xCA009402
    (emit-ldr 7 4 #x004)             ; CAM pixel 2 = #xCA009403
    (emit-ldr 8 4 #x004)             ; CAM pixel 3 = #xCA009404 (empties FIFO -> SPI #x4E low)
    (emit-str 2 10 #x010)            ; GICC_EOIR = #x4E
    (emit-str 5 11 #x01C)            ; arm11-log[7] = #xCA009401
    (emit-str 8 11 #x020)            ; arm11-log[8] = #xCA009404
    (emit-ldr 1 4 #x000)             ; status after drain = #x81000022
    (emit-str 1 11 #x024)            ; arm11-log[9]

    ;; 3) IR (#x1014B000): baud + loopback 4 bytes -> GIC SPI #x6D, assemble #x3C2B1A94
    (emit-lit 4 #x1014B000)          ; r4 = IR base
    (emit-mov 1 #x73)       (emit-str 1 4 #x00C) ; IR_BAUD = #x73
    (emit-lit 1 #x00000103) (emit-str 1 4 #x000) ; IR_CNT = EN | LOOPBACK | RX_IRQ_EN
    (emit-mov 1 #x94)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x1A)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x2B)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x3C)       (emit-strb 1 4 #x008)
    (emit-ldr 1 4 #x004)             ; IR_STAT = #x80000405
    (emit-str 1 11 #x028)            ; arm11-log[10]
    (emit-ldr 2 10 #x00C)            ; GICC_IAR -> #x6D
    (emit-str 2 11 #x02C)            ; arm11-log[11] = #x6D
    (emit-ldrb 5 4 #x008)            ; byte 0 = #x94
    (emit-ldrb 6 4 #x008)            ; byte 1 = #x1A
    (emit-orr-lsl 5 5 6 8)
    (emit-ldrb 6 4 #x008)            ; byte 2 = #x2B
    (emit-orr-lsl 5 5 6 16)
    (emit-ldrb 6 4 #x008)            ; byte 3 = #x3C (empties RX FIFO -> SPI #x6D low)
    (emit-orr-lsl 5 5 6 24)          ; r5 = #x3C2B1A94
    (emit-str 2 10 #x010)            ; GICC_EOIR = #x6D
    (emit-mov 1 0)          (emit-str 1 4 #x000) ; disable IR
    (emit-str 5 11 #x030)            ; arm11-log[12] = #x3C2B1A94

    ;; 4) CTRCARD (#x10164000): Chip-ID command #x82000000 -> #xC2FA9401
    (emit-lit 4 #x10164000)          ; r4 = CTRCARD base
    (emit-lit 1 #x82000000) (emit-str 1 4 #x020) ; CTRCARD_CMD0 = #x82000000
    (emit-mov 1 0)          (emit-str 1 4 #x024) ; CTRCARD_CMD1 = 0
    (emit-lit 1 #x80000000) (emit-str 1 4 #x000) ; CTRCARD_CNT START (IRQ_EN=0)
    (emit-ldr 1 4 #x000)             ; DRQ bit 27 set (#x08000000)
    (emit-str 1 11 #x034)            ; arm11-log[13] = #x08000000
    (emit-ldr 7 4 #x030)             ; r7 = CTRCARD_FIFO -> #xC2FA9401
    (emit-str 7 11 #x038)            ; arm11-log[14] = #xC2FA9401

    ;; 5) Send PXI11->9 request (#x9400CAFE, fcram-buf, CTRCARD Chip ID) & wake ARM9
    (emit-lit 4 #x10163000)          ; r4 = PXI11 base
    (emit-lit 1 #x00008000) (emit-str 1 4 #x004) ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x9400CAFE) (emit-str 1 4 #x008) ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram-buf)  (emit-str 1 4 #x008) ; PXI_SEND11 word 1 = FCRAM base
    (emit-str 7 4 #x008)             ; PXI_SEND11 word 2 = CTRCARD Chip ID (#xC2FA9401)
    (emit-lit 1 #xA0009400) (emit-str 1 4 #x000) ; PXI_SYNC11 -> ARM9 IRQ9 #12, sync byte #x94

    ;; Halt ARM11 Core 0 in WFI until ARM9 finishes NTRCARD + XDMA + AES keyslot & pulses SPI #x50
    (emit-wfi)

    ;; Wakeup: acknowledge GIC SPI #x50, pop PXI9->11 reply, verify FCRAM XDMA + AES-ECB outputs
    (emit-ldr 1 10 #x00C)            ; GICC_IAR -> #x50
    (emit-str 1 11 #x03C)            ; arm11-log[15] = #x50
    (emit-str 1 10 #x010)            ; GICC_EOIR = #x50
    (emit-ldr 1 4 #x000)             ; PXI_SYNC11 low byte = #x94
    (emit-and-imm 1 1 #xFF)
    (emit-str 1 11 #x040)            ; arm11-log[16] = #x94
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #x044) ; arm11-log[17] = #x9400ACE9 (ack token)
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #x048) ; arm11-log[18] = #x2DA7E104 (AES CT0)
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #x04C) ; arm11-log[19] = #x945E0100 (NTRCARD ROM0)

    ;; Live on-CPU verification of FCRAM XDMA block (+0x00..+0x0C) and AES-ECB ciphertext (+0x20..+0x2C)
    (emit-lit 9 fcram-buf)
    (emit-mov 8 0)
    (emit-ldr 1 9 #x000) (emit-lit 2 #x945E0100) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x004) (emit-lit 2 #x945E0104) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x008) (emit-lit 2 #xC2FA9401) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x00C) (emit-lit 2 #x94D0A001) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x020) (emit-lit 2 #x2DA7E104) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x024) (emit-lit 2 #xED58D4C1) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x028) (emit-lit 2 #x47CF8582) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x02C) (emit-lit 2 #x00CE2D9E) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-str 8 11 #x050)            ; arm11-log[20] = 0 on exact on-CPU match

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
    (emit-ldr 1 10 #x004)            ; IRQ9_IF -> #x00001000
    (emit-str 1 11 #x000)            ; arm9-log[0] = #x00001000
    (emit-str 1 10 #x004)            ; W1C ack IRQ9 #12
    (emit-ldr 1 0 #x000)             ; PXI_SYNC9 low byte = #x94
    (emit-and-imm 1 1 #xFF)
    (emit-str 1 11 #x004)            ; arm9-log[1] = #x94
    (emit-ldr 1 0 #x00C)             ; token = #x9400CAFE
    (emit-str 1 11 #x008)            ; arm9-log[2] = #x9400CAFE
    (emit-ldr 9 0 #x00C)             ; r9 = fcram-buf (#x2000A000)
    (emit-str 9 11 #x00C)            ; arm9-log[3] = fcram-buf
    (emit-ldr 5 0 #x00C)             ; r5 = CTRCARD Chip ID from ARM11 (#xC2FA9401)

    ;; 2) NTRCARD (#x10004000): Chip-ID (#x90) + 2 ROM reads (#xB7 @ +0x200, +0x204) + IRQ9 #23
    (emit-lit 4 #x10004000)          ; r4 = NTRCARD base
    (emit-lit 1 #x0000C000) (emit-str 1 4 #x000) ; AUXSPICNT = EN | IRQ9 #23 EN
    ;; Chip ID (#x90)
    (emit-mov 1 #x90)       (emit-str 1 4 #x008) ; CMD_LO = #x00000090
    (emit-mov 1 0)          (emit-str 1 4 #x00C) ; CMD_HI = 0
    (emit-lit 1 #x80000000) (emit-str 1 4 #x004) ; ROMCTRL START
    (emit-ldr 6 4 #x010)             ; r6 = NTRCARD Chip ID (#xC2FA9401), fires IRQ9 #23
    (emit-str 6 11 #x010)            ; arm9-log[4] = #xC2FA9401
    (emit-ldr 1 10 #x004)            ; IRQ9_IF -> #x00800000 (bit 23)
    (emit-str 1 11 #x014)            ; arm9-log[5] = #x00800000
    (emit-str 1 10 #x004)            ; W1C ack IRQ9 #23
    ;; ROM Read 0 (#xB7 @ offset #x00000200, 1 word = code 7)
    (emit-lit 1 #x020000B7) (emit-str 1 4 #x008)
    (emit-mov 1 0)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x87000000) (emit-str 1 4 #x004)
    (emit-ldr 7 4 #x010)             ; r7 = #x945E0100, fires IRQ9 #23
    (emit-str 7 11 #x018)            ; arm9-log[6] = #x945E0100
    (emit-ldr 1 10 #x004) (emit-str 1 10 #x004) ; ack IRQ9 #23
    ;; ROM Read 1 (#xB7 @ offset #x00000204, 1 word = code 7)
    (emit-lit 1 #x020000B7) (emit-str 1 4 #x008)
    (emit-mov 1 4)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x87000000) (emit-str 1 4 #x004)
    (emit-ldr 8 4 #x010)             ; r8 = #x945E0104, fires IRQ9 #23
    (emit-str 8 11 #x01C)            ; arm9-log[7] = #x945E0104
    (emit-ldr 1 10 #x004) (emit-str 1 10 #x004) ; ack IRQ9 #23

    ;; 3) XDMA (#x1000C000, ARM9 PL330): copy 4 words from WRAM #x08001100 -> FCRAM #x2000A000
    ;; Populate PL330 microcode at #x08001000 (SAR=#x08001100, DAR=#x2000A000, CCR=#x000D4035,
    ;; DMALD, DMAST, DMASEV 3, DMAEND)
    (emit-lit 4 xdma-mc)
    (emit-lit 1 #x110000BC) (emit-str 1 4 #x000)
    (emit-lit 1 #x02BC0800) (emit-str 1 4 #x004)
    (emit-lit 1 #x2000A000) (emit-str 1 4 #x008)
    (emit-lit 1 #x403501BC) (emit-str 1 4 #x00C)
    (emit-lit 1 #x0804000D) (emit-str 1 4 #x010)
    (emit-lit 1 #x00001834) (emit-str 1 4 #x014)
    ;; Populate 4-word source block at #x08001100: [ROM0, ROM1, ChipID, #x94D0A001]
    (emit-lit 4 xdma-src)
    (emit-str 7 4 #x000)             ; #x945E0100
    (emit-str 8 4 #x004)             ; #x945E0104
    (emit-str 5 4 #x008)             ; #xC2FA9401 (matched with ARM11 CTRCARD Chip ID)
    (emit-lit 1 #x94D0A001) (emit-str 1 4 #x00C)
    ;; Read XDMA CR0/CR3 and launch PL330 channel 2 via DBGINST0/DBGINST1/DBGCMD
    (emit-lit 4 #x1000C000)          ; r4 = XDMA base
    (emit-ldr 1 4 #xE00) (emit-str 1 11 #x020) ; arm9-log[8]  = CR0 (#x00038171)
    (emit-ldr 1 4 #xE0C) (emit-str 1 11 #x024) ; arm9-log[9]  = CR3 (#x000000FF)
    (emit-mov 1 8)          (emit-str 1 4 #x020) ; INTEN = bit 3 (event 3)
    (emit-lit 1 #x02A00000) (emit-str 1 4 #xD08) ; DBGINST0 = DMAGO ch=2, op=#xA0
    (emit-lit 1 xdma-mc)    (emit-str 1 4 #xD0C) ; DBGINST1 = #x08001000
    (emit-mov 1 0)          (emit-str 1 4 #xD04) ; DBGCMD = 0 -> runs PL330 + IRQ9 #28
    (emit-ldr 1 4 #x024) (emit-str 1 11 #x028) ; arm9-log[10] = INT_EVENT_RIS (#x08)
    (emit-mov 1 8)          (emit-str 1 4 #x02C) ; INTCLR = #x08
    (emit-ldr 1 10 #x004) (emit-str 1 11 #x02C) ; arm9-log[11] = IRQ9_IF (#x10000000, bit 28)
    (emit-str 1 10 #x004)            ; W1C ack IRQ9 #28

    ;; 4) AES Hardware Keyslot Scrambler (#x10009000, 3DS slot #x2C) + live AES-128-ECB enc/dec
    (emit-lit 4 #x10009000)          ; r4 = AES base
    ;; KEYSEL=#x2C, KEYCNT=#xAC (flush FIFOs | 3DS scrambler | slot #x2C)
    (emit-lit 1 #x0000AC2C) (emit-str 1 4 #x010)
    ;; KeyX -> KEYXFIFO (#x104)
    (emit-lit 1 #x01234567) (emit-str 1 4 #x104)
    (emit-lit 1 #x89ABCDEF) (emit-str 1 4 #x104)
    (emit-lit 1 #xFEDCBA98) (emit-str 1 4 #x104)
    (emit-lit 1 #x76543210) (emit-str 1 4 #x104)
    ;; KeyY -> KEYYFIFO (#x108) -> triggers 3DS hardware scrambler into slot #x2C
    (emit-lit 1 #x94001122) (emit-str 1 4 #x108)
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
    (emit-ldr 1 10 #x004) (emit-str 1 11 #x030) ; arm9-log[12] = #x00008000 (bit 15)
    (emit-str 1 10 #x004)
    ;; Pop 4 ciphertext words -> FCRAM +0x20..+0x2C, keep CT0 in r6
    (emit-ldr 6 4 #x00C) (emit-str 6 9 #x020)
    (emit-ldr 1 4 #x00C) (emit-str 1 9 #x024)
    (emit-ldr 1 4 #x00C) (emit-str 1 9 #x028)
    (emit-ldr 1 4 #x00C) (emit-str 1 9 #x02C)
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
    (emit-str 8 11 #x034)            ; arm9-log[13] = 0 on exact ECB round-trip match

    ;; 5) Reply to ARM11 via PXI9->11 (#x9400ACE9, AES CT0, NTRCARD ROM0) + PXI_SYNC9 -> SPI #x50
    (emit-lit 1 #x9400ACE9) (emit-str 1 0 #x008) ; PXI_SEND9 word 0 = ack token
    (emit-str 6 0 #x008)             ; PXI_SEND9 word 1 = AES-128-ECB CT0 (#x2DA7E104)
    (emit-str 7 0 #x008)             ; PXI_SEND9 word 2 = NTRCARD ROM0 (#x945E0100)
    (emit-lit 1 #xA0009400) (emit-str 1 0 #x000) ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0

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
    (dotimes (i 900) (lle-step))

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

    ;; Verify ARM11 Core 0 log (L2C-310, CAM, IR loopback, CTRCARD, PXI reply, on-CPU diff == 0)
    (check-eq 11 (lle-read32 0 (+ arm11-log #x00)) #x410000C8)
    (check-eq 12 (lle-read32 0 (+ arm11-log #x04)) #x1C100100)
    (check-eq 13 (lle-read32 0 (+ arm11-log #x08)) #x00000001)
    (check-eq 14 (lle-read32 0 (+ arm11-log #x0C)) #x00000076)
    (check-eq 15 (lle-read32 0 (+ arm11-log #x10)) #x00000000)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x14)) #x89000022)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x18)) #x0000004E)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x1C)) #xCA009401)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x20)) #xCA009404)
    (check-eq 20 (lle-read32 0 (+ arm11-log #x24)) #x81000022)
    (check-eq 21 (lle-read32 0 (+ arm11-log #x28)) #x80000405)
    (check-eq 22 (lle-read32 0 (+ arm11-log #x2C)) #x0000006D)
    (check-eq 23 (lle-read32 0 (+ arm11-log #x30)) #x3C2B1A94)
    (check-eq 24 (lle-read32 0 (+ arm11-log #x34)) #x08000000)
    (check-eq 25 (lle-read32 0 (+ arm11-log #x38)) #xC2FA9401)
    (check-eq 26 (lle-read32 0 (+ arm11-log #x3C)) #x00000050)
    (check-eq 27 (lle-read32 0 (+ arm11-log #x40)) #x00000094)
    (check-eq 28 (lle-read32 0 (+ arm11-log #x44)) #x9400ACE9)
    (check-eq 29 (lle-read32 0 (+ arm11-log #x48)) #x2DA7E104)
    (check-eq 30 (lle-read32 0 (+ arm11-log #x4C)) #x945E0100)
    (check-eq 31 (lle-read32 0 (+ arm11-log #x50)) #x00000000)

    ;; Verify ARM946E-S log (PXI wake, NTRCARD, XDMA PL330, AES keyslot scrambler + ECB round-trip)
    (check-eq 32 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 33 (lle-read32 1 (+ arm9-log #x04)) #x00000094)
    (check-eq 34 (lle-read32 1 (+ arm9-log #x08)) #x9400CAFE)
    (check-eq 35 (lle-read32 1 (+ arm9-log #x0C)) fcram-buf)
    (check-eq 36 (lle-read32 1 (+ arm9-log #x10)) #xC2FA9401)
    (check-eq 37 (lle-read32 1 (+ arm9-log #x14)) #x00800000)
    (check-eq 38 (lle-read32 1 (+ arm9-log #x18)) #x945E0100)
    (check-eq 39 (lle-read32 1 (+ arm9-log #x1C)) #x945E0104)
    (check-eq 40 (lle-read32 1 (+ arm9-log #x20)) #x00038171)
    (check-eq 41 (lle-read32 1 (+ arm9-log #x24)) #x000000FF)
    (check-eq 42 (lle-read32 1 (+ arm9-log #x28)) #x00000008)
    (check-eq 43 (lle-read32 1 (+ arm9-log #x2C)) #x10000000)
    (check-eq 44 (lle-read32 1 (+ arm9-log #x30)) #x00008000)
    (check-eq 45 (lle-read32 1 (+ arm9-log #x34)) #x00000000)

    ;; Verify shared FCRAM XDMA output (+0x00..+0x0C) and AES-128-ECB ciphertext (+0x20..+0x2C)
    (check-eq 46 (lle-read32 0 (+ fcram-buf #x00)) #x945E0100)
    (check-eq 47 (lle-read32 0 (+ fcram-buf #x04)) #x945E0104)
    (check-eq 48 (lle-read32 0 (+ fcram-buf #x08)) #xC2FA9401)
    (check-eq 49 (lle-read32 0 (+ fcram-buf #x0C)) #x94D0A001)
    (check-eq 50 (lle-read32 0 (+ fcram-buf #x20)) #x2DA7E104)
    (check-eq 51 (lle-read32 0 (+ fcram-buf #x24)) #xED58D4C1)
    (check-eq 52 (lle-read32 0 (+ fcram-buf #x28)) #x47CF8582)
    (check-eq 53 (lle-read32 0 (+ fcram-buf #x2C)) #x00CE2D9E)

    ;; Verify L2C-310 enabled state, zero unexpected faults, and zero unmapped bus accesses
    (check-eq 54 (lle-read32 0 #x17E10100) 1)
    (check-eq 55 *lle-fault* 0)
    (check-eq 56 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-dualcpu-cart-xdma-l2c-keyslot-batch94)
  (if (= *fail* 0)
      (progn
        (say 0 "ctr_lle_live_dualcpu_cart_xdma_l2c_keyslot_batch94: PASS")
        0)
      (progn
        (say 0 "ctr_lle_live_dualcpu_cart_xdma_l2c_keyslot_batch94: FAIL (" (udec *fail*) " failures)")
        1)))

(main)
