;;;; live_dualcpu_periph_crypto_grand_milestone_batch105.lisp - 3DS (CTR) LLE Grand Milestone Batch 105:
;;;;   Unified Live Dual-CPU ARM11 Core 0 + ARM946E-S Full-Peripherals & Full-Crypto Integration
;;;;   via lle-step (combining Batches 101-104):
;;;;   - Live ARM11 Core 0 (#x1FF80000):
;;;;     1) PDC0/PDC1 (#x10400400/#x10400500) dual-screen FB config + live VBlank WFI wakeup
;;;;        (pdc-on-vblank -> GIC SPI #x2A/#x2B) & clean ack.
;;;;     2) I2C1 (#x10144000) MCU (#x4A) FW version (+ GIC SPI #x55), battery %/voltage, RTC seconds;
;;;;        HID_PAD (#x10146000) + HID_PADIRQ (SPI #x68) + GPIO (#x10147000);
;;;;        L2C-310 (#x17E10000) ID/config/inv/sync + EV_VAL0 overflow (SPI #x76);
;;;;        IR (#x1014B000) loopback 4B (SPI #x6D); NSPI1 (#x10142000) NVRAM RDID (SPI #x58) +
;;;;        CODEC TSC2117 reg 5 + NSPI2 (#x10143000) FIFO; CFG11 + PDN_LGR_SOCMODE (SPI #x59).
;;;;     3) Kicks ARM9 via PXI11->9 (#x10163000, token #x1050CAFE, FCRAM bases) + PXI_SYNC11 (IRQ9 #12),
;;;;        then executes concurrently with ARM9:
;;;;        - PICA200 GPU cmdlist List A -> List B P3D IRQ #x101 (SPI #x2F)
;;;;        - PSC0 8x8 RGBA8 VRAM fill (#x18020000, SPI #x2C)
;;;;        - PPF 8x8 RGBA8->RGB565 VRAM display transfer (#x18040000, SPI #x2E)
;;;;        - PL330 CDMA0 16B FCRAM copy (SPI #x40)
;;;;        - CAM (#x10205000) 4-word FIFO drain (SPI #x4E)
;;;;        - Y2R (#x10102000) 8x8 YUV420->RGBA8888 conversion (SPI #x4B)
;;;;        - CSND (#x10103400/#x10103800) dual-channel PCM16 playback + Cap0/Cap1 stereo capture
;;;;     4) Polls GICC_IAR for ARM9 PXI_SYNC9 (SPI #x50), pops summary digest (#x5AE4AD09) +
;;;;        ACK (#x1050ACE9), verifies all ARM9 & ARM11 outputs on-CPU (diff == 0), and parks cleanly.
;;;;   - Live ARM946E-S (#x00000100 in ITCM):
;;;;     Wakes from WFI on PXI_SYNC11 (IRQ9 #12), pops request token & FCRAM bases, and executes:
;;;;     1) Hardware RSA-128 (#x1000B000: M^65537 mod N, IRQ9 #22)
;;;;     2) Hardware SHA-224 (#x1000A000: 64B FCRAM message, IRQ9 #21)
;;;;     3) Hardware TIMER0 -> TIMER1 cascade overflow (#x10003000/#x10003004, IRQ9 #8/#9)
;;;;     4) TMIO0 (#x10006000) SD CMD2 + multi-block CMD18 512B sector read (IRQ9 #16) + eMMC CMD2
;;;;     5) CTRCARD (#x10164000) Chip ID + NTRCARD (#x10004000) Chip ID & ROM reads (IRQ9 #23)
;;;;     6) PL330 XDMA (#x1000C000) 4-word WRAM->FCRAM copy (event 3 -> IRQ9 #28)
;;;;     7) Hardware AES (#x10009000) keyslot #x2C 3DS scrambler ECB encrypt/decrypt (IRQ9 #15)
;;;;     8) OTP (#x10012000), PRNG (#x10011000), and CFG9 (#x10000000/#x10010000 + N3DS ext WRAM)
;;;;     9) Computes unified summary digest (#x5AE4AD09), sends digest + ACK (#x1050ACE9) over
;;;;        PXI9->11 + PXI_SYNC9 (sync byte #x95 -> ARM11 GIC SPI #x50), and parks cleanly.
;;;;   - Verifies clean final state: both CPUs parked, *lle-fault* == 0, *gpu-irq-latch* == 0,
;;;;     arm-irq-line == 0 on ARM11 Core 0 & ARM9, IRQ9_IF == 0, GICC_IAR == 1023, *lle-unmapped* == u0.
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

(defun pica-hdr (id mask extra group)
  (declare (type u32 id mask extra group))
  (logior (logand id #xFFFF)
          (ash (logand mask #xF) 16)
          (ash (logand extra #xFF) 20)
          (ash (logand group 1) 31)))

(defun pica-emit (base idx val hdr)
  (declare (type u32 base idx val hdr))
  (lle-phys-write32 0 (+ base (* idx 8)) val)
  (lle-phys-write32 0 (+ base (* idx 8) 4) hdr)
  (+ idx 1))

(defun pl330-emit (arm9-p addr byte)
  (declare (type u8 arm9-p byte) (type u32 addr))
  (lle-phys-write8 arm9-p addr byte)
  (wrap 32 (+ addr 1)))

(defun pl330-emit-mov (arm9-p addr rd imm)
  (declare (type u8 arm9-p rd) (type u32 addr imm))
  (let ((p addr))
    (declare (type u32 p))
    (setq p (pl330-emit arm9-p p #xBC))
    (setq p (pl330-emit arm9-p p rd))
    (setq p (pl330-emit arm9-p p (logand imm #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -8) #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -16) #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -24) #xFF)))
    p))

(defun sd-write-word (off val)
  (declare (type u32 off val))
  (tmio-sd-write-byte (+ off 0) (logand val #xFF))
  (tmio-sd-write-byte (+ off 1) (logand (ash val -8) #xFF))
  (tmio-sd-write-byte (+ off 2) (logand (ash val -16) #xFF))
  (tmio-sd-write-byte (+ off 3) (logand (ash val -24) #xFF))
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

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000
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

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7D00000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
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

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-dualcpu-periph-crypto-grand-milestone-batch105 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram        #x2000A000)
        (fcram-sd     #x2000A400)
        (pica-lista   #x2000B000)
        (pica-listb   #x2000B200)
        (cdma-src     #x2000B400)
        (cdma-dst     #x2000B420)
        (cdma-prog    #x2000B500)
        (y2r-y-buf    #x2000B600)
        (y2r-u-buf    #x2000B640)
        (y2r-v-buf    #x2000B650)
        (y2r-rgb-buf  #x2000B700)
        (csnd-ch0-src #x2000B900)
        (csnd-ch1-src #x2000B910)
        (csnd-cap0    #x2000B920)
        (csnd-cap1    #x2000B930)
        (rom-stage    #x20010000)
        (psc0-vram    #x18020000)
        (ppf-vram     #x18040000)
        (xdma-mc      #x08001000)
        (xdma-src     #x08001100)
        (a9-log       #x08002000)
        (a11-log      #x1FF82000)
        (pica-n       0)
        (a11-park     0)
        (a9-park      0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram fcram-sd pica-lista pica-listb cdma-src cdma-dst cdma-prog
                   y2r-y-buf y2r-u-buf y2r-v-buf y2r-rgb-buf
                   csnd-ch0-src csnd-ch1-src csnd-cap0 csnd-cap1
                   rom-stage psc0-vram ppf-vram xdma-mc xdma-src a9-log a11-log
                   pica-n a11-park a9-park))

    ;; Enable MPCore GIC SPIs on ARM11 Core 0:
    ;;   #x2A (PDC0), #x2B (PDC1), #x2C (PSC0), #x2E (PPF), #x2F (PICA200 P3D),
    ;;   #x40 (CDMA0), #x4B (Y2R), #x4E (CAM), #x50 (PXI_SYNC9), #x55 (I2C1/MCU),
    ;;   #x58 (NSPI1), #x59 (PDN_LGR_SOCMODE), #x68 (HID_PADIRQ), #x6D (IR), #x76 (L2C-310)
    (gic-enable-core-id #x2A 0)
    (gic-enable-core-id #x2B 0)
    (gic-enable-core-id #x2C 0)
    (gic-enable-core-id #x2E 0)
    (gic-enable-core-id #x2F 0)
    (gic-enable-core-id #x40 0)
    (gic-enable-core-id #x4B 0)
    (gic-enable-core-id #x4E 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x55 0)
    (gic-enable-core-id #x58 0)
    (gic-enable-core-id #x59 0)
    (gic-enable-core-id #x68 0)
    (gic-enable-core-id #x6D 0)
    (gic-enable-core-id #x76 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable:
    ;;   #8 (TIMER0), #9 (TIMER1), #12 (PXI_SYNC11), #15 (AES), #16 (TMIO0),
    ;;   #21 (SHA), #22 (RSA), #23 (NTRCARD), #28 (XDMA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000
                 (logior (ash 1 8) (ash 1 9) (ash 1 12) (ash 1 15) (ash 1 16)
                         (ash 1 21) (ash 1 22) (ash 1 23) (ash 1 28)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero FCRAM staging, VRAM windows, and CPU logs
    (lle-zero-range fcram #x2000)
    (dotimes (i 96)
      (lle-phys-write32 0 (+ psc0-vram (* i 4)) 0)
      (lle-phys-write32 0 (+ ppf-vram (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ a11-log (* i 4)) 0)
      (lle-phys-write32 1 (+ a9-log (* i 4)) 0))

    ;; Stage 64-byte SHA-224 message in shared FCRAM (#x2000A000..#x2000A03F):
    ;; "CTR-LLE-BATCH101-ARM9-RSA-SHA224-AESECB-ARM11-PICA-PPF-CDMA-0101"
    (lle-phys-write32 0 (+ fcram #x00) #x2D525443)
    (lle-phys-write32 0 (+ fcram #x04) #x2D454C4C)
    (lle-phys-write32 0 (+ fcram #x08) #x43544142)
    (lle-phys-write32 0 (+ fcram #x0C) #x31303148)
    (lle-phys-write32 0 (+ fcram #x10) #x4D52412D)
    (lle-phys-write32 0 (+ fcram #x14) #x53522D39)
    (lle-phys-write32 0 (+ fcram #x18) #x48532D41)
    (lle-phys-write32 0 (+ fcram #x1C) #x34323241)
    (lle-phys-write32 0 (+ fcram #x20) #x5345412D)
    (lle-phys-write32 0 (+ fcram #x24) #x2D424345)
    (lle-phys-write32 0 (+ fcram #x28) #x314D5241)
    (lle-phys-write32 0 (+ fcram #x2C) #x49502D31)
    (lle-phys-write32 0 (+ fcram #x30) #x502D4143)
    (lle-phys-write32 0 (+ fcram #x34) #x432D4650)
    (lle-phys-write32 0 (+ fcram #x38) #x2D414D44)
    (lle-phys-write32 0 (+ fcram #x3C) #x31303130)

    ;; Stage PICA200 Command List A (viewport, scissor, color/depth FB, jump to List B) + List B (P3D IRQ #x101)
    (setq pica-n 0)
    (setq pica-n (pica-emit pica-lista pica-n #x0032F000 (pica-hdr #x041 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x0033C800 (pica-hdr #x043 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x068 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x003F0000 (pica-hdr #x04D #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x04E #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000003 (pica-hdr #x065 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x066 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x018F00EF (pica-hdr #x067 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000002 (pica-hdr #x116 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000002 (pica-hdr #x117 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash #x18100000 -3) (pica-hdr #x11C #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash #x18000000 -3) (pica-hdr #x11D #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x018F00EF (pica-hdr #x11E #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n 2 (pica-hdr #x239 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash pica-listb -3) (pica-hdr #x23B #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n 1 (pica-hdr #x23D #xF 0 0)))
    (pica-emit pica-listb 0 #x00000101 (pica-hdr #x020 #xF 0 0))
    (pica-emit pica-listb 1 #x00000101 (pica-hdr #x010 #xF 0 0))

    ;; Stage CDMA0 source payload & PL330 microcode (16 bytes #x2000B400 -> #x2000B420 + DMASEV 0)
    (lle-phys-write32 0 (+ cdma-src #x00) #x101C0001)
    (lle-phys-write32 0 (+ cdma-src #x04) #x101C0002)
    (lle-phys-write32 0 (+ cdma-src #x08) #x101C0003)
    (lle-phys-write32 0 (+ cdma-src #x0C) #x101C0004)
    (let ((p cdma-prog))
      (declare (type u32 p))
      (setq p (pl330-emit-mov 0 p 0 cdma-src))
      (setq p (pl330-emit-mov 0 p 2 cdma-dst))
      (setq p (pl330-emit-mov 0 p 1 #x000D4035))
      (setq p (pl330-emit 0 p #x04))
      (setq p (pl330-emit 0 p #x08))
      (setq p (pl330-emit 0 p #x34))
      (setq p (pl330-emit 0 p #x00))
      (setq p (pl330-emit 0 p #x00)))

    ;; Seed 8x8 YUV420 planes for Y2R (#x2000B600..#x2000B65F)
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
    (lle-phys-write8 0 (+ y2r-y-buf 63) 240)
    (lle-phys-write8 0 (+ y2r-u-buf 15) 240)
    (lle-phys-write8 0 (+ y2r-v-buf 15) 240)

    ;; Seed CSND Ch0 & Ch1 PCM16 sample buffers
    (lle-phys-write32 0 (+ csnd-ch0-src #x00) #x20001000)
    (lle-phys-write32 0 (+ csnd-ch0-src #x04) #x6000F800)
    (lle-phys-write32 0 (+ csnd-ch1-src #x00) #xF0000800)
    (lle-phys-write32 0 (+ csnd-ch1-src #x04) #x5000FC00)

    ;; Seed TMIO0 SD card image sector 2 (LBA 2, #x400..#x5FF, 512 bytes = 128 words, XOR = #x992520F1)
    (tmio-sd-clear)
    (sd-write-word #x400 #x53443133)
    (dotimes (i 126)
      (let ((idx (+ i 1)))
        (declare (type u32 idx))
        (sd-write-word (+ #x400 (* idx 4)) (+ #x10300000 (* idx #x00010003)))))
    (sd-write-word #x5FC #xCAFE103F)
    (tmio-sd-set-inserted 1)

    ;; Seed 1024-byte Gamecard ROM and insert CTR/NTR card
    (dotimes (i 256)
      (lle-write32 0 (+ rom-stage (* i 4)) 0))
    (lle-write32 0 (+ rom-stage #x000) #x104CA001)
    (lle-write32 0 (+ rom-stage #x004) #x104CA002)
    (lle-write32 0 (+ rom-stage #x200) #x104E0100)
    (lle-write32 0 (+ rom-stage #x204) #x104E0104)
    (card-load-rom rom-stage #x400 1)
    (card-set-chip-id #xC2FA1041)

    ;; Seed OTP, MCU RTC, HID buttons, GPIO bank 1 input, and CAM FIFO (4 words)
    (mem-write 32 (+ +otp+ #x00) #x4F545033 :le)
    (mem-write 32 (+ +otp+ #x04) #x334453A3 :le)
    (rtc-set-epoch *rtc* (+ (* 12 3600) (* 34 60) 45))
    (hid-set-buttons #x0405)
    (gpio-set-input 1 0 1)
    (cam-push-word #xCA104001)
    (cam-push-word #xCA104002)
    (cam-push-word #xCA104003)
    (cam-push-word #xCA104004)

    ;; ==================================================================================
    ;; Assemble Live ARM11 Core 0 Program (#x1FF80000, literal pool #x1FF80C00)
    ;; ==================================================================================
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80C00)

    (emit-lit 10 #x17E00100)          ; r10 = GICC base
    (emit-lit 11 a11-log)            ; r11 = ARM11 log base (#x1FF82000)

    ;; 1) PDC0 (#x10400400) & PDC1 (#x10400500) dual-screen FB config + live VBlank WFI (SPI #x2A/#x2B)
    (emit-lit 4 #x10400400)
    (emit-lit 1 #x019000F0) (emit-str 1 4 #x05C) ; PDC0_FB_SIZE 400x240
    (emit-lit 1 #x18000000) (emit-str 1 4 #x068) ; PDC0_FB_A0
    (emit-lit 1 #x18100000) (emit-str 1 4 #x06C) ; PDC0_FB_A1
    (emit-mov 1 #x01)       (emit-str 1 4 #x070) ; PDC0_FB_FMT = RGB888
    (emit-lit 1 #x000002D0) (emit-str 1 4 #x090) ; PDC0_FB_STEP = 720
    (emit-mov 1 #x01)       (emit-str 1 4 #x078) ; PDC0_SEL = 1 (A1)
    (emit-lit 1 #x00000500) (emit-str 1 4 #x074) ; PDC0_INT unmask VBlank
    (emit-lit 1 #x014000F0) (emit-str 1 4 #x15C) ; PDC1_FB_SIZE 320x240
    (emit-lit 1 #x18200000) (emit-str 1 4 #x168) ; PDC1_FB_A0
    (emit-mov 1 #x02)       (emit-str 1 4 #x170) ; PDC1_FB_FMT = RGB565
    (emit-lit 1 #x000001E0) (emit-str 1 4 #x190) ; PDC1_FB_STEP = 480
    (emit-lit 1 #x00000500) (emit-str 1 4 #x174) ; PDC1_INT unmask VBlank
    (emit-ldr 1 4 #x06C)    (emit-str 1 11 #x000) ; a11-log[0x00] = #x18100000
    (emit-ldr 1 4 #x168)    (emit-str 1 11 #x004) ; a11-log[0x04] = #x18200000
    (emit-wfi)
    ;; Ack PDC0 VBlank SPI #x2A and PDC1 VBlank SPI #x2B
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #x008) ; a11-log[0x08] = #x2A
    (emit-ldr 1 4 #x078)    (emit-str 1 11 #x00C) ; a11-log[0x0C] = #x00020011
    (emit-lit 1 #x00020001) (emit-str 1 4 #x078)
    (emit-str 3 10 #x010)
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #x010) ; a11-log[0x10] = #x2B
    (emit-ldr 1 4 #x178)    (emit-str 1 11 #x014) ; a11-log[0x14] = #x00020000
    (emit-lit 1 #x00020000) (emit-str 1 4 #x178)
    (emit-str 3 10 #x010)

    ;; 2) I2C1 (#x10144000) MCU (#x4A): FW version (+ SPI #x55), battery %/voltage, RTC seconds
    (emit-lit 4 #x10144000)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008000) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0)       (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    (emit-str 1 11 #x01C) ; a11-log[0x1C] = FW major (#x01)
    (emit-mov 1 #xE1)       (emit-strb 1 4 #x01)  ; raises SPI #x55
    (emit-ldrb 2 4 #x00)                          ; FW minor (#x00)
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #x018) ; a11-log[0x18] = #x55
    (emit-str 3 10 #x010)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000800B) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0)       (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    (emit-str 1 11 #x020) ; a11-log[0x20] = battery % (#x50)
    (emit-mov 1 #xB0)       (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)
    (emit-mov 1 #xA1)       (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    (emit-str 1 11 #x024) ; a11-log[0x24] = battery voltage (#x26)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008030) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xA1)       (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    (emit-str 1 11 #x028) ; a11-log[0x28] = RTC seconds (#x45)

    ;; 3) HID_PAD (#x10146000) + HID_PADIRQ (SPI #x68) + GPIO (#x10147000)
    (emit-lit 4 #x10146000)
    (emit-ldrh 1 4 #x00)    (emit-str 1 11 #x02C) ; a11-log[0x2C] = #x0BFA
    (emit-lit 1 #x0000C405) (emit-strh 1 4 #x02)  ; raises SPI #x68
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #x030) ; a11-log[0x30] = #x68
    (emit-mov 1 0)          (emit-strh 1 4 #x02)
    (emit-str 3 10 #x010)
    (emit-lit 4 #x10147000)
    (emit-ldrh 1 4 #x10)    (emit-str 1 11 #x034) ; a11-log[0x34] = GPIO bank 1 (#x0001)
    (emit-lit 1 #xA355103C) (emit-str 1 4 #x20)
    (emit-ldr 2 4 #x20)     (emit-str 2 11 #x038) ; a11-log[0x38] = GPIO bank 2 (#xA355103C)

    ;; 4) L2C-310 (#x17E10000): ID/config/inv/sync + EV_VAL0 overflow (SPI #x76)
    (emit-lit 4 #x17E10000)
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #x03C) ; a11-log[0x3C] = #x410000C8
    (emit-lit 1 #x00020000) (emit-str 1 4 #x104)
    (emit-mov 1 1)          (emit-str 1 4 #x100)
    (emit-ldr 1 4 #x100)    (emit-str 1 11 #x040) ; a11-log[0x40] = 1
    (emit-lit 1 #x0000FFFF) (emit-str 1 4 #x77C)
    (emit-ldr 1 4 #x77C)
    (emit-mov 2 0)          (emit-str 2 4 #x730)
    (emit-ldr 2 4 #x730)
    (emit-orr 1 1 2)        (emit-str 1 11 #x044) ; a11-log[0x44] = 0
    (emit-mov 1 1)          (emit-str 1 4 #x214)
    (emit-mov 1 5)          (emit-str 1 4 #x208)
    (emit-mov 1 1)          (emit-str 1 4 #x200)
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 4 #x210)  ; raises SPI #x76
    (emit-ldr 2 10 #x00C)   (emit-str 2 11 #x048) ; a11-log[0x48] = #x76
    (emit-mov 1 1)          (emit-str 1 4 #x220)
    (emit-str 2 10 #x010)

    ;; 5) IR (#x1014B000) loopback 4 bytes -> SPI #x6D
    (emit-lit 4 #x1014B000)
    (emit-mov 1 #x73)       (emit-str 1 4 #x00C)
    (emit-lit 1 #x00000103) (emit-str 1 4 #x000)
    (emit-mov 1 #x04)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x10)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x4A)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x5B)       (emit-strb 1 4 #x008)
    (emit-ldr 1 4 #x004)    (emit-str 1 11 #x04C) ; a11-log[0x4C] = #x80000405
    (emit-ldr 2 10 #x00C)   (emit-str 2 11 #x050) ; a11-log[0x50] = #x6D
    (emit-ldrb 5 4 #x008)
    (emit-ldrb 6 4 #x008)   (emit-orr-lsl 5 5 6 8)
    (emit-ldrb 6 4 #x008)   (emit-orr-lsl 5 5 6 16)
    (emit-ldrb 6 4 #x008)   (emit-orr-lsl 5 5 6 24)
    (emit-str 2 10 #x010)
    (emit-mov 1 0)          (emit-str 1 4 #x000)
    (emit-str 5 11 #x054)                         ; a11-log[0x54] = #x5B4A1004

    ;; 6) NSPI1 (#x10142000) NVRAM RDID (SPI #x58) + CODEC reg 5 + NSPI2 (#x10143000)
    (emit-lit 4 #x10142000)
    (emit-lit 1 #x0000A040) (emit-str 1 4 #x000)  ; raises SPI #x58
    (emit-ldr 2 10 #x00C)   (emit-str 2 11 #x058) ; a11-log[0x58] = #x58
    (emit-mov 1 1)          (emit-str 1 4 #x01C)
    (emit-str 2 10 #x010)
    (emit-mov 1 #x9F)       (emit-strb 1 4 #x00C)
    (emit-mov 1 1)          (emit-str 1 4 #x004)
    (emit-ldr 1 4 #x00C)    (emit-str 1 11 #x05C) ; a11-log[0x5C] = #x00124020
    (emit-mov 1 #x0F)       (emit-str 1 4 #x018)
    (emit-mov 1 2)          (emit-str 1 4 #x008)
    (emit-lit 1 #x0000A000) (emit-str 1 4 #x000)
    (emit-lit 1 #x0000B40A) (emit-strh 1 4 #x00C)
    (emit-mov 1 1)          (emit-str 1 4 #x004)
    (emit-mov 1 1)          (emit-str 1 4 #x008)
    (emit-lit 1 #x00008000) (emit-str 1 4 #x000)
    (emit-mov 1 #x0B)       (emit-strb 1 4 #x00C)
    (emit-mov 1 1)          (emit-str 1 4 #x004)
    (emit-ldr 1 4 #x00C)    (emit-str 1 11 #x060) ; a11-log[0x60] = #x000000B4
    (emit-mov 1 #x0F)       (emit-str 1 4 #x01C)
    (emit-lit 4 #x10143000)
    (emit-lit 1 #x1042AA55) (emit-str 1 4 #x00C)
    (emit-ldr 1 4 #x00C)    (emit-str 1 11 #x064) ; a11-log[0x64] = #x1042AA55

    ;; 7) CFG11 (#x10140FFC) + PDN_LGR_SOCMODE (#x10141300 -> SPI #x59)
    (emit-lit 4 #x10140FFC)
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #x068) ; a11-log[0x68] = #x00000007
    (emit-lit 4 #x10141200)
    (emit-mov 1 #x07)       (emit-str 1 4 #x000)
    (emit-mov 1 #x03)       (emit-str 1 4 #x020)
    (emit-mov 1 #x01)       (emit-str 1 4 #x024)
    (emit-mov 1 #x05)       (emit-str 1 4 #x100)  ; raises SPI #x59
    (emit-ldr 2 10 #x00C)   (emit-str 2 11 #x06C) ; a11-log[0x6C] = #x59
    (emit-ldr 1 4 #x100)    (emit-str 1 11 #x070) ; a11-log[0x70] = 5
    (emit-str 2 10 #x010)

    ;; 8) Kick ARM9 via PXI11->9 (#x10163000) so ARM9 runs concurrently while ARM11 finishes
    ;;    its remaining peripherals (all SPIs < #x50: #x2F, #x2C, #x2E, #x40, #x4E, #x4B)
    (emit-lit 4 #x10163000)
    (emit-lit 1 #x00008000) (emit-str 1 4 #x004)  ; PXI_CNT11 FIFO_EN
    (emit-lit 1 #x1050CAFE) (emit-str 1 4 #x008)  ; PXI_SEND11 word 0 = token
    (emit-lit 1 fcram)      (emit-str 1 4 #x008)  ; PXI_SEND11 word 1 = fcram
    (emit-lit 1 fcram-sd)   (emit-str 1 4 #x008)  ; PXI_SEND11 word 2 = fcram-sd
    (emit-lit 1 #xA000A500) (emit-str 1 4 #x000)  ; PXI_SYNC11 -> ARM9 IRQ9 #12, sync #xA5

    ;; 9) Live PICA200 GPU Command List (#x104018E0..#x104018F0 -> SPI #x2F)
    (emit-lit 4 #x10401800)
    (emit-mov 1 pica-n)              (emit-str 1 4 #xE0)
    (emit-lit 1 (ash pica-lista -3)) (emit-str 1 4 #xE8)
    (emit-mov 1 1)                   (emit-str 1 4 #xF0) ; raises SPI #x2F
    (emit-ldr 3 10 #x00C)            (emit-str 3 11 #x074) ; a11-log[0x74] = #x2F
    (emit-lit 4 #x10401000)
    (emit-mov 1 1)                   (emit-str 1 4 #x44)
    (emit-str 3 10 #x010)
    (emit-ldr 1 4 (* #x041 4))       (emit-str 1 11 #x078) ; a11-log[0x78] = #x0032F000
    (emit-ldr 1 4 (* #x020 4))       (emit-str 1 11 #x07C) ; a11-log[0x7C] = #x00000101

    ;; 10) Live PSC0 VRAM Fill (#x10400010..#x1040001C: 8x8 RGBA8 #x48B4C8FF -> SPI #x2C)
    (emit-lit 4 #x10400000)
    (emit-lit 1 (ash psc0-vram -3))        (emit-str 1 4 #x10)
    (emit-lit 1 (ash (+ psc0-vram 256) -3)) (emit-str 1 4 #x14)
    (emit-lit 1 #x48B4C8FF)                (emit-str 1 4 #x18)
    (emit-lit 1 #x00000201)                (emit-str 1 4 #x1C) ; raises SPI #x2C
    (emit-ldr 3 10 #x00C)                  (emit-str 3 11 #x080) ; a11-log[0x80] = #x2C
    (emit-mov 1 0)                         (emit-str 1 4 #x1C)
    (emit-str 3 10 #x010)
    (emit-lit 5 psc0-vram)
    (emit-ldr 1 5 #x00)                    (emit-str 1 11 #x084) ; a11-log[0x84] = #x48B4C8FF

    ;; 11) Live PPF VRAM Display Transfer (#x10400C00..#x10400C18: RGBA8->RGB565 -> SPI #x2E)
    (emit-lit 4 #x10400C00)
    (emit-lit 1 (ash psc0-vram -3)) (emit-str 1 4 #x00)
    (emit-lit 1 (ash ppf-vram -3))  (emit-str 1 4 #x04)
    (emit-lit 1 #x00080008)         (emit-str 1 4 #x08) (emit-str 1 4 #x0C)
    (emit-lit 1 #x00002022)         (emit-str 1 4 #x10)
    (emit-mov 1 1)                  (emit-str 1 4 #x18) ; raises SPI #x2E
    (emit-ldr 3 10 #x00C)           (emit-str 3 11 #x088) ; a11-log[0x88] = #x2E
    (emit-mov 1 0)                  (emit-str 1 4 #x18)
    (emit-str 3 10 #x010)
    (emit-lit 5 ppf-vram)
    (emit-ldr 1 5 #x00)             (emit-str 1 11 #x08C) ; a11-log[0x8C] = #x4DB94DB9
    (emit-ldr 1 5 #x80)             (emit-str 1 11 #x090) ; a11-log[0x90] = 0

    ;; 12) Live PL330 CDMA0 Copy (#x10200000: 16B FCRAM -> SPI #x40)
    (emit-lit 4 #x10200000)
    (emit-mov 1 1)          (emit-str 1 4 #x020)
    (emit-lit 1 #x00A00000) (emit-str 1 4 #xD08)
    (emit-lit 1 cdma-prog)  (emit-str 1 4 #xD0C)
    (emit-mov 1 0)          (emit-str 1 4 #xD04)  ; raises SPI #x40
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #x094) ; a11-log[0x94] = #x40
    (emit-mov 1 1)          (emit-str 1 4 #x02C)
    (emit-str 3 10 #x010)
    (emit-lit 5 cdma-dst)
    (emit-ldr 1 5 #x00)     (emit-str 1 11 #x098) ; a11-log[0x98] = #x101C0001
    (emit-ldr 1 5 #x0C)     (emit-str 1 11 #x09C) ; a11-log[0x9C] = #x101C0004

    ;; 13) Live CAM (#x10205000): trim + enable -> SPI #x4E, drain 4 pixel words
    (emit-lit 4 #x10205000)
    (emit-lit 1 #x00100020) (emit-str 1 4 #x010)
    (emit-lit 1 #x00EF013F) (emit-str 1 4 #x014)
    (emit-lit 1 #x81000002) (emit-str 1 4 #x000)  ; raises SPI #x4E
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #x0A0) ; a11-log[0xA0] = #x89000022
    (emit-ldr 2 10 #x00C)   (emit-str 2 11 #x0A4) ; a11-log[0xA4] = #x4E
    (emit-ldr 5 4 #x004)
    (emit-ldr 6 4 #x004)
    (emit-ldr 7 4 #x004)
    (emit-ldr 8 4 #x004)
    (emit-str 2 10 #x010)
    (emit-str 5 11 #x0A8)                         ; a11-log[0xA8] = #xCA104001
    (emit-str 8 11 #x0AC)                         ; a11-log[0xAC] = #xCA104004
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #x0B0) ; a11-log[0xB0] = #x81000022

    ;; 14) Live Y2R (#x10102000) 8x8 YUV420 -> RGBA8888 conversion -> SPI #x4B
    (emit-lit 4 #x10102000)
    (emit-lit 1 #x10000000) (emit-str 1 4 #x000)
    (emit-lit 1 #x00080008) (emit-str 1 4 #x004)
    (emit-mov 1 #xFF)       (emit-str 1 4 #x008)
    (emit-lit 1 #x00000100) (emit-str 1 4 #x010)
    (emit-lit 1 #x00000166) (emit-str 1 4 #x014)
    (emit-lit 1 #x000000B6) (emit-str 1 4 #x018)
    (emit-lit 1 #x00000058) (emit-str 1 4 #x01C)
    (emit-lit 1 #x000001C5) (emit-str 1 4 #x020)
    (emit-lit 1 #x0000E998) (emit-str 1 4 #x024)
    (emit-lit 1 #x000010E0) (emit-str 1 4 #x028)
    (emit-lit 1 #x0000E3A8) (emit-str 1 4 #x02C)
    (emit-lit 5 y2r-y-buf)
    (emit-lit 6 y2r-u-buf)
    (emit-lit 7 y2r-v-buf)
    (emit-mov 3 0)
    (let ((push-loop *emit-pc*))
      (declare (type u32 push-loop))
      (emit-ldrb-reg 0 5 3)
      (emit-str 0 4 #x030)
      (emit-mov-lsr 1 3 4)
      (emit-and-imm 2 3 6)
      (emit-mov-lsr 2 2 1)
      (emit-orr-lsl 1 2 1 2)
      (emit-ldrb-reg 0 6 1)
      (emit-str 0 4 #x034)
      (emit-ldrb-reg 0 7 1)
      (emit-str 0 4 #x038)
      (emit-add-imm 3 3 1)
      (emit-cmp-imm 3 64)
      (emit-bne push-loop))
    (emit-lit 1 #xA0000000) (emit-str 1 4 #x000)  ; raises SPI #x4B
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #x0B4) ; a11-log[0xB4] = #x4B
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #x0B8) ; a11-log[0xB8] = #x60000000
    (emit-lit 1 #x20000000) (emit-str 1 4 #x000)
    (emit-str 3 10 #x010)
    (emit-lit 8 y2r-rgb-buf)
    (emit-mov 3 0)
    (let ((pop-loop *emit-pc*))
      (declare (type u32 pop-loop))
      (emit-ldr 0 4 #x040)
      (emit-str-post 0 8 4)
      (emit-add-imm 3 3 1)
      (emit-cmp-imm 3 64)
      (emit-bne pop-loop))

    ;; 15) Live CSND (#x10103400/#x10103800) Dual-Channel PCM16 Playback + Cap0/Cap1 Capture
    (emit-lit 4 #x10103400)
    (emit-lit 1 #x40008000)   (emit-str 1 4 #x004)
    (emit-lit 1 csnd-ch0-src) (emit-str 1 4 #x008)
    (emit-mov 1 #x08)         (emit-str 1 4 #x00C)
    (emit-lit 1 #x80001800)   (emit-str 1 4 #x000)
    (emit-lit 1 #x80004000)   (emit-str 1 4 #x014)
    (emit-lit 1 csnd-ch1-src) (emit-str 1 4 #x018)
    (emit-mov 1 #x08)         (emit-str 1 4 #x01C)
    (emit-lit 1 #x80001800)   (emit-str 1 4 #x010)
    (emit-ldr 1 4 #x000)      (emit-str 1 11 #x0BC) ; a11-log[0xBC] = #x80001800
    (emit-ldr 1 4 #x010)      (emit-str 1 11 #x0C0) ; a11-log[0xC0] = #x80001800
    (emit-lit 5 #x10103800)
    (emit-lit 1 csnd-cap0)    (emit-str 1 5 #x004)
    (emit-mov 1 #x08)         (emit-str 1 5 #x008)
    (emit-lit 1 #x80000000)   (emit-str 1 5 #x000)
    (emit-lit 1 csnd-cap1)    (emit-str 1 5 #x014)
    (emit-mov 1 #x08)         (emit-str 1 5 #x018)
    (emit-lit 1 #x80000000)   (emit-str 1 5 #x010)
    (emit-lit 1 #x00001800)
    (emit-str 1 4 #x000)
    (emit-str 1 4 #x010)
    (emit-ldr 1 4 #x000)      (emit-str 1 11 #x0C4) ; a11-log[0xC4] = #x00001800

    ;; 16) Poll GICC_IAR for ARM9 PXI_SYNC9 completion (SPI #x50)
    (emit-lit 2 #x000003FF)
    (let ((pxi-poll *emit-pc*))
      (declare (type u32 pxi-poll))
      (emit-ldr 3 10 #x00C)
      (emit-cmp-reg 3 2)
      (emit-beq pxi-poll))
    (emit-str 3 11 #x0C8)            ; a11-log[0xC8] = #x50
    (emit-lit 4 #x10163000)
    (emit-ldrb 1 4 #x000)            ; PXI_SYNC11 byte 0 = #x95
    (emit-str 1 11 #x0CC)            ; a11-log[0xCC] = #x95
    (emit-ldr 6 4 #x00C)             ; PXI_RECV11 word 0 = ARM9 summary digest (#x5AE4AD09)
    (emit-str 6 11 #x0D0)            ; a11-log[0xD0] = #x5AE4AD09
    (emit-ldr 7 4 #x00C)             ; PXI_RECV11 word 1 = ARM9 ACK (#x1050ACE9)
    (emit-str 7 11 #x0D4)            ; a11-log[0xD4] = #x1050ACE9
    (emit-str 3 10 #x010)            ; GICC_EOIR (#x50)

    ;; 17) Live ARM11 on-CPU XOR verification across ARM9 + ARM11 outputs (r8 -> must be 0)
    (emit-mov 8 0)
    (emit-lit 2 #x5AE4AD09) (emit-eor 1 6 2) (emit-orr 8 8 1) ; PXI summary digest
    (emit-lit 2 #x1050ACE9) (emit-eor 1 7 2) (emit-orr 8 8 1) ; PXI ACK
    (emit-lit 5 fcram)
    (emit-ldr 1 5 #xA0) (emit-lit 2 #xB8CD841D) (emit-eor 1 1 2) (emit-orr 8 8 1) ; RSA C0
    (emit-ldr 1 5 #x80) (emit-lit 2 #xAAA63E5B) (emit-eor 1 1 2) (emit-orr 8 8 1) ; SHA-224 H0
    (emit-ldr 1 5 #x50) (emit-lit 2 #x2463D295) (emit-eor 1 1 2) (emit-orr 8 8 1) ; AES #x2C CT0
    (emit-ldr 1 5 #x60) (emit-lit 2 #x0000FFFC) (emit-eor 1 1 2) (emit-orr 8 8 1) ; TIMER0
    (emit-ldr 1 5 #x64) (emit-lit 2 #x0000FFFF) (emit-eor 1 1 2) (emit-orr 8 8 1) ; TIMER1
    (emit-ldr 1 5 #xC8) (emit-lit 2 #x992520F1) (emit-eor 1 1 2) (emit-orr 8 8 1) ; SD XOR digest
    (emit-ldr 1 5 #xCC) (emit-orr 8 8 1)                                          ; SD hdr/ftr diff==0
    (emit-ldr 1 5 #x48) (emit-lit 2 #xC2FA1041) (emit-eor 1 1 2) (emit-orr 8 8 1) ; XDMA Chip ID
    (emit-ldr 1 5 #x74) (emit-lit 2 #x9E3D1041) (emit-eor 1 1 2) (emit-orr 8 8 1) ; N3DS ext WRAM
    (emit-lit 5 y2r-rgb-buf)
    (emit-ldr 1 5 #x000) (emit-lit 2 #x960000FF) (emit-eor 1 1 2) (emit-orr 8 8 1) ; Y2R px[0]
    (emit-ldr 1 5 #x0FC) (emit-lit 2 #xFF7AFFFF) (emit-eor 1 1 2) (emit-orr 8 8 1) ; Y2R px[63]
    (emit-lit 5 csnd-cap0)
    (emit-ldr 1 5 #x000) (emit-lit 2 #x18001400) (emit-eor 1 1 2) (emit-orr 8 8 1) ; CSND Cap0 w0
    (emit-ldr 1 5 #x014) (emit-lit 2 #x7FFFF800) (emit-eor 1 1 2) (emit-orr 8 8 1) ; CSND Cap1 w1
    (emit-ldr 1 11 #x08C) (emit-lit 2 #x4DB94DB9) (emit-eor 1 1 2) (emit-orr 8 8 1) ; PPF RGB565
    (emit-ldr 1 11 #x054) (emit-lit 2 #x5B4A1004) (emit-eor 1 1 2) (emit-orr 8 8 1) ; IR loopback
    (emit-str 8 11 #x0D8)            ; a11-log[0xD8] = 0 on exact match

    (setq a11-park *emit-pc*)
    (emit-park)

    ;; ==================================================================================
    ;; Assemble Live ARM946E-S Program (#x00000100 in ITCM, literal pool #x00000C00)
    ;; ==================================================================================
    (setq *emit-arm9* 1 *emit-pc* #x00000100 *emit-lit* #x00000C00)

    (emit-lit 0  #x10008000)         ; r0  = PXI9 base
    (emit-lit 10 #x10001000)         ; r10 = IRQ9 base
    (emit-lit 11 a9-log)             ; r11 = ARM9 log base (#x08002000)

    ;; 1) Ack PXI_SYNC11 wakeup (IRQ9 #12), pop token + FCRAM bases
    (emit-ldr 3 10 #x004)   (emit-str 3 11 #x000) ; a9-log[0x00] = #x00001000
    (emit-str 3 10 #x004)                         ; W1C ack IRQ9 #12
    (emit-ldrb 2 0 #x000)   (emit-str 2 11 #x004) ; a9-log[0x04] = #xA5
    (emit-ldr 1 0 #x00C)    (emit-str 1 11 #x008) ; a9-log[0x08] = #x1050CAFE
    (emit-ldr 9 0 #x00C)    (emit-str 9 11 #x00C) ; r9 = fcram (#x2000A000)
    (emit-ldr 6 0 #x00C)    (emit-str 6 11 #x010) ; r6 = fcram-sd (#x2000A400)

    ;; 2) Hardware RSA-128 (#x1000B000: M^65537 mod N, IRQ9 #22) -> fcram +0xA0..+0xAC
    (emit-lit 5 #x1000B000)
    (emit-mov 1 0)          (emit-str 1 5 #x000)
    (emit-lit 1 #x00010001) (emit-str 1 5 #x200)
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 5 #x4F0)
    (emit-lit 1 #xFFFFFF72) (emit-str 1 5 #x4F4)
    (emit-mov 1 0)          (emit-str 1 5 #x4F8)
    (emit-lit 1 #x00001321) (emit-str 1 5 #x4FC)
    (emit-lit 1 #x1010CAFE) (emit-str 1 5 #x8F0)
    (emit-lit 1 #x12345678) (emit-str 1 5 #x8F4)
    (emit-lit 1 #x9ABCDEF0) (emit-str 1 5 #x8F8)
    (emit-lit 1 #xBAADF00D) (emit-str 1 5 #x8FC)
    (emit-mov 1 #x03)       (emit-str 1 5 #x000)  ; raises IRQ9 #22
    (emit-ldr 3 10 #x004)   (emit-str 3 11 #x014) ; a9-log[0x14] = #x00400000
    (emit-str 3 10 #x004)
    (dotimes (i 4)
      (emit-ldr 2 5 (+ #x8F0 (* i 4)))
      (emit-str 2 9 (+ #xA0 (* i 4))))

    ;; 3) Hardware SHA-224 (#x1000A000, mode 1, IRQ9 #21) -> fcram +0x80..+0x98
    (emit-lit 5 #x1000A000)
    (emit-mov 1 #x1D)       (emit-str 1 5 #x000)
    (dotimes (i 16)
      (emit-ldr 2 9 (* i 4))
      (emit-str 2 5 #x080))
    (emit-mov 1 #x1E)       (emit-str 1 5 #x000)  ; raises IRQ9 #21
    (emit-ldr 3 10 #x004)   (emit-str 3 11 #x018) ; a9-log[0x18] = #x00200000
    (emit-str 3 10 #x004)
    (dotimes (i 7)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 9 (+ #x80 (* i 4))))

    ;; 4) Hardware TIMER0 -> TIMER1 Cascade Overflow (#x10003000/#x10003004, IRQ9 #8/#9)
    (emit-lit 4 #x10003000)
    (emit-lit 1 #x00C4FFFE) (emit-str 1 4 #x004)  ; TIMER1 cascade reload #xFFFE
    (emit-lit 1 #x00C0FFFA)                       ; TIMER0 /1 reload #xFFFA
    (emit-lit 2 #x0000FFFA)                       ; TIMER0 stop word
    (emit-lit 3 #x0000FFFE)                       ; TIMER1 stop word
    (emit-str 1 4 #x000)                          ; start TIMER0 -> 1 ARM9 tick (128 cycles)
    (emit-str 2 4 #x000)                          ; stop TIMER0 immediately
    (emit-str 3 4 #x004)                          ; stop TIMER1 cleanly
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #x01C) (emit-str 1 9 #x060) ; #x0000FFFC
    (emit-ldr 2 4 #x004)    (emit-str 2 11 #x020) (emit-str 2 9 #x064) ; #x0000FFFF
    (emit-ldr 3 10 #x004)   (emit-str 3 11 #x024) (emit-str 3 9 #x068) ; #x00000300
    (emit-str 3 10 #x004)                         ; W1C ack IRQ9 #8/#9
    (emit-ldr 3 10 #x004)   (emit-str 3 9 #x06C)  ; post-W1C IF == 0

    ;; 5) TMIO0 (#x10006000) SD CMD2 + Multi-Block CMD18 512B Read (IRQ9 #16) + eMMC CMD2
    ;;    r6 still holds fcram-sd (#x2000A400)
    (emit-lit 5 #x10006000)
    (emit-lit 1 #x0000FFFA) (emit-strh 1 5 #x20) (emit-strh 1 5 #x1C)
    (emit-mov 1 0)          (emit-strh 1 5 #x02) (emit-str 1 5 #x004)
    (emit-mov 1 2)          (emit-strh 1 5 #x00)  ; SD CMD2 -> IRQ9 #16
    (emit-ldr 3 10 #x004)   (emit-str 3 11 #x028) ; a9-log[0x28] = #x00010000
    (emit-lit 1 #x0000FFFE) (emit-strh 1 5 #x1C)
    (emit-str 3 10 #x004)
    (emit-ldr 1 5 #x00C)    (emit-str 1 9 #x0B0)  ; fcram[0xB0] = SD CID (#x53444843)
    (emit-mov 1 2)          (emit-str 1 5 #x100)  ; DATA32 enable
    (emit-lit 1 #x00000100) (emit-str 1 5 #x104)  ; BLKLEN = 256
    (emit-mov 1 2)          (emit-str 1 5 #x108)  ; BLKCNT = 2
    (emit-mov 1 2)          (emit-str 1 5 #x004)  ; LBA 2
    (emit-mov 1 18)         (emit-strh 1 5 #x00)  ; CMD18 -> IRQ9 #16
    (emit-lit 1 #x0000FFFE) (emit-strh 1 5 #x1C)
    (emit-lit 3 #x00010000) (emit-str 3 10 #x004)
    (emit-mov-reg 2 6)
    (emit-mov 8 0)
    (emit-mov 7 32)
    (let ((sd-loop *emit-pc*))
      (declare (type u32 sd-loop))
      (dotimes (u 4)
        (emit-ldr 1 5 #x10C)
        (emit-str-post 1 2 4)
        (emit-eor 8 8 1))
      (emit-subs-imm 7 7 1)
      (emit-bne sd-loop))
    (emit-ldr 1 5 #x108)    (emit-str 1 11 #x02C) ; a9-log[0x2C] = BLKCNT (0)
    (emit-ldrh 1 5 #x1C)    (emit-str 1 11 #x030) ; a9-log[0x30] = SD_STAT0 (bit 2 set)
    (emit-ldr 3 10 #x004)   (emit-str 3 11 #x034) ; a9-log[0x34] = DATA_END IRQ9 #16
    (emit-lit 1 #x0000FFFA) (emit-strh 1 5 #x1C)
    (emit-str 3 10 #x004)
    (emit-str 8 9 #x0C8)                          ; fcram[0xC8] = SD XOR digest (#x992520F1)
    (emit-ldr 1 6 #x000)    (emit-lit 2 #x53443133) (emit-eor 4 1 2)
    (emit-ldr 1 6 #x1FC)    (emit-lit 2 #xCAFE103F) (emit-eor 1 1 2) (emit-orr 4 4 1)
    (emit-str 4 9 #x0CC)                          ; fcram[0xCC] = 0 on header/footer match
    ;; eMMC port 1 CMD2
    (emit-mov 1 1)          (emit-strh 1 5 #x02)
    (emit-mov 1 0)          (emit-str 1 5 #x004)
    (emit-mov 1 2)          (emit-strh 1 5 #x00)
    (emit-ldr 1 5 #x00C)    (emit-str 1 9 #x0B4)  ; fcram[0xB4] = eMMC CID (#x12345678)
    (emit-lit 1 #x0000FFFE) (emit-strh 1 5 #x1C)
    (emit-lit 3 #x00010000) (emit-str 3 10 #x004)

    ;; 6) CTRCARD (#x10164000) Chip ID + NTRCARD (#x10004000) Chip ID & ROM reads (IRQ9 #23)
    (emit-lit 4 #x10164000)
    (emit-lit 1 #x82000000) (emit-str 1 4 #x020)
    (emit-mov 1 0)          (emit-str 1 4 #x024)
    (emit-lit 1 #x80000000) (emit-str 1 4 #x000)
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #x038) ; a9-log[0x38] = #x08000000
    (emit-ldr 5 4 #x030)    (emit-str 5 11 #x03C) ; r5 = Chip ID (#xC2FA1041)
    (emit-lit 4 #x10004000)
    (emit-lit 1 #x0000C000) (emit-str 1 4 #x000)
    (emit-mov 1 #x90)       (emit-str 1 4 #x008)
    (emit-mov 1 0)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x80000000) (emit-str 1 4 #x004)
    (emit-ldr 6 4 #x010)    (emit-str 6 11 #x040) ; a9-log[0x40] = #xC2FA1041
    (emit-ldr 1 10 #x004)   (emit-str 1 11 #x044) ; a9-log[0x44] = #x00800000 (IRQ9 #23)
    (emit-str 1 10 #x004)
    (emit-lit 1 #x020000B7) (emit-str 1 4 #x008)
    (emit-mov 1 0)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x87000000) (emit-str 1 4 #x004)
    (emit-ldr 7 4 #x010)                          ; r7 = #x104E0100
    (emit-ldr 1 10 #x004)   (emit-str 1 10 #x004)
    (emit-lit 1 #x020000B7) (emit-str 1 4 #x008)
    (emit-mov 1 4)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x87000000) (emit-str 1 4 #x004)
    (emit-ldr 8 4 #x010)                          ; r8 = #x104E0104
    (emit-ldr 1 10 #x004)   (emit-str 1 10 #x004)

    ;; 7) PL330 XDMA (#x1000C000): copy 4 words WRAM #x08001100 -> FCRAM #x2000A040 (IRQ9 #28)
    (emit-lit 4 xdma-mc)
    (emit-lit 1 #x110000BC) (emit-str 1 4 #x000)
    (emit-lit 1 #x02BC0800) (emit-str 1 4 #x004)
    (emit-lit 1 (+ fcram #x40)) (emit-str 1 4 #x008) ; DAR = #x2000A040
    (emit-lit 1 #x403501BC) (emit-str 1 4 #x00C)
    (emit-lit 1 #x0804000D) (emit-str 1 4 #x010)
    (emit-lit 1 #x00001834) (emit-str 1 4 #x014)
    (emit-lit 4 xdma-src)
    (emit-str 7 4 #x000)                          ; #x104E0100
    (emit-str 8 4 #x004)                          ; #x104E0104
    (emit-str 5 4 #x008)                          ; #xC2FA1041
    (emit-lit 1 #x104D0A01) (emit-str 1 4 #x00C)
    (emit-lit 4 #x1000C000)
    (emit-ldr 1 4 #xE00)    (emit-str 1 11 #x048) ; a9-log[0x48] = CR0 (#x00038171)
    (emit-mov 1 8)          (emit-str 1 4 #x020)
    (emit-lit 1 #x02A00000) (emit-str 1 4 #xD08)
    (emit-lit 1 xdma-mc)    (emit-str 1 4 #xD0C)
    (emit-mov 1 0)          (emit-str 1 4 #xD04)  ; runs PL330 + IRQ9 #28
    (emit-ldr 1 4 #x024)    (emit-str 1 11 #x04C) ; a9-log[0x4C] = #x08
    (emit-mov 1 8)          (emit-str 1 4 #x02C)
    (emit-ldr 1 10 #x004)   (emit-str 1 11 #x050) ; a9-log[0x50] = #x10000000 (IRQ9 #28)
    (emit-str 1 10 #x004)

    ;; 8) Hardware AES Keyslot #x2C 3DS Scrambler (#x10009000) ECB Encrypt + Decrypt (IRQ9 #15)
    (emit-lit 4 #x10009000)
    (emit-lit 1 #x0000AC2C) (emit-str 1 4 #x010)
    (emit-lit 1 #x10402345) (emit-str 1 4 #x104)
    (emit-lit 1 #x6789ABCD) (emit-str 1 4 #x104)
    (emit-lit 1 #xEFFEDCBA) (emit-str 1 4 #x104)
    (emit-lit 1 #x98765432) (emit-str 1 4 #x104)
    (emit-lit 1 #x10401122) (emit-str 1 4 #x108)
    (emit-lit 1 #x33445566) (emit-str 1 4 #x108)
    (emit-lit 1 #x778899AA) (emit-str 1 4 #x108)
    (emit-lit 1 #xBBCCDDEE) (emit-str 1 4 #x108)
    (emit-lit 1 #x00010000) (emit-str 1 4 #x004)
    (emit-lit 1 #xF8C00C00) (emit-str 1 4 #x000)  ; ECB encrypt
    (dotimes (i 4)
      (emit-ldr 1 9 (+ #x40 (* i 4)))
      (emit-str 1 4 #x008))
    (emit-ldr 1 10 #x004)   (emit-str 1 11 #x054) ; a9-log[0x54] = #x00008000 (IRQ9 #15)
    (emit-str 1 10 #x004)
    (dotimes (i 4)
      (emit-ldr 1 4 #x00C)
      (emit-str 1 9 (+ #x50 (* i 4))))
    (emit-lit 1 #x00010000) (emit-str 1 4 #x004)
    (emit-lit 1 #xF0C00C00) (emit-str 1 4 #x000)  ; ECB decrypt
    (dotimes (i 4)
      (emit-ldr 1 9 (+ #x50 (* i 4)))
      (emit-str 1 4 #x008))
    (emit-ldr 1 10 #x004)   (emit-str 1 10 #x004)
    (emit-mov 8 0)
    (dotimes (i 4)
      (emit-ldr 1 4 #x00C)
      (emit-ldr 2 9 (+ #x40 (* i 4)))
      (emit-eor 1 1 2)
      (emit-orr 8 8 1))
    (emit-str 8 11 #x058)                         ; a9-log[0x58] = 0 on exact recovery

    ;; 9) OTP (#x10012000), PRNG (#x10011000), and CFG9 (#x10000000/#x10010000 + N3DS ext WRAM)
    (emit-lit 5 #x10012000)
    (emit-ldr 1 5 #x000)    (emit-str 1 9 #x0B8)  ; OTP[0] = #x4F545033
    (emit-ldr 1 5 #x004)    (emit-str 1 9 #x0BC)  ; OTP[1] = #x334453A3
    (emit-lit 5 #x10011000)
    (emit-ldr 1 5 #x000)    (emit-str 1 9 #x0C0)  ; PRNG[0] = #x87985AA5
    (emit-ldr 1 5 #x000)    (emit-str 1 9 #x0C4)  ; PRNG[1] = #x155B24A3
    (emit-lit 5 #x10000000)
    (emit-mov 1 #x01)       (emit-strb 1 5 #x010) ; CFG9_CARDPOWER (1 -> 2)
    (emit-ldr 1 5 #x010)    (emit-str 1 9 #x070)  ; fcram[0x70] = 2
    (emit-mov 1 #x01)       (emit-str 1 5 #x200)  ; CFG9_EXTMEMCNT9 = 1
    (emit-lit 4 #x08100000)
    (emit-lit 1 #x9E3D1041) (emit-str 1 4 #x000)
    (emit-ldr 2 4 #x000)    (emit-str 2 9 #x074)  ; fcram[0x74] = #x9E3D1041
    (emit-lit 5 #x10010000)
    (emit-mov 1 #x07)       (emit-str 1 5 #x000)
    (emit-ldr 1 5 #x000)    (emit-str 1 9 #x078)  ; fcram[0x78] = 7 (BOOTENV)
    (emit-mov 1 #x01)       (emit-str 1 5 #x010)
    (emit-ldr 1 5 #x010)    (emit-str 1 9 #x07C)  ; fcram[0x7C] = 1 (UNITINFO)

    ;; 10) Compute unified ARM9 summary digest across all ARM9 subsystems & reply via PXI9->11:
    ;;     digest = RSA_C0 ^ SHA224_H0 ^ AES_CT0 ^ ((T1<<16)|T0) ^ SD_XOR ^ OTP0 ^ PRNG0 ^ CHIP_ID
    ;;            = #x5AE4AD09
    (emit-ldr 3 9 #x0A0)                          ; RSA_C0
    (emit-ldr 1 9 #x080)    (emit-eor 3 3 1)      ; ^ SHA224_H0
    (emit-ldr 1 9 #x050)    (emit-eor 3 3 1)      ; ^ AES_CT0
    (emit-ldr 1 9 #x060)                          ; TIMER0
    (emit-ldr 2 9 #x064)                          ; TIMER1
    (emit-orr-lsl 1 1 2 16) (emit-eor 3 3 1)      ; ^ ((T1<<16)|T0)
    (emit-ldr 1 9 #x0C8)    (emit-eor 3 3 1)      ; ^ SD_XOR
    (emit-ldr 1 9 #x0B8)    (emit-eor 3 3 1)      ; ^ OTP0
    (emit-ldr 1 9 #x0C0)    (emit-eor 3 3 1)      ; ^ PRNG0
    (emit-ldr 1 9 #x048)    (emit-eor 3 3 1)      ; ^ CHIP_ID
    (emit-str 3 11 #x05C)                         ; a9-log[0x5C] = #x5AE4AD09
    (emit-str 3 0 #x008)                          ; PXI_SEND9 word 0 = digest
    (emit-lit 1 #x1050ACE9) (emit-str 1 0 #x008)  ; PXI_SEND9 word 1 = ACK (#x1050ACE9)
    (emit-lit 1 #xA0009500) (emit-str 1 0 #x000)  ; PXI_SYNC9 -> ARM11 GIC SPI #x50, sync #x95

    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Launch ARM11 Core 0 running and ARM946E-S halted in WFI ----
    (setf (arm-pc *arm11-0*) #x1FF80000
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x00000100
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 1)
    (setq *bus-master* 0)

    ;; Phase 1: ARM11 configures PDC0/PDC1 and halts in WFI waiting for live VBlank
    (dotimes (i 120) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 1)
    (check-eq 2 (arm-halted *arm9*) 1)

    ;; Trigger live VBlank -> raises PDC0 SPI #x2A & PDC1 SPI #x2B, waking ARM11 Core 0
    (pdc-on-vblank)

    ;; Phase 2: Generous 2400-step budget for full concurrent dual-CPU suite + PXI handshake
    (dotimes (i 2400) (lle-step))

    ;; 1) Both CPUs executed live code and parked cleanly
    (check-eq 3  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 4  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 5  (arm-pc *arm11-0*) a11-park)
    (check-eq 6  (arm-pc *arm9*)    a9-park)
    (check-eq 7  (arm-halted *arm11-0*) 0)
    (check-eq 8  (arm-halted *arm9*)    0)

    ;; 2) ARM11 Core 0 Full-Peripherals Log Verification
    (check-eq 9  (lle-read32 0 (+ a11-log #x00)) #x18100000) ; PDC0_FB_A1
    (check-eq 10 (lle-read32 0 (+ a11-log #x04)) #x18200000) ; PDC1_FB_A0
    (check-eq 11 (lle-read32 0 (+ a11-log #x08)) #x0000002A) ; PDC0 VBlank SPI #x2A
    (check-eq 12 (lle-read32 0 (+ a11-log #x0C)) #x00020011) ; PDC0_SEL
    (check-eq 13 (lle-read32 0 (+ a11-log #x10)) #x0000002B) ; PDC1 VBlank SPI #x2B
    (check-eq 14 (lle-read32 0 (+ a11-log #x14)) #x00020000) ; PDC1_SEL
    (check-eq 15 (lle-read32 0 (+ a11-log #x18)) #x00000055) ; I2C1 MCU SPI #x55
    (check-eq 16 (lle-read32 0 (+ a11-log #x1C)) #x00000001) ; MCU FW major
    (check-eq 17 (lle-read32 0 (+ a11-log #x20)) #x00000050) ; MCU battery %
    (check-eq 18 (lle-read32 0 (+ a11-log #x24)) #x00000026) ; MCU battery voltage
    (check-eq 19 (lle-read32 0 (+ a11-log #x28)) #x00000045) ; MCU RTC seconds
    (check-eq 20 (lle-read32 0 (+ a11-log #x2C)) #x00000BFA) ; HID_PAD
    (check-eq 21 (lle-read32 0 (+ a11-log #x30)) #x00000068) ; HID_PADIRQ SPI #x68
    (check-eq 22 (lle-read32 0 (+ a11-log #x34)) #x00000001) ; GPIO bank 1
    (check-eq 23 (lle-read32 0 (+ a11-log #x38)) #xA355103C) ; GPIO bank 2
    (check-eq 24 (lle-read32 0 (+ a11-log #x3C)) #x410000C8) ; L2C-310 CACHE_ID
    (check-eq 25 (lle-read32 0 (+ a11-log #x40)) #x00000001) ; L2C-310 CTRL
    (check-eq 26 (lle-read32 0 (+ a11-log #x44)) #x00000000) ; L2C-310 inv/sync
    (check-eq 27 (lle-read32 0 (+ a11-log #x48)) #x00000076) ; L2C-310 SPI #x76
    (check-eq 28 (lle-read32 0 (+ a11-log #x4C)) #x80000405) ; IR_STAT
    (check-eq 29 (lle-read32 0 (+ a11-log #x50)) #x0000006D) ; IR SPI #x6D
    (check-eq 30 (lle-read32 0 (+ a11-log #x54)) #x5B4A1004) ; IR loopback word
    (check-eq 31 (lle-read32 0 (+ a11-log #x58)) #x00000058) ; NSPI1 SPI #x58
    (check-eq 32 (lle-read32 0 (+ a11-log #x5C)) #x00124020) ; NSPI1 NVRAM JEDEC
    (check-eq 33 (lle-read32 0 (+ a11-log #x60)) #x000000B4) ; NSPI1 CODEC reg 5
    (check-eq 34 (lle-read32 0 (+ a11-log #x64)) #x1042AA55) ; NSPI2 FIFO round-trip
    (check-eq 35 (lle-read32 0 (+ a11-log #x68)) #x00000007) ; CFG11_SOCINFO
    (check-eq 36 (lle-read32 0 (+ a11-log #x6C)) #x00000059) ; PDN_LGR_SOCMODE SPI #x59
    (check-eq 37 (lle-read32 0 (+ a11-log #x70)) #x00000005) ; PDN_LGR_SOCMODE = 5
    (check-eq 38 (lle-read32 0 (+ a11-log #x74)) #x0000002F) ; PICA200 P3D SPI #x2F
    (check-eq 39 (lle-read32 0 (+ a11-log #x78)) #x0032F000) ; PICA200 viewport
    (check-eq 40 (lle-read32 0 (+ a11-log #x7C)) #x00000101) ; PICA200 List B IRQ
    (check-eq 41 (lle-read32 0 (+ a11-log #x80)) #x0000002C) ; PSC0 SPI #x2C
    (check-eq 42 (lle-read32 0 (+ a11-log #x84)) #x48B4C8FF) ; PSC0 VRAM[0]
    (check-eq 43 (lle-read32 0 (+ a11-log #x88)) #x0000002E) ; PPF SPI #x2E
    (check-eq 44 (lle-read32 0 (+ a11-log #x8C)) #x4DB94DB9) ; PPF RGB565[0]
    (check-eq 45 (lle-read32 0 (+ a11-log #x90)) #x00000000) ; PPF guard untouched
    (check-eq 46 (lle-read32 0 (+ a11-log #x94)) #x00000040) ; CDMA0 SPI #x40
    (check-eq 47 (lle-read32 0 (+ a11-log #x98)) #x101C0001) ; CDMA0 dst[0]
    (check-eq 48 (lle-read32 0 (+ a11-log #x9C)) #x101C0004) ; CDMA0 dst[3]
    (check-eq 49 (lle-read32 0 (+ a11-log #xA0)) #x89000022) ; CAM ready status
    (check-eq 50 (lle-read32 0 (+ a11-log #xA4)) #x0000004E) ; CAM SPI #x4E
    (check-eq 51 (lle-read32 0 (+ a11-log #xA8)) #xCA104001) ; CAM pixel 0
    (check-eq 52 (lle-read32 0 (+ a11-log #xAC)) #xCA104004) ; CAM pixel 3
    (check-eq 53 (lle-read32 0 (+ a11-log #xB0)) #x81000022) ; CAM drained status
    (check-eq 54 (lle-read32 0 (+ a11-log #xB4)) #x0000004B) ; Y2R SPI #x4B
    (check-eq 55 (lle-read32 0 (+ a11-log #xB8)) #x60000000) ; Y2R_CNT
    (check-eq 56 (lle-read32 0 (+ a11-log #xBC)) #x80001800) ; CSND CH0 active
    (check-eq 57 (lle-read32 0 (+ a11-log #xC0)) #x80001800) ; CSND CH1 active
    (check-eq 58 (lle-read32 0 (+ a11-log #xC4)) #x00001800) ; CSND CH0 stopped
    (check-eq 59 (lle-read32 0 (+ a11-log #xC8)) #x00000050) ; PXI_SYNC9 SPI #x50
    (check-eq 60 (lle-read32 0 (+ a11-log #xCC)) #x00000095) ; PXI_SYNC11 byte 0
    (check-eq 61 (lle-read32 0 (+ a11-log #xD0)) #x5AE4AD09) ; PXI ARM9 summary digest
    (check-eq 62 (lle-read32 0 (+ a11-log #xD4)) #x1050ACE9) ; PXI ARM9 ACK
    (check-eq 63 (lle-read32 0 (+ a11-log #xD8)) #x00000000) ; ARM11 on-CPU XOR diff == 0

    ;; 3) ARM11 Y2R & CSND FCRAM Output Spot-Checks
    (check-eq 64 (lle-phys-read32 0 (+ y2r-rgb-buf (* 0 4)))  #x960000FF)
    (check-eq 65 (lle-phys-read32 0 (+ y2r-rgb-buf (* 27 4))) #x9D5A70FF)
    (check-eq 66 (lle-phys-read32 0 (+ y2r-rgb-buf (* 63 4))) #xFF7AFFFF)
    (check-eq 67 (lle-phys-read32 0 (+ csnd-cap0 #x00)) #x18001400)
    (check-eq 68 (lle-phys-read32 0 (+ csnd-cap0 #x04)) #x7FFFF600)
    (check-eq 69 (lle-phys-read32 0 (+ csnd-cap1 #x00)) #x00001000)
    (check-eq 70 (lle-phys-read32 0 (+ csnd-cap1 #x04)) #x7FFFF800)

    ;; 4) ARM946E-S Full-Crypto & Storage Log Verification
    (check-eq 71 (lle-read32 1 (+ a9-log #x00)) #x00001000) ; PXI_SYNC11 IRQ9 #12
    (check-eq 72 (lle-read32 1 (+ a9-log #x04)) #x000000A5) ; PXI_SYNC9 byte 0
    (check-eq 73 (lle-read32 1 (+ a9-log #x08)) #x1050CAFE) ; PXI request token
    (check-eq 74 (lle-read32 1 (+ a9-log #x0C)) fcram)      ; FCRAM base
    (check-eq 75 (lle-read32 1 (+ a9-log #x10)) fcram-sd)   ; FCRAM SD buf
    (check-eq 76 (lle-read32 1 (+ a9-log #x14)) #x00400000) ; RSA IRQ9 #22
    (check-eq 77 (lle-read32 1 (+ a9-log #x18)) #x00200000) ; SHA-224 IRQ9 #21
    (check-eq 78 (lle-read32 1 (+ a9-log #x1C)) #x0000FFFC) ; TIMER0 val
    (check-eq 79 (lle-read32 1 (+ a9-log #x20)) #x0000FFFF) ; TIMER1 val
    (check-eq 80 (lle-read32 1 (+ a9-log #x24)) #x00000300) ; TIMER0|TIMER1 IRQ9 #8/#9
    (check-eq 81 (lle-read32 1 (+ a9-log #x28)) #x00010000) ; TMIO0 CMD2 IRQ9 #16
    (check-eq 82 (lle-read32 1 (+ a9-log #x2C)) #x00000000) ; TMIO0 CMD18 BLKCNT == 0
    (check-eq 83 (logand (lle-read32 1 (+ a9-log #x30)) #x0004) #x0004) ; SD_STAT0 DATA_END
    (check-eq 84 (lle-read32 1 (+ a9-log #x34)) #x00010000) ; TMIO0 DATA_END IRQ9 #16
    (check-eq 85 (lle-read32 1 (+ a9-log #x38)) #x08000000) ; CTRCARD DRQ
    (check-eq 86 (lle-read32 1 (+ a9-log #x3C)) #xC2FA1041) ; CTRCARD Chip ID
    (check-eq 87 (lle-read32 1 (+ a9-log #x40)) #xC2FA1041) ; NTRCARD Chip ID
    (check-eq 88 (lle-read32 1 (+ a9-log #x44)) #x00800000) ; NTRCARD IRQ9 #23
    (check-eq 89 (lle-read32 1 (+ a9-log #x48)) #x00038171) ; XDMA CR0
    (check-eq 90 (lle-read32 1 (+ a9-log #x4C)) #x00000008) ; XDMA INT_EVENT_RIS
    (check-eq 91 (lle-read32 1 (+ a9-log #x50)) #x10000000) ; XDMA IRQ9 #28
    (check-eq 92 (lle-read32 1 (+ a9-log #x54)) #x00008000) ; AES #x2C IRQ9 #15
    (check-eq 93 (lle-read32 1 (+ a9-log #x58)) #x00000000) ; AES #x2C ECB recovery diff == 0
    (check-eq 94 (lle-read32 1 (+ a9-log #x5C)) #x5AE4AD09) ; ARM9 summary digest

    ;; 5) Shared FCRAM Verification (RSA-128, SHA-224, AES #x2C, XDMA, SD/eMMC, OTP/PRNG, CFG9)
    (check-eq 95  (lle-read32 0 (+ fcram #xA0)) #xB8CD841D) ; RSA C0
    (check-eq 96  (lle-read32 0 (+ fcram #xAC)) #xA62EB40F) ; RSA C3
    (check-eq 97  (lle-read32 0 (+ fcram #x80)) #xAAA63E5B) ; SHA-224 H0
    (check-eq 98  (lle-read32 0 (+ fcram #x98)) #x68D84C3E) ; SHA-224 H6
    (check-eq 99  (lle-read32 0 (+ fcram #x50)) #x2463D295) ; AES #x2C CT0
    (check-eq 100 (lle-read32 0 (+ fcram #x5C)) #x08DD782B) ; AES #x2C CT3
    (check-eq 101 (lle-read32 0 (+ fcram #x40)) #x104E0100) ; XDMA ROM0
    (check-eq 102 (lle-read32 0 (+ fcram #x44)) #x104E0104) ; XDMA ROM1
    (check-eq 103 (lle-read32 0 (+ fcram #x48)) #xC2FA1041) ; XDMA Chip ID
    (check-eq 104 (lle-read32 0 (+ fcram #x4C)) #x104D0A01) ; XDMA sentinel
    (check-eq 105 (lle-read32 0 (+ fcram #xB0)) #x53444843) ; SD CID
    (check-eq 106 (lle-read32 0 (+ fcram #xB4)) #x12345678) ; eMMC CID
    (check-eq 107 (lle-read32 0 (+ fcram #xB8)) #x4F545033) ; OTP[0]
    (check-eq 108 (lle-read32 0 (+ fcram #xC0)) #x87985AA5) ; PRNG[0]
    (check-eq 109 (lle-read32 0 (+ fcram #xC8)) #x992520F1) ; SD 512B XOR digest
    (check-eq 110 (lle-read32 0 (+ fcram #x70)) #x00000002) ; CFG9_CARDPOWER
    (check-eq 111 (lle-read32 0 (+ fcram #x74)) #x9E3D1041) ; N3DS ext WRAM R/W
    (check-eq 112 (lle-read32 0 (+ fcram #x78)) #x00000007) ; CFG9_BOOTENV
    (check-eq 113 (lle-read32 0 (+ fcram #x7C)) #x00000001) ; CFG9_UNITINFO

    ;; 6) Clean final state: zero faults, zero GPU IRQ latch, zero IRQ lines, IRQ9_IF == 0,
    ;;    GICC_IAR == 1023, and *lle-unmapped* == u0
    (check-eq 114 *lle-fault* 0)
    (check-eq 115 *gpu-irq-latch* 0)
    (check-eq 116 (arm-irq-line *arm11-0*) 0)
    (check-eq 117 (arm-irq-line *arm9*) 0)
    (check-eq 118 (lle-read32 1 #x10001004) 0)
    (setq *bus-master* 0)
    (check-eq 119 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 120 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-dualcpu-periph-crypto-grand-milestone-batch105)
  (when (/= *fail* 0)
    (error "ctr_lle_live_dualcpu_periph_crypto_grand_milestone_batch105 failed"))
  (say 0 "ctr_lle_live_dualcpu_periph_crypto_grand_milestone_batch105: PASS")
  nil)

(main)
