;;;; live_arm9_rsa_sha224_arm11_pica_cdma_batch101.lisp - 3DS (CTR) LLE Batch 101:
;;;;   Live Dual-CPU ARM11 Core 0 + ARM946E-S Hardware Integration via lle-step:
;;;;   - Live ARM946E-S: wakes from WFI on PXI_SYNC11 IRQ9 #12, pops ARM11 request token (#x1010CAFE)
;;;;     & shared FCRAM base (#x2000A000), then runs:
;;;;     1) Hardware RSA-128 modular exponentiation (#x1000B000: M^65537 mod N, 4x32-bit BE limbs)
;;;;        + IRQ9 #22 (#x00400000) W1C ack, writing all 4 output limbs to FCRAM +0xA0..+0xAC.
;;;;     2) Hardware SHA-224 (#x1000A000, mode 1) over a 64-byte FCRAM message (+0x00..+0x3F)
;;;;        + IRQ9 #21 (#x00200000) W1C ack, writing all 7 digest words (H0..H6) to FCRAM +0x80..+0x98.
;;;;     3) Hardware AES-128-ECB (#x10009000, mode 7 encrypt -> mode 6 decrypt round-trip,
;;;;        NIST SP 800-38A F.1.1 2-block vectors) + IRQ9 #15 (#x00008000) W1C acks, verifying
;;;;        bit-for-bit plaintext recovery on-CPU and storing C1/C2 (+0x40..+0x5C) & P1/P2 (+0x60..+0x7C).
;;;;     4) Sends SHA-224 H0 (#xAAA63E5B) + ACK (#x1010ACE9) over PXI9->11 (#x10008008) and triggers
;;;;        PXI_SYNC9 (sync byte #x91 -> ARM11 GIC SPI #x50), then parks cleanly.
;;;;   - Live ARM11 Core 0: kicks ARM9 via PXI11->9 (#x10163000), then runs:
;;;;     1) Live PICA200 GPU Command List (#x104018E0..#x104018F0, List A -> List B P3D IRQ #x101)
;;;;        + GIC SPI #x2F ack & PICA200 state register readback.
;;;;     2) Live PSC0 VRAM Memory Fill (#x10400010..#x1040001C: 8x8 RGBA8 #x48B4C8FF at #x18020000)
;;;;        + GIC SPI #x2C ack & on-CPU VRAM readback.
;;;;     3) Live PPF VRAM-to-VRAM Display Transfer (#x10400C00..#x10400C18: 8x8 RGBA8 -> RGB565 #x4DB9
;;;;        from #x18020000 -> #x18040000) + GIC SPI #x2E ack & on-CPU VRAM readback (#x4DB94DB9).
;;;;     4) Live PL330 CDMA0 Copy (#x10200000: 16 bytes FCRAM #x2000B400 -> #x2000B420, DMASEV 0)
;;;;        + GIC SPI #x40 ack & on-CPU destination verification.
;;;;     5) Receives ARM9 PXI_SYNC9 (GIC SPI #x50) + SHA-224 H0 + ACK (#x1010ACE9), verifies ARM9
;;;;        RSA/SHA-224/AES-ECB and ARM11 PSC0/PPF/CDMA0 outputs on-CPU, and parks cleanly.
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

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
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

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-arm9-rsa-sha224-arm11-pica-cdma-batch101 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram      #x2000A000)
        (pica-lista #x2000B000)
        (pica-listb #x2000B200)
        (cdma-src   #x2000B400)
        (cdma-dst   #x2000B420)
        (cdma-prog  #x2000B500)
        (psc0-vram  #x18020000)
        (ppf-vram   #x18040000)
        (a11-log    #x1FF81000)
        (a9-log     #x08001000)
        (pica-n     0)
        (a11-park   0)
        (a9-park    0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram pica-lista pica-listb cdma-src cdma-dst cdma-prog
                   psc0-vram ppf-vram a11-log a9-log pica-n a11-park a9-park))

    ;; Enable GIC SPIs on ARM11 Core 0:
    ;;   #x2C (PSC0), #x2E (PPF), #x2F (PICA200 P3D), #x40 (CDMA0 ch0), #x50 (PXI_SYNC9)
    (gic-enable-core-id #x2C 0)
    (gic-enable-core-id #x2E 0)
    (gic-enable-core-id #x2F 0)
    (gic-enable-core-id #x40 0)
    (gic-enable-core-id #x50 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11), #15 (AES), #21 (SHA), #22 (RSA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 21) (ash 1 22)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero FCRAM staging, PICA command lists, VRAM target windows, and CPU logs
    (lle-zero-range fcram #x2000)
    (dotimes (i 96)
      (lle-phys-write32 0 (+ psc0-vram (* i 4)) 0)
      (lle-phys-write32 0 (+ ppf-vram (* i 4)) 0))
    (dotimes (i 32)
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
      (setq p (pl330-emit-mov 0 p 0 cdma-src))   ; SAR = #x2000B400
      (setq p (pl330-emit-mov 0 p 2 cdma-dst))   ; DAR = #x2000B420
      (setq p (pl330-emit-mov 0 p 1 #x000D4035)) ; CCR: 4x4B inc->inc
      (setq p (pl330-emit 0 p #x04))             ; DMALD
      (setq p (pl330-emit 0 p #x08))             ; DMAST
      (setq p (pl330-emit 0 p #x34))             ; DMASEV 0 -> GIC SPI #x40
      (setq p (pl330-emit 0 p #x00))
      (setq p (pl330-emit 0 p #x00)))            ; DMAEND

    ;; ---- Assemble ARM11 Core 0 Program (#x1FF80000, literal pool #x1FF80500) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80500)
    ;; r10 = GICC (#x17E00100), r11 = a11-log (#x1FF81000)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 a11-log)

    ;; 1) Kick ARM9 via PXI11->9 (#x10163000): send token (#x1010CAFE) + FCRAM base (#x2000A000) + IRQ9 #12
    (emit-lit 0 #x10163000)          ; r0 = PXI11 base
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x04)              ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x1010CAFE)
    (emit-str 1 0 #x08)              ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram)
    (emit-str 1 0 #x08)              ; PXI_SEND11 word 1 = shared FCRAM base
    (emit-lit 1 #xA000A100)          ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync byte #xA1
    (emit-str 1 0 #x00)              ; PXI_SYNC11 -> wakes WFI-halted ARM9

    ;; 2) Live PICA200 GPU Command List (#x104018E0..#x104018F0) -> GIC SPI #x2F
    (emit-lit 4 #x10401800)
    (emit-mov 1 pica-n)
    (emit-str 1 4 #xE0)              ; CMDBUF_SIZE0 = pica-n
    (emit-lit 1 (ash pica-lista -3))
    (emit-str 1 4 #xE8)              ; CMDBUF_ADDR0 = pica-lista >> 3
    (emit-mov 1 1)
    (emit-str 1 4 #xF0)              ; CMDBUF_TRIGGER0 = 1 -> raises SPI #x2F
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x2F
    (emit-str 3 11 #x00)             ; a11-log[0x00] = #x2F
    (emit-lit 4 #x10401000)
    (emit-mov 1 1)
    (emit-str 1 4 #x44)              ; clear P3D IRQ latch bit 5 + SPI #x2F
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-ldr 1 4 (* #x041 4))       ; viewport half-width (#x0032F000)
    (emit-str 1 11 #x04)             ; a11-log[0x04]
    (emit-ldr 1 4 (* #x11D 4))       ; color FB addr (#x03000000)
    (emit-str 1 11 #x08)             ; a11-log[0x08]
    (emit-ldr 1 4 (* #x020 4))       ; IRQ_COMPARE (#x00000101)
    (emit-str 1 11 #x0C)             ; a11-log[0x0C]

    ;; 3) Live PSC0 VRAM Memory Fill (#x10400010..#x1040001C: 8x8 RGBA8 #x48B4C8FF) -> GIC SPI #x2C
    (emit-lit 4 #x10400000)
    (emit-lit 1 (ash psc0-vram -3))
    (emit-str 1 4 #x10)              ; PSC0 start (#x18020000 >> 3)
    (emit-lit 1 (ash (+ psc0-vram 256) -3))
    (emit-str 1 4 #x14)              ; PSC0 end (256 bytes = 64 RGBA8 pixels)
    (emit-lit 1 #x48B4C8FF)
    (emit-str 1 4 #x18)              ; PSC0 fill value (R=#x48, G=#xB4, B=#xC8, A=#xFF)
    (emit-lit 1 #x00000201)
    (emit-str 1 4 #x1C)              ; PSC0 32-bit trigger -> raises SPI #x2C
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x2C
    (emit-str 3 11 #x10)             ; a11-log[0x10] = #x2C
    (emit-mov 1 0)
    (emit-str 1 4 #x1C)              ; clear PSC0 IRQ latch bit 0 + SPI #x2C
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-lit 5 psc0-vram)
    (emit-ldr 1 5 #x00)
    (emit-str 1 11 #x14)             ; a11-log[0x14] = vram_psc0[0x00] (#x48B4C8FF)
    (emit-ldr 1 5 #xFC)
    (emit-str 1 11 #x18)             ; a11-log[0x18] = vram_psc0[0xFC] (#x48B4C8FF)

    ;; 4) Live PPF VRAM-to-VRAM Display Transfer (#x10400C00..#x10400C18: RGBA8 -> RGB565 #x4DB9) -> GIC SPI #x2E
    (emit-lit 4 #x10400C00)
    (emit-lit 1 (ash psc0-vram -3))
    (emit-str 1 4 #x00)              ; PPF input VRAM PA >> 3
    (emit-lit 1 (ash ppf-vram -3))
    (emit-str 1 4 #x04)              ; PPF output VRAM PA >> 3
    (emit-lit 1 #x00080008)
    (emit-str 1 4 #x08)              ; PPF outsize = 8x8
    (emit-str 1 4 #x0C)              ; PPF insize  = 8x8
    (emit-lit 1 #x00002022)          ; linear=1, no-swizzle=1, in-fmt=0(RGBA8), out-fmt=2(RGB565)
    (emit-str 1 4 #x10)              ; PPF flags
    (emit-mov 1 1)
    (emit-str 1 4 #x18)              ; PPF trigger -> raises SPI #x2E
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x2E
    (emit-str 3 11 #x1C)             ; a11-log[0x1C] = #x2E
    (emit-mov 1 0)
    (emit-str 1 4 #x18)              ; clear PPF IRQ latch bit 4 + SPI #x2E
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-lit 5 ppf-vram)
    (emit-ldr 1 5 #x00)
    (emit-str 1 11 #x20)             ; a11-log[0x20] = vram_ppf[0x00] (#x4DB94DB9)
    (emit-ldr 1 5 #x7C)
    (emit-str 1 11 #x24)             ; a11-log[0x24] = vram_ppf[0x7C] (#x4DB94DB9)
    (emit-ldr 1 5 #x80)
    (emit-str 1 11 #x28)             ; a11-log[0x28] = vram_ppf[0x80] (0, untouched guard)

    ;; 5) Live PL330 CDMA0 Copy (#x10200000: 16B FCRAM #x2000B400 -> #x2000B420) -> GIC SPI #x40
    (emit-lit 4 #x10200000)
    (emit-mov 1 1)
    (emit-str 1 4 #x020)             ; CDMA0 INTEN bit 0
    (emit-lit 1 #x00A00000)
    (emit-str 1 4 #xD08)             ; DBGINST0 = DMAGO ch0
    (emit-lit 1 cdma-prog)
    (emit-str 1 4 #xD0C)             ; DBGINST1 = microcode addr
    (emit-mov 1 0)
    (emit-str 1 4 #xD04)             ; DBGCMD = 0 -> runs PL330 microcode & raises SPI #x40
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x40
    (emit-str 3 11 #x2C)             ; a11-log[0x2C] = #x40
    (emit-mov 1 1)
    (emit-str 1 4 #x02C)             ; CDMA0 INTCLR bit 0
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-lit 5 cdma-dst)
    (emit-ldr 1 5 #x00)
    (emit-str 1 11 #x30)             ; a11-log[0x30] = cdma_dst[0] (#x101C0001)
    (emit-ldr 1 5 #x0C)
    (emit-str 1 11 #x34)             ; a11-log[0x34] = cdma_dst[3] (#x101C0004)

    ;; 6) Wait for ARM9 PXI_SYNC9 completion (GIC SPI #x50) via GICC_IAR poll
    (emit-lit 7 1023)
    (let ((wait-pxi *emit-pc*))
      (declare (type u32 wait-pxi))
      (emit-ldr 3 10 #x0C)           ; GICC_IAR -> #x50 when ARM9 finishes
      (emit-cmp-reg 3 7)
      (emit-beq wait-pxi))
    (emit-str 3 11 #x38)             ; a11-log[0x38] = #x50
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-ldrb 2 0 #x00)             ; PXI_SYNC11 byte 0 -> #x91
    (emit-str 2 11 #x3C)             ; a11-log[0x3C] = #x91
    (emit-ldr 5 0 #x0C)              ; PXI_RECV11 word 0 = SHA-224 H0 (#xAAA63E5B)
    (emit-str 5 11 #x40)             ; a11-log[0x40] = H0
    (emit-ldr 6 0 #x0C)              ; PXI_RECV11 word 1 = ACK (#x1010ACE9)
    (emit-str 6 11 #x44)             ; a11-log[0x44] = ACK

    ;; 7) Live on-CPU verification across ARM9 (RSA + SHA-224 + AES-ECB + PXI) & ARM11 (PSC0 + PPF + CDMA0)
    ;; Accumulate XOR diff into r8 -> must be 0
    (emit-lit 7 fcram)
    (emit-ldr 1 7 #x80)              ; FCRAM SHA-224 H0
    (emit-eor 8 1 5)                 ; diff = FCRAM_H0 ^ PXI_H0
    (emit-lit 2 #xAAA63E5B)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 2 #x1010ACE9)          ; PXI ACK
    (emit-eor 1 6 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #xA0)              ; FCRAM RSA C[0]
    (emit-lit 2 #xB8CD841D)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #xAC)              ; FCRAM RSA C[3]
    (emit-lit 2 #xA62EB40F)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x40)              ; FCRAM AES-128-ECB C1[0]
    (emit-lit 2 #x3AD77BB4)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 7 psc0-vram)
    (emit-ldr 1 7 #x00)              ; VRAM PSC0[0]
    (emit-lit 2 #x48B4C8FF)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 7 ppf-vram)
    (emit-ldr 1 7 #x00)              ; VRAM PPF[0]
    (emit-lit 2 #x4DB94DB9)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 7 cdma-dst)
    (emit-ldr 1 7 #x00)              ; FCRAM CDMA0[0]
    (emit-lit 2 #x101C0001)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x0C)              ; FCRAM CDMA0[3]
    (emit-lit 2 #x101C0004)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-str 8 11 #x48)             ; a11-log[0x48] = 0 on bit-for-bit match

    (setq a11-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM946E-S Program (#x08000000, literal pool #x08000600) ----
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000600)
    ;; r0 = PXI9 (#x10008000), r10 = IRQ9 (#x10001000), r11 = a9-log (#x08001000)
    (emit-lit 0  #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 a9-log)

    ;; 1) Woke from WFI on IRQ9 #12: ack IRQ9_IF, read PXI_SYNC9 byte 0, pop token & FCRAM base
    (emit-ldr 3 10 #x04)             ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)             ; a9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)             ; W1C ack
    (emit-ldrb 2 0 #x00)             ; PXI_SYNC9 byte 0 -> #xA1
    (emit-str 2 11 #x04)             ; a9-log[0x04] = #xA1
    (emit-ldr 2 0 #x0C)              ; PXI_RECV9 word 0 = #x1010CAFE
    (emit-str 2 11 #x08)             ; a9-log[0x08] = #x1010CAFE
    (emit-ldr 9 0 #x0C)              ; r9 = FCRAM base (#x2000A000)
    (emit-str 9 11 #x0C)             ; a9-log[0x0C] = #x2000A000

    ;; 2) Live ARM9 Hardware RSA-128 (#x1000B000): M^65537 mod N (4x32-bit BE limbs) + IRQ9 #22 ack
    ;;    N = (2^64 - 59) * (2^64 - 83) = 0xFFFFFFFF_FFFFFF72_00000000_00001321
    ;;    M = 0x1010CAFE_12345678_9ABCDEF0_BAADF00D, e = 65537
    ;;    C = 0xB8CD841D_EFB9B796_BE35B4B0_A62EB40F
    (emit-lit 5 #x1000B000)          ; r5 = RSA base
    (emit-mov 1 0)
    (emit-str 1 5 #x000)             ; RSA_CNT: select slot 0
    (emit-lit 1 #x00010001)
    (emit-str 1 5 #x200)             ; RSA_EXPFIFO = 65537 (sets KEY_SET & SLOTSIZE=1)
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 5 #x4F0) ; RSA_MOD[60]
    (emit-lit 1 #xFFFFFF72) (emit-str 1 5 #x4F4) ; RSA_MOD[61]
    (emit-mov 1 0)          (emit-str 1 5 #x4F8) ; RSA_MOD[62]
    (emit-lit 1 #x00001321) (emit-str 1 5 #x4FC) ; RSA_MOD[63]
    (emit-lit 1 #x1010CAFE) (emit-str 1 5 #x8F0) ; RSA_TXT[60]
    (emit-lit 1 #x12345678) (emit-str 1 5 #x8F4) ; RSA_TXT[61]
    (emit-lit 1 #x9ABCDEF0) (emit-str 1 5 #x8F8) ; RSA_TXT[62]
    (emit-lit 1 #xBAADF00D) (emit-str 1 5 #x8FC) ; RSA_TXT[63]
    (emit-mov 1 #x03)                ; START | IRQ_EN (slot 0) -> computes modexp & raises IRQ9 #22
    (emit-str 1 5 #x000)             ; RSA_CNT
    (emit-ldr 3 10 #x04)             ; IRQ9_IF -> #x00400000 (bit 22)
    (emit-str 3 11 #x10)             ; a9-log[0x10] = #x00400000
    (emit-str 3 10 #x04)             ; W1C ack
    (dotimes (i 4)
      (emit-ldr 2 5 (+ #x8F0 (* i 4)))
      (emit-str 2 9 (+ #xA0 (* i 4))))

    ;; 3) Live ARM9 Hardware SHA-224 (#x1000A000, mode 1) over 64-byte FCRAM message (+0x00..+0x3F)
    (emit-lit 5 #x1000A000)          ; r5 = ARM9 SHA base
    (emit-mov 1 #x1D)                ; INIT | IRQ_EN | OUT_BE | MODE=1 (SHA-224)
    (emit-str 1 5 #x000)
    (dotimes (i 16)
      (emit-ldr 2 9 (* i 4))         ; load message word i from FCRAM +0x00..+0x3C
      (emit-str 2 5 #x080))          ; write to SHA_INFIFO
    (emit-mov 1 #x1E)                ; FINAL | IRQ_EN | OUT_BE | MODE=1 (SHA-224) -> IRQ9 #21
    (emit-str 1 5 #x000)
    (emit-ldr 3 10 #x04)             ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 11 #x14)             ; a9-log[0x14] = #x00200000
    (emit-str 3 10 #x04)             ; W1C ack
    ;; Store all 7 SHA-224 digest words (#x1000A040..#x1000A058) to FCRAM +0x80..+0x98, keep H0 in r7
    (dotimes (i 7)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (when (= i 0)
        (emit-orr 7 2 2))
      (emit-str 2 9 (+ #x80 (* i 4))))

    ;; 4) Live ARM9 Hardware AES-128-ECB (#x10009000) Encrypt (mode 7) + Decrypt (mode 6) Round-Trip
    ;;    NIST SP 800-38A F.1.1 2-block vectors
    (emit-lit 4 #x10009000)          ; r4 = AES base
    (emit-mov 2 #x93)                ; AES_KEYCNT = slot #x13 | FIFO flush
    (emit-strb 2 4 #x011)
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100) ; KEY[0]
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100) ; KEY[1]
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100) ; KEY[2]
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100) ; KEY[3]
    (emit-mov 2 #x13)
    (emit-strb 2 4 #x010)            ; AES_KEYSEL = slot #x13
    ;; AES-128-ECB Encrypt 2 blocks (mode 7)
    (emit-lit 2 #x00020000)
    (emit-str 2 4 #x004)             ; AES_BLKCNT = 2 blocks
    (emit-lit 2 #xF8C00C00)          ; START | IRQ_EN | MODE=7 (ECB-ENC) | IN_BE | OUT_BE | FLUSH_R | FLUSH_W
    (emit-str 2 4 #x000)
    ;; Plaintext Block 1 (P1)
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 4 #x008)
    (emit-lit 2 #x2E409F96) (emit-str 2 4 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 4 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 4 #x008)
    ;; Plaintext Block 2 (P2)
    (emit-lit 2 #xAE2D8A57) (emit-str 2 4 #x008)
    (emit-lit 2 #x1E03AC9C) (emit-str 2 4 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 4 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 4 #x008)
    ;; Observe & ack AES encrypt IRQ9 #15 (#x00008000)
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 #x18)             ; a9-log[0x18] = #x00008000
    (emit-str 3 10 #x04)             ; W1C ack
    ;; Pop 8 ciphertext words (C1, C2) -> FCRAM +0x40..+0x5C
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)
      (emit-str 2 9 (+ #x40 (* i 4))))

    ;; AES-128-ECB Decrypt 2 blocks (mode 6) -> verify bit-for-bit plaintext recovery
    (emit-lit 2 #x00020000)
    (emit-str 2 4 #x004)             ; AES_BLKCNT = 2 blocks
    (emit-lit 2 #xF0C00C00)          ; START | IRQ_EN | MODE=6 (ECB-DEC) | IN_BE | OUT_BE | FLUSH_R | FLUSH_W
    (emit-str 2 4 #x000)
    (dotimes (i 8)
      (emit-ldr 2 9 (+ #x40 (* i 4)))
      (emit-str 2 4 #x008))
    ;; Observe & ack AES decrypt IRQ9 #15 (#x00008000)
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 #x1C)             ; a9-log[0x1C] = #x00008000
    (emit-str 3 10 #x04)             ; W1C ack
    ;; Pop 8 decrypted words -> FCRAM +0x60..+0x7C and verify on-CPU against P1/P2
    (emit-mov 8 0)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x60) (emit-lit 3 #x6BC1BEE2) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x64) (emit-lit 3 #x2E409F96) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x68) (emit-lit 3 #xE93D7E11) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x6C) (emit-lit 3 #x7393172A) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x70) (emit-lit 3 #xAE2D8A57) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x74) (emit-lit 3 #x1E03AC9C) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x78) (emit-lit 3 #x9EB76FAC) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-str 2 9 #x7C) (emit-lit 3 #x45AF8E51) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-str 8 11 #x20)             ; a9-log[0x20] = 0 on exact plaintext recovery

    ;; 5) Send SHA-224 H0 + ACK (#x1010ACE9) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50)
    (emit-str 7 0 #x08)              ; PXI_SEND9 word 0 = SHA-224 H0 (#xAAA63E5B)
    (emit-lit 1 #x1010ACE9)
    (emit-str 1 0 #x08)              ; PXI_SEND9 word 1 = ACK (#x1010ACE9)
    (emit-lit 1 #xA0009100)          ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #x91
    (emit-str 1 0 #x00)              ; PXI_SYNC9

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

    ;; Step live dual-CPU execution until full RSA + SHA-224 + AES-ECB + PICA200 + PSC0 + PPF + CDMA0 + PXI completes
    (dotimes (i 800) (lle-step))

    ;; 1) Both CPUs executed live code and parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park)
    (check-eq 4  (arm-pc *arm9*)    a9-park)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*)    0)

    ;; 2) ARM9 PXI_SYNC11 wake + IRQ9 acks (PXI #12, RSA #22, SHA #21, AES #15 x2)
    (check-eq 7  (lle-phys-read32 1 (+ a9-log #x00)) #x00001000) ; IRQ9_IF bit 12 (PXI_SYNC11)
    (check-eq 8  (lle-phys-read32 1 (+ a9-log #x04)) #x000000A1) ; PXI_SYNC9 byte 0
    (check-eq 9  (lle-phys-read32 1 (+ a9-log #x08)) #x1010CAFE) ; PXI request token
    (check-eq 10 (lle-phys-read32 1 (+ a9-log #x0C)) fcram)      ; Shared FCRAM base
    (check-eq 11 (lle-phys-read32 1 (+ a9-log #x10)) #x00400000) ; IRQ9_IF bit 22 (RSA)
    (check-eq 12 (lle-phys-read32 1 (+ a9-log #x14)) #x00200000) ; IRQ9_IF bit 21 (SHA)
    (check-eq 13 (lle-phys-read32 1 (+ a9-log #x18)) #x00008000) ; IRQ9_IF bit 15 (AES-ECB enc)
    (check-eq 14 (lle-phys-read32 1 (+ a9-log #x1C)) #x00008000) ; IRQ9_IF bit 15 (AES-ECB dec)
    (check-eq 15 (lle-phys-read32 1 (+ a9-log #x20)) 0)          ; ARM9 on-CPU AES-ECB recovery XOR == 0

    ;; 3) ARM9 Hardware RSA-128 exact 4-limb output (pow(M, 65537, N))
    (check-eq 16 (lle-phys-read32 0 (+ fcram #xA0)) #xB8CD841D)
    (check-eq 17 (lle-phys-read32 0 (+ fcram #xA4)) #xEFB9B796)
    (check-eq 18 (lle-phys-read32 0 (+ fcram #xA8)) #xBE35B4B0)
    (check-eq 19 (lle-phys-read32 0 (+ fcram #xAC)) #xA62EB40F)

    ;; 4) ARM9 Hardware SHA-224 exact 7-word digest (hashlib.sha224)
    (check-eq 20 (lle-phys-read32 0 (+ fcram #x80)) #xAAA63E5B) ; H0
    (check-eq 21 (lle-phys-read32 0 (+ fcram #x84)) #xA3710BA8) ; H1
    (check-eq 22 (lle-phys-read32 0 (+ fcram #x88)) #x97422658) ; H2
    (check-eq 23 (lle-phys-read32 0 (+ fcram #x8C)) #x0E7F865F) ; H3
    (check-eq 24 (lle-phys-read32 0 (+ fcram #x90)) #x1EA1DBDD) ; H4
    (check-eq 25 (lle-phys-read32 0 (+ fcram #x94)) #x789B5066) ; H5
    (check-eq 26 (lle-phys-read32 0 (+ fcram #x98)) #x68D84C3E) ; H6

    ;; 5) ARM9 Hardware AES-128-ECB exact ciphertext (NIST SP 800-38A F.1.1) & decrypted plaintext
    (check-eq 27 (lle-phys-read32 0 (+ fcram #x40)) #x3AD77BB4) ; C1[0]
    (check-eq 28 (lle-phys-read32 0 (+ fcram #x44)) #x0D7A3660) ; C1[1]
    (check-eq 29 (lle-phys-read32 0 (+ fcram #x48)) #xA89ECAF3) ; C1[2]
    (check-eq 30 (lle-phys-read32 0 (+ fcram #x4C)) #x2466EF97) ; C1[3]
    (check-eq 31 (lle-phys-read32 0 (+ fcram #x50)) #xF5D3D585) ; C2[0]
    (check-eq 32 (lle-phys-read32 0 (+ fcram #x54)) #x03B9699D) ; C2[1]
    (check-eq 33 (lle-phys-read32 0 (+ fcram #x58)) #xE785895A) ; C2[2]
    (check-eq 34 (lle-phys-read32 0 (+ fcram #x5C)) #x96FDBAAF) ; C2[3]
    (check-eq 35 (lle-phys-read32 0 (+ fcram #x60)) #x6BC1BEE2) ; Decrypted P1[0]
    (check-eq 36 (lle-phys-read32 0 (+ fcram #x7C)) #x45AF8E51) ; Decrypted P2[3]

    ;; 6) ARM11 Live PICA200 Command List + GIC SPI #x2F
    (check-eq 37 (lle-phys-read32 0 (+ a11-log #x00)) #x0000002F) ; P3D SPI #x2F
    (check-eq 38 (lle-phys-read32 0 (+ a11-log #x04)) #x0032F000) ; Viewport half-width
    (check-eq 39 (lle-phys-read32 0 (+ a11-log #x08)) #x03000000) ; Color FB addr
    (check-eq 40 (lle-phys-read32 0 (+ a11-log #x0C)) #x00000101) ; List B IRQ_COMPARE

    ;; 7) ARM11 Live PSC0 VRAM Fill + PPF VRAM-to-VRAM Transfer + GIC SPI #x2C/#x2E
    (check-eq 41 (lle-phys-read32 0 (+ a11-log #x10)) #x0000002C) ; PSC0 SPI #x2C
    (check-eq 42 (lle-phys-read32 0 (+ a11-log #x14)) #x48B4C8FF) ; PSC0 VRAM start word
    (check-eq 43 (lle-phys-read32 0 (+ a11-log #x18)) #x48B4C8FF) ; PSC0 VRAM end word
    (check-eq 44 (lle-phys-read32 0 (+ a11-log #x1C)) #x0000002E) ; PPF SPI #x2E
    (check-eq 45 (lle-phys-read32 0 (+ a11-log #x20)) #x4DB94DB9) ; PPF VRAM first 2 RGB565 pixels
    (check-eq 46 (lle-phys-read32 0 (+ a11-log #x24)) #x4DB94DB9) ; PPF VRAM last 2 RGB565 pixels
    (check-eq 47 (lle-phys-read32 0 (+ a11-log #x28)) #x00000000) ; PPF VRAM guard word untouched

    ;; 8) ARM11 Live PL330 CDMA0 Copy + GIC SPI #x40
    (check-eq 48 (lle-phys-read32 0 (+ a11-log #x2C)) #x00000040) ; CDMA0 SPI #x40
    (check-eq 49 (lle-phys-read32 0 (+ a11-log #x30)) #x101C0001) ; CDMA0 dst[0]
    (check-eq 50 (lle-phys-read32 0 (+ a11-log #x34)) #x101C0004) ; CDMA0 dst[3]
    (check-eq 51 (lle-phys-read32 0 (+ cdma-dst #x04)) #x101C0002)
    (check-eq 52 (lle-phys-read32 0 (+ cdma-dst #x08)) #x101C0003)

    ;; 9) ARM11 PXI_SYNC9 Completion (SPI #x50) + On-CPU Cross-Verification
    (check-eq 53 (lle-phys-read32 0 (+ a11-log #x38)) #x00000050) ; PXI_SYNC9 SPI #x50
    (check-eq 54 (lle-phys-read32 0 (+ a11-log #x3C)) #x00000091) ; PXI_SYNC11 byte 0
    (check-eq 55 (lle-phys-read32 0 (+ a11-log #x40)) #xAAA63E5B) ; PXI SHA-224 H0
    (check-eq 56 (lle-phys-read32 0 (+ a11-log #x44)) #x1010ACE9) ; PXI ACK
    (check-eq 57 (lle-phys-read32 0 (+ a11-log #x48)) 0)          ; ARM11 on-CPU XOR diff == 0

    ;; 10) Clean final state: zero faults, zero GPU IRQ latch, zero IRQ lines, IRQ9_IF == 0, GICC_IAR == 1023, unmapped == u0
    (check-eq 58 *lle-fault* 0)
    (check-eq 59 *gpu-irq-latch* 0)
    (check-eq 60 (arm-irq-line *arm11-0*) 0)
    (check-eq 61 (arm-irq-line *arm9*) 0)
    (check-eq 62 (lle-read32 1 #x10001004) 0)
    (setq *bus-master* 0)
    (check-eq 63 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 64 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm9-rsa-sha224-arm11-pica-cdma-batch101)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm9_rsa_sha224_arm11_pica_cdma_batch101 failed"))
  (say 0 "ctr_lle_live_arm9_rsa_sha224_arm11_pica_cdma_batch101: PASS")
  nil)

(main)
