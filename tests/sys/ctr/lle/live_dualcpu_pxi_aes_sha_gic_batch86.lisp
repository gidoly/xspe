;;;; live_dualcpu_pxi_aes_sha_gic_batch86.lisp - 3DS (CTR) LLE Batch 86:
;;;;   Live Dual-CPU ARM11 MPCore + ARM946E-S Hardware Integration via lle-step:
;;;;   - Live ARM11 MPCore: PICA200 External Register MemoryFill (PSC0 #x10400010..#x1040001C) + GIC SPI #x2C ack,
;;;;     bidirectional PXI Send FIFO (#x10163008) request token + shared FCRAM address + PXI_SYNC11 byte 3 (#x10163003)
;;;;     IRQ trigger -> ARM9 IRQ9 #12, WFI halt, wake on MPCore GIC SPI #x50 (#x17E00100/#x17E01000),
;;;;     pop ARM9 PXI reply FIFO, and live on-CPU verification of ARM9 hardware AES-128-CBC + SHA-256 in shared FCRAM (#x20008000).
;;;;   - Live ARM946E-S: wakes from WFI on IRQ9 #12, pops ARM11 PXI request token & FCRAM buffer address,
;;;;     runs live hardware AES-128-CBC (#x10009000, NIST SP 800-38A F.2.1, 2 blocks) + IRQ9 #15 ack,
;;;;     streams ciphertext to shared FCRAM & live hardware SHA-256 (#x1000A000, FIPS-180-4) + IRQ9 #21 ack,
;;;;     writes all 8 SHA-256 digest words to shared FCRAM, and sends reply token + digests over PXI9->11 (#x10008008)
;;;;     + PXI_SYNC9 -> ARM11 GIC SPI #x50 wake.
;;;;   - Verifies live execution on both CPUs, bit-for-bit FIPS-197 / FIPS-180-4 outputs, clean IRQ/GIC state,
;;;;     zero faults (*lle-fault* == 0), and zero unmapped accesses (*lle-unmapped* == u0).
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

(defun test-live-dualcpu-pxi-aes-sha-gic-batch86 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram-buf #x20008000)
        (vram-dst #x185FFE00)
        (arm9-log #x08004000)
        (arm11-log #x1FF80500)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram-buf vram-dst arm9-log arm11-log arm9-park-pc arm11-park-pc))

    ;; Enable MPCore GIC SPIs on ARM11 Core 0: PSC0 (#x2C) and PXI_SYNC9 (#x50)
    (gic-enable-core-id #x2C 0)
    (gic-enable-core-id #x50 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11), #15 (AES), #21 (SHA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 21)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero shared FCRAM buffer, VRAM PSC0 target, and CPU result logs
    (dotimes (i 16)
      (lle-write32 0 (+ fcram-buf (* i 4)) 0)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))
    (dotimes (i 8)
      (lle-write32 0 (+ vram-dst (* i 4)) 0))

    ;; ---- Assemble live ARM11 Core 0 program at #x1FF80100 (literal pool #x1FF80300) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80300)

    ;; r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF80500)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)

    ;; 1) Live PICA200 External Register MemoryFill (PSC0 #x10400010..#x1040001C) + GIC SPI #x2C ack
    (emit-lit 0 #x10400000)
    (emit-lit 1 (ash vram-dst -3))
    (emit-str 1 0 #x010)    ; PSC0_START
    (emit-lit 1 (ash (+ vram-dst #x20) -3))
    (emit-str 1 0 #x014)    ; PSC0_END (32 bytes = 8 words)
    (emit-lit 1 #xB860C0DE)
    (emit-str 1 0 #x018)    ; PSC0_VAL
    (emit-lit 1 #x00000201) ; 32-bit fill + trigger -> GIC SPI #x2C
    (emit-str 1 0 #x01C)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2C
    (emit-str 3 11 #x000)   ; arm11-log[0] = #x2C
    (emit-mov 1 0)
    (emit-str 1 0 #x01C)    ; ack PSC0
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 2) Bidirectional PXI ARM11 -> ARM9: send token + FCRAM address, trigger PXI_SYNC11 byte 3 (#x10163003)
    (emit-lit 0 #x10163000) ; PXI11 base
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)    ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x000)    ; PXI_SYNC11 IRQ_EN (bit 31)
    (emit-lit 1 #x8600CAFE)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram-buf)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 1 = shared FCRAM output base
    (emit-mov 1 #x86)
    (emit-strb 1 0 #x001)   ; PXI_SYNC11 byte 1 = sync byte #x86
    (emit-mov 1 #xA0)
    (emit-strb 1 0 #x003)   ; PXI_SYNC11 byte 3 = IRQ_EN (bit 31) | trigger (bit 29) -> ARM9 IRQ9 #12
    (emit-wfi)              ; halt in WFI until ARM9 replies via PXI_SYNC9 -> GIC SPI #x50

    ;; 3) Woke on MPCore GIC SPI #x50: ack IAR/EOIR, pop ARM9 PXI reply, verify shared FCRAM crypto output
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x50
    (emit-str 3 11 #x004)   ; arm11-log[1] = #x50
    (emit-str 3 10 #x010)   ; GICC_EOIR
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC11 byte 0 -> #x99
    (emit-str 2 11 #x008)   ; arm11-log[2] = #x99
    (emit-ldr 4 0 #x00C)    ; PXI_RECV11 word 0 = ack token (#x8600ACE9)
    (emit-str 4 11 #x00C)   ; arm11-log[3]
    (emit-ldr 5 0 #x00C)    ; PXI_RECV11 word 1 = SHA-256 H0 (#x0C9230B2)
    (emit-str 5 11 #x010)   ; arm11-log[4]
    (emit-ldr 6 0 #x00C)    ; PXI_RECV11 word 2 = AES-128-CBC C1[0] (#x7649ABAC)
    (emit-str 6 11 #x014)   ; arm11-log[5]

    ;; Live on-CPU verification against shared FCRAM (#x20008000) & expected FIPS-197 / FIPS-180-4 constants
    (emit-lit 7 fcram-buf)
    (emit-ldr 1 7 #x000)    ; FCRAM AES C1[0]
    (emit-eor 8 1 6)        ; must match PXI C1[0]
    (emit-lit 2 #x7649ABAC)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x010)    ; FCRAM AES C2[0]
    (emit-lit 2 #x5086CB9B)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x020)    ; FCRAM SHA-256 H0
    (emit-eor 2 1 5)        ; must match PXI SHA-256 H0
    (emit-orr 8 8 2)
    (emit-lit 2 #x0C9230B2)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x024)    ; FCRAM SHA-256 H1
    (emit-lit 2 #x869B3671)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 2 #x8600ACE9) ; expected ack token
    (emit-eor 1 4 2)
    (emit-orr 8 8 1)
    (emit-str 8 11 #x018)   ; arm11-log[6] = 0 on bit-for-bit match

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM946E-S program at #x00000100 (literal pool #x00000400) ----
    (setq *emit-arm9* 1
          *emit-pc* #x00000100
          *emit-lit* #x00000400)

    ;; r0 = PXI9 (#x10008000), r10 = IRQ9 (#x10001000), r11 = arm9-log (#x08004000)
    (emit-lit 0 #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 arm9-log)

    ;; 1) Woke from WFI on IRQ9 #12: ack IRQ9_IF, read PXI_SYNC9 byte 0, pop request token & FCRAM base
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x000)   ; arm9-log[0]
    (emit-str 3 10 #x004)   ; W1C ack
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC9 byte 0 -> #x86
    (emit-str 2 11 #x004)   ; arm9-log[1]
    (emit-ldr 4 0 #x00C)    ; PXI_RECV9 word 0 = #x8600CAFE
    (emit-str 4 11 #x008)   ; arm9-log[2]
    (emit-ldr 9 0 #x00C)    ; PXI_RECV9 word 1 = shared FCRAM base (#x20008000)
    (emit-str 9 11 #x00C)   ; arm9-log[3]

    ;; 2) Live ARM9 Hardware AES-128-CBC Encrypt (#x10009000, NIST SP 800-38A F.2.1, 2 blocks)
    (emit-lit 4 #x10009000) ; AES base
    (emit-mov 2 #x91)       ; AES_KEYCNT = slot #x11 | FIFO flush
    (emit-strb 2 4 #x011)
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100) ; KEY[0]
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100) ; KEY[1]
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100) ; KEY[2]
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100) ; KEY[3]
    (emit-mov 2 #x11)
    (emit-strb 2 4 #x010)   ; AES_KEYSEL = slot #x11
    (emit-lit 2 #x00010203) (emit-str 2 4 #x020) ; IV[0]
    (emit-lit 2 #x04050607) (emit-str 2 4 #x024) ; IV[1]
    (emit-lit 2 #x08090A0B) (emit-str 2 4 #x028) ; IV[2]
    (emit-lit 2 #x0C0D0E0F) (emit-str 2 4 #x02C) ; IV[3]
    (emit-lit 2 #x00020000)
    (emit-str 2 4 #x004)    ; AES_BLKCNT = 2 blocks
    (emit-lit 2 #xE8C00C00) ; START | IRQ_EN | mode 5 (CBC enc) | IN_BE | OUT_BE | flush FIFOs
    (emit-str 2 4 #x000)
    ;; Plaintext block 1
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 4 #x008)
    (emit-lit 2 #x2E409F96) (emit-str 2 4 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 4 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 4 #x008)
    ;; Plaintext block 2
    (emit-lit 2 #xAE2D8A57) (emit-str 2 4 #x008)
    (emit-lit 2 #x1E03AC9C) (emit-str 2 4 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 4 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 4 #x008)
    ;; Observe & ack AES IRQ9 #15 (#x00008000)
    (emit-ldr 3 10 #x004)
    (emit-str 3 11 #x010)   ; arm9-log[4] = #x00008000
    (emit-str 3 10 #x004)   ; W1C ack

    ;; 3) Live ARM9 Hardware SHA-256 (#x1000A000) over all 8 AES-128-CBC ciphertext words + write to FCRAM
    (emit-lit 5 #x1000A000) ; ARM9 SHA1 base
    (emit-mov 1 #x0D)       ; INIT | IRQ_EN | OUT_BE | SHA-256
    (emit-str 1 5 #x000)
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)            ; pop AES_RDFIFO
      (when (= i 0)
        (emit-orr 6 2 2))             ; r6 = C1[0] for PXI reply
      (emit-str 2 9 (* i 4))          ; store ciphertext word i to shared FCRAM
      (emit-str 2 5 #x080))           ; feed ciphertext word i to SHA_INFIFO
    (emit-mov 1 #x0E)       ; FINAL | IRQ_EN | OUT_BE | SHA-256 -> raises IRQ9 #21
    (emit-str 1 5 #x000)
    ;; Observe & ack SHA IRQ9 #21 (#x00200000)
    (emit-ldr 3 10 #x004)
    (emit-str 3 11 #x014)   ; arm9-log[5] = #x00200000
    (emit-str 3 10 #x004)   ; W1C ack
    ;; Write all 8 SHA-256 digest words (#x1000A040..#x1000A05C) to shared FCRAM (#x20008020..#x2000803C)
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x040 (* i 4)))
      (when (= i 0)
        (emit-orr 7 2 2))             ; r7 = SHA-256 H0 for PXI reply
      (emit-str 2 9 (+ #x020 (* i 4))))

    ;; 4) Send reply token + SHA-256 H0 + AES C1[0] over PXI9->11 and trigger PXI_SYNC9 -> GIC SPI #x50
    (emit-lit 1 #x8600ACE9)
    (emit-str 1 0 #x008)    ; PXI_SEND9 word 0 = ack token
    (emit-str 7 0 #x008)    ; PXI_SEND9 word 1 = SHA-256 H0
    (emit-str 6 0 #x008)    ; PXI_SEND9 word 2 = AES-128-CBC C1[0]
    (emit-lit 1 #xA0009900) ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #x99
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

    ;; Step live dual-CPU loop until full bidirectional PXI + AES + SHA + GIC + PICA200 handshake completes
    (dotimes (i 400) (lle-step))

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

    ;; Verify PICA200 External Register MemoryFill (PSC0) wrote VRAM cleanly
    (check-eq 11 (lle-read32 0 (+ vram-dst #x00)) #xB860C0DE)
    (check-eq 12 (lle-read32 0 (+ vram-dst #x1C)) #xB860C0DE)

    ;; Verify ARM11 Core 0 log (GIC SPI #x2C, SPI #x50, sync #x99, reply FIFO, live on-CPU match diff == 0)
    (check-eq 13 (lle-read32 0 (+ arm11-log #x00)) #x0000002C)
    (check-eq 14 (lle-read32 0 (+ arm11-log #x04)) #x00000050)
    (check-eq 15 (lle-read32 0 (+ arm11-log #x08)) #x00000099)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x0C)) #x8600ACE9)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x10)) #x0C9230B2)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x14)) #x7649ABAC)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x18)) #x00000000)

    ;; Verify ARM946E-S log (IRQ9 #12, sync #x86, request token, FCRAM addr, AES IRQ9 #15, SHA IRQ9 #21)
    (check-eq 20 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 21 (lle-read32 1 (+ arm9-log #x04)) #x00000086)
    (check-eq 22 (lle-read32 1 (+ arm9-log #x08)) #x8600CAFE)
    (check-eq 23 (lle-read32 1 (+ arm9-log #x0C)) fcram-buf)
    (check-eq 24 (lle-read32 1 (+ arm9-log #x10)) #x00008000)
    (check-eq 25 (lle-read32 1 (+ arm9-log #x14)) #x00200000)

    ;; Verify FIPS-197 / NIST SP 800-38A F.2.1 AES-128-CBC ciphertext in shared FCRAM bit-for-bit (all 8 words)
    (check-eq 26 (lle-read32 0 (+ fcram-buf #x00)) #x7649ABAC)
    (check-eq 27 (lle-read32 0 (+ fcram-buf #x04)) #x8119B246)
    (check-eq 28 (lle-read32 0 (+ fcram-buf #x08)) #xCEE98E9B)
    (check-eq 29 (lle-read32 0 (+ fcram-buf #x0C)) #x12E9197D)
    (check-eq 30 (lle-read32 0 (+ fcram-buf #x10)) #x5086CB9B)
    (check-eq 31 (lle-read32 0 (+ fcram-buf #x14)) #x507219EE)
    (check-eq 32 (lle-read32 0 (+ fcram-buf #x18)) #x95DB113A)
    (check-eq 33 (lle-read32 0 (+ fcram-buf #x1C)) #x917678B2)

    ;; Verify FIPS-180-4 SHA-256 digest in shared FCRAM bit-for-bit (all 8 words)
    (check-eq 34 (lle-read32 0 (+ fcram-buf #x20)) #x0C9230B2)
    (check-eq 35 (lle-read32 0 (+ fcram-buf #x24)) #x869B3671)
    (check-eq 36 (lle-read32 0 (+ fcram-buf #x28)) #x0FE9DCAB)
    (check-eq 37 (lle-read32 0 (+ fcram-buf #x2C)) #xD9CB7088)
    (check-eq 38 (lle-read32 0 (+ fcram-buf #x30)) #xD6F36C74)
    (check-eq 39 (lle-read32 0 (+ fcram-buf #x34)) #xFDD97D63)
    (check-eq 40 (lle-read32 0 (+ fcram-buf #x38)) #x85614E4B)
    (check-eq 41 (lle-read32 0 (+ fcram-buf #x3C)) #x49FF02E6)

    ;; Verify zero faults and zero unmapped accesses across the entire live dual-CPU run
    (check-eq 42 *lle-fault* 0)
    (check-eq 43 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-dualcpu-pxi-aes-sha-gic-batch86)
  (when (/= *fail* 0)
    (error "ctr_lle_live_dualcpu_pxi_aes_sha_gic_batch86 failed"))
  (say 0 "ctr_lle_live_dualcpu_pxi_aes_sha_gic_batch86: PASS")
  nil)

(main)
