;;;; live_dualcpu_ndma_cdma_rsa_dsp_batch87.lisp - 3DS (CTR) LLE Batch 87:
;;;;   Live Dual-CPU ARM11 MPCore + ARM946E-S + CEVA XpertTeak DSP Hardware Integration via lle-step:
;;;;   - Live ARM946E-S: wakes from WFI on PXI_SYNC11 IRQ9 #12, pops ARM11 PXI request token & FCRAM base,
;;;;     runs live ARM9 NDMA ch0 (#x10002000..#x1000201C) memory-to-memory copy into shared FCRAM (#x20008000) + IRQ9 #0 ack,
;;;;     runs live ARM9 hardware RSA modular exponentiation (#x1000B000: M^65537 mod N, 64-bit) + IRQ9 #22 ack,
;;;;     writes RSA output limbs to shared FCRAM (#x20008020..#x20008024),
;;;;     arms ARM9 hardware Timer 0 (TM9 #x10003000) & halts in WFI until live TM9 overflow wakes ARM9 via IRQ9 #8 + ack,
;;;;     and sends reply token + RSA result words over PXI9->11 (#x10008008) + PXI_SYNC9 -> ARM11 GIC SPI #x50 wake.
;;;;   - Live ARM11 MPCore: kicks ARM9 via PXI11->9 (#x10163000), runs live PL330 CDMA0 (#x10200000) FCRAM copy
;;;;     (#x20008100 -> #x20008120) + GIC SPI #x40 ack, exchanges live command/reply (#x87D5) with live CEVA XpertTeak DSP
;;;;     over APBP (#x10103000) + GIC SPI #x4A ack, waits for ARM9 PXI completion on GIC SPI #x50,
;;;;     and performs live on-CPU verification of all ARM9 NDMA + RSA + ARM11 CDMA0 + DSP APBP outputs in shared FCRAM.
;;;;   - Verifies live execution on ARM11, ARM9, and CEVA DSP, clean park & IRQ/GIC state,
;;;;     bit-for-bit NDMA/CDMA/RSA/APBP/TM9 results, *lle-fault* == 0, and *lle-unmapped* == u0.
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

(declaim (type (simple-array u8 (46)) *dsp-b87-prog*))
(defparameter *dsp-b87-prog*
  (make-array 46 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #xF010 a0)     ; read mirrored DSP_CMD0 (#x87D5)
                          (mov_2 a0l #x0030)    ; store to DMEM #x0030 (Shared WRAM #x1FF40060)
                          (mov_2 a0l #xF001)    ; echo into DSP_REP0 slot
                          (mov_5 #xF013 a0)     ; read mirrored DSP_PSEM
                          (mov_2 a0l #xF006)    ; ack all observed PSEM bits
                          (mov_10 #x0009 a0l)   ; ctl: bit 0 (post REP0) | bit 3 (consume CMD0)
                          (mov_2 a0l #xF004)
                          (mov_10 #x0004 a0l)   ; raise DSP_SEM bit 2
                          (mov_2 a0l #xF005)
                          (mov_10 #x5A5B a0l)   ; ring selective APBP doorbell #x5A5B -> GIC SPI #x4A
                          (mov_2 a0l #xF000)
                          (trap))
                        0)))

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

(defun test-live-dualcpu-ndma-cdma-rsa-dsp-batch87 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (insnsdsp-0 *lle-dsp-insns*)
        (ndma-src #x08004100)
        (ndma-dst #x20008000)
        (rsa-out  #x20008020)
        (cdma-src #x20008100)
        (cdma-dst #x20008120)
        (cdma-prog #x20008200)
        (arm9-log #x08004000)
        (arm11-log #x1FF80800)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0 insns11-0 insns9-0 insnsdsp-0)
             (type u32 ndma-src ndma-dst rsa-out cdma-src cdma-dst cdma-prog
                       arm9-log arm11-log arm9-park-pc arm11-park-pc))

    ;; Enable MPCore GIC SPIs on ARM11 Core 0: CDMA0 (#x40), CEVA DSP APBP (#x4A), PXI_SYNC9 (#x50)
    (gic-enable-core-id #x40 0)
    (gic-enable-core-id #x4A 0)
    (gic-enable-core-id #x50 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #0 (NDMA ch0), #8 (TM9 Timer 0), #12 (PXI_SYNC11), #22 (RSA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 0) (ash 1 8) (ash 1 12) (ash 1 22)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero shared FCRAM outputs and CPU result logs
    (dotimes (i 16)
      (lle-write32 0 (+ ndma-dst (* i 4)) 0)
      (lle-write32 0 (+ cdma-dst (* i 4)) 0)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))

    ;; Stage ARM9 NDMA ch0 source payload in ARM9 Internal RAM (#x08004100..#x0800410C)
    (lle-write32 1 (+ ndma-src #x00) #x87D0A001)
    (lle-write32 1 (+ ndma-src #x04) #x87D0A002)
    (lle-write32 1 (+ ndma-src #x08) #x87D0A003)
    (lle-write32 1 (+ ndma-src #x0C) #x87D0A004)

    ;; Stage ARM11 PL330 CDMA0 source payload in FCRAM (#x20008100..#x2000810C)
    (lle-write32 0 (+ cdma-src #x00) #xC0DA0001)
    (lle-write32 0 (+ cdma-src #x04) #xC0DA0002)
    (lle-write32 0 (+ cdma-src #x08) #xC0DA0003)
    (lle-write32 0 (+ cdma-src #x0C) #xC0DA0004)

    ;; Stage PL330 CDMA0 microcode at #x20008200: copy 16 bytes #x20008100 -> #x20008120 + DMASEV 0
    (let ((p cdma-prog))
      (declare (type u32 p))
      (setq p (pl330-emit-mov 0 p 0 cdma-src))   ; SAR = #x20008100
      (setq p (pl330-emit-mov 0 p 2 cdma-dst))   ; DAR = #x20008120
      (setq p (pl330-emit-mov 0 p 1 #x000D4035)) ; CCR: 4x4B inc->inc
      (setq p (pl330-emit 0 p #x04))             ; DMALD
      (setq p (pl330-emit 0 p #x08))             ; DMAST
      (setq p (pl330-emit 0 p #x34))             ; DMASEV 0 -> GIC SPI #x40
      (setq p (pl330-emit 0 p #x00))
      (setq p (pl330-emit 0 p #x00)))            ; DMAEND

    ;; Map Shared WRAM Data slot 0 (bank 0) to ARM11 at #x1FF40000 & load CEVA XpertTeak DSP program via DSP_PDATA
    (lle-write8  0 #x10140008 #x81)
    (lle-write16 0 #x10103008 #x4003) ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)      ; DSP_PADR = 0
    (dotimes (i 23)
      (let ((w (logior (aref *dsp-b87-prog* (* i 2))
                       (ash (aref *dsp-b87-prog* (+ (* i 2) 1)) 8))))
        (declare (type u16 w))
        (lle-write16 0 #x10103000 w))) ; DSP_PDATA

    ;; ---- Assemble live ARM11 Core 0 program at #x1FF80100 (literal pool #x1FF80400) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80400)

    ;; r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF80800)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)

    ;; 1) Kick ARM9 via PXI11->9 (#x10163000): send token + FCRAM base, pulse PXI_SYNC11 -> ARM9 IRQ9 #12
    (emit-lit 0 #x10163000) ; PXI11 base
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)    ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x000)    ; PXI_SYNC11 IRQ_EN (bit 31)
    (emit-lit 1 #x8700CAFE)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 0 = request token
    (emit-lit 1 ndma-dst)
    (emit-str 1 0 #x008)    ; PXI_SEND11 word 1 = shared FCRAM output base
    (emit-mov 1 #x87)
    (emit-strb 1 0 #x001)   ; PXI_SYNC11 byte 1 = sync byte #x87
    (emit-mov 1 #xA0)
    (emit-strb 1 0 #x003)   ; PXI_SYNC11 byte 3 = IRQ_EN | trigger -> ARM9 IRQ9 #12

    ;; 2) Live PL330 CDMA0 (#x10200000): copy 16 bytes #x20008100 -> #x20008120 + GIC SPI #x40 ack
    (emit-lit 4 #x10200000)
    (emit-mov 1 1)
    (emit-str 1 4 #x020)    ; CDMA0 INTEN bit 0
    (emit-lit 1 #x00A00000)
    (emit-str 1 4 #xD08)    ; DBGINST0 = DMAGO ch0
    (emit-lit 1 cdma-prog)
    (emit-str 1 4 #xD0C)    ; DBGINST1 = microcode addr
    (emit-mov 1 0)
    (emit-str 1 4 #xD04)    ; DBGCMD = 0 -> runs PL330 microcode & raises SPI #x40
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x40
    (emit-str 3 11 #x000)   ; arm11-log[0] = #x40
    (emit-mov 1 1)
    (emit-str 1 4 #x02C)    ; CDMA0 INTCLR bit 0
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 3) Live CEVA XpertTeak DSP APBP (#x10103000): send CMD0=#x87D5, PSEM=#x5, release reset, wait for SPI #x4A
    (emit-lit 4 #x10103000)
    (emit-lit 1 #x000087D5)
    (emit-strh 1 4 #x20)    ; DSP_PCOM0 = #x87D5
    (emit-mov 1 #x05)
    (emit-strh 1 4 #x10)    ; DSP_PSEM = bits 0 & 2
    (emit-lit 1 #x0000FFFB)
    (emit-strh 1 4 #x14)    ; DSP_PMASK = unmask bit 2
    (emit-lit 1 #x00000202)
    (emit-strh 1 4 #x08)    ; DSP_PCFG: release reset + REP0 IRQ enable
    (emit-wfi)              ; wait for live CEVA DSP APBP doorbell -> GIC SPI #x4A (74)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x4A
    (emit-str 3 11 #x004)   ; arm11-log[1] = #x4A
    (emit-ldrh 1 4 #x0C)    ; DSP_PSTS post-reply (REP0 + SEM pending, CMD0 cleared)
    (emit-str 1 11 #x008)   ; arm11-log[2] = DSP_PSTS
    (emit-ldrh 9 4 #x24)    ; r9 = DSP_PREP0 -> #x87D5 (clears REP0 pending)
    (emit-str 9 11 #x00C)   ; arm11-log[3] = #x87D5
    (emit-mov 1 #x04)
    (emit-strh 1 4 #x18)    ; DSP_PCLEAR bit 2 (deasserts SPI #x4A)
    (emit-str 3 10 #x010)   ; GICC_EOIR

    ;; 4) Wait for ARM9 completion over PXI_SYNC9 -> MPCore GIC SPI #x50
    (emit-wfi)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x50
    (emit-str 3 11 #x010)   ; arm11-log[4] = #x50
    (emit-str 3 10 #x010)   ; GICC_EOIR
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC11 byte 0 -> #x99
    (emit-str 2 11 #x014)   ; arm11-log[5] = #x99
    (emit-ldr 4 0 #x00C)    ; PXI_RECV11 word 0 = ack token (#x8700ACE9)
    (emit-str 4 11 #x018)   ; arm11-log[6]
    (emit-ldr 5 0 #x00C)    ; PXI_RECV11 word 1 = RSA C_hi (#x708C8D85)
    (emit-str 5 11 #x01C)   ; arm11-log[7]
    (emit-ldr 6 0 #x00C)    ; PXI_RECV11 word 2 = RSA C_lo (#xF024F097)
    (emit-str 6 11 #x020)   ; arm11-log[8]

    ;; 5) Live on-CPU verification of ARM9 NDMA + RSA + ARM11 CDMA0 + DSP APBP + PXI ack
    ;; Accumulate XOR diff into r8 -> must be 0
    (emit-lit 7 ndma-dst)
    (emit-ldr 1 7 #x000)    ; NDMA word 0
    (emit-lit 2 #x87D0A001)
    (emit-eor 8 1 2)
    (emit-ldr 1 7 #x00C)    ; NDMA word 3
    (emit-lit 2 #x87D0A004)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x020)    ; FCRAM RSA C_hi (#x20008020)
    (emit-eor 2 1 5)        ; must match PXI RSA C_hi
    (emit-orr 8 8 2)
    (emit-lit 2 #x708C8D85)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x024)    ; FCRAM RSA C_lo (#x20008024)
    (emit-eor 2 1 6)        ; must match PXI RSA C_lo
    (emit-orr 8 8 2)
    (emit-lit 2 #xF024F097)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 7 cdma-dst)
    (emit-ldr 1 7 #x000)    ; CDMA0 word 0
    (emit-lit 2 #xC0DA0001)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x00C)    ; CDMA0 word 3
    (emit-lit 2 #xC0DA0004)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 2 #x000087D5) ; DSP_PREP0 reply
    (emit-eor 1 9 2)
    (emit-orr 8 8 1)
    (emit-lit 2 #x8700ACE9) ; PXI ack token
    (emit-eor 1 4 2)
    (emit-orr 8 8 1)
    (emit-str 8 11 #x024)   ; arm11-log[9] = 0 on bit-for-bit match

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

    ;; 1) Woke from WFI on IRQ9 #12: ack IRQ9_IF, read PXI_SYNC9 byte 0, pop token & FCRAM base
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x000)   ; arm9-log[0]
    (emit-str 3 10 #x004)   ; W1C ack
    (emit-ldrb 2 0 #x000)   ; PXI_SYNC9 byte 0 -> #x87
    (emit-str 2 11 #x004)   ; arm9-log[1]
    (emit-ldr 4 0 #x00C)    ; PXI_RECV9 word 0 = #x8700CAFE
    (emit-str 4 11 #x008)   ; arm9-log[2]
    (emit-ldr 9 0 #x00C)    ; PXI_RECV9 word 1 = shared FCRAM base (#x20008000)
    (emit-str 9 11 #x00C)   ; arm9-log[3]

    ;; 2) Live ARM9 NDMA ch0 (#x10002000..#x1000201C): copy 4 words #x08004100 -> #x20008000 + IRQ9 #0 ack
    (emit-lit 4 #x10002000) ; NDMA base
    (emit-mov 1 1)
    (emit-str 1 4 #x000)    ; NDMA_GCNT = global enable
    (emit-lit 1 ndma-src)
    (emit-str 1 4 #x004)    ; NDMA0_SAD = #x08004100
    (emit-str 9 4 #x008)    ; NDMA0_DAD = #x20008000
    (emit-mov 1 4)
    (emit-str 1 4 #x00C)    ; NDMA0_TCNT = 4 words
    (emit-str 1 4 #x010)    ; NDMA0_WCNT = 4 words
    (emit-mov 1 0)
    (emit-str 1 4 #x014)    ; NDMA0_BCNT = 0
    (emit-str 1 4 #x018)    ; NDMA0_FDATA = 0
    (emit-lit 1 #xD0000000) ; ENABLE | IRQ_EN | IMMEDIATE | inc->inc -> raises IRQ9 #0
    (emit-str 1 4 #x01C)    ; NDMA0_CNT
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00000001 (bit 0)
    (emit-str 3 11 #x010)   ; arm9-log[4] = #x00000001
    (emit-str 3 10 #x004)   ; W1C ack

    ;; 3) Live ARM9 Hardware RSA (#x1000B000): M^65537 mod N (N = 0xFFFFFFFB * 0xFFFFFFC5 = 0xFFFFFFC000000127)
    ;;    M = 0x123456789ABCDEF0, e = 0x00010001 -> C = 0x708C8D85F024F097 + IRQ9 #22 ack
    (emit-lit 5 #x1000B000) ; RSA base
    (emit-mov 1 0)
    (emit-str 1 5 #x000)    ; RSA_CNT: select slot 0
    (emit-lit 1 #x00010001)
    (emit-str 1 5 #x200)    ; RSA_EXPFIFO = 65537 (sets KEY_SET & SLOTSIZE=1)
    (emit-lit 1 #xFFFFFFC0)
    (emit-str 1 5 #x4F8)    ; RSA_MOD[62] = N_hi
    (emit-lit 1 #x00000127)
    (emit-str 1 5 #x4FC)    ; RSA_MOD[63] = N_lo
    (emit-lit 1 #x12345678)
    (emit-str 1 5 #x8F8)    ; RSA_TXT[62] = M_hi
    (emit-lit 1 #x9ABCDEF0)
    (emit-str 1 5 #x8FC)    ; RSA_TXT[63] = M_lo
    (emit-mov 1 #x03)       ; START | IRQ_EN (slot 0) -> computes modexp & raises IRQ9 #22
    (emit-str 1 5 #x000)    ; RSA_CNT
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00400000 (bit 22)
    (emit-str 3 11 #x014)   ; arm9-log[5] = #x00400000
    (emit-str 3 10 #x004)   ; W1C ack
    (emit-ldr 6 5 #x8F8)    ; r6 = RSA_TXT[62] = C_hi (#x708C8D85)
    (emit-ldr 7 5 #x8FC)    ; r7 = RSA_TXT[63] = C_lo (#xF024F097)
    (emit-str 6 9 #x020)    ; store C_hi to shared FCRAM #x20008020
    (emit-str 7 9 #x024)    ; store C_lo to shared FCRAM #x20008024

    ;; 4) Live ARM9 Hardware Timer 0 (TM9 #x10003000): reload=#xFE80 (384 cycles = 3 ticks), START|IRQ_EN, WFI wake
    (emit-lit 4 #x10003000) ; TM9 base
    (emit-lit 1 #x00C0FE80) ; TM0_CNT = START|IRQ_EN|div1, TM0_RELOAD = #xFE80
    (emit-str 1 4 #x000)
    (emit-wfi)              ; halt in WFI until TM9 Timer 0 overflows -> IRQ9 #8
    (emit-lit 1 #x0000FE80) ; stop TM9 Timer 0 immediately on wake
    (emit-str 1 4 #x000)
    (emit-ldr 3 10 #x004)   ; IRQ9_IF -> #x00000100 (bit 8)
    (emit-str 3 11 #x018)   ; arm9-log[6] = #x00000100
    (emit-str 3 10 #x004)   ; W1C ack

    ;; 5) Send reply token + RSA C_hi + RSA C_lo over PXI9->11 and pulse PXI_SYNC9 -> GIC SPI #x50
    (emit-lit 1 #x8700ACE9)
    (emit-str 1 0 #x008)    ; PXI_SEND9 word 0 = ack token
    (emit-str 6 0 #x008)    ; PXI_SEND9 word 1 = RSA C_hi
    (emit-str 7 0 #x008)    ; PXI_SEND9 word 2 = RSA C_lo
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

    ;; Step live dual-CPU + CEVA DSP loop until full NDMA + CDMA0 + RSA + TM9 + APBP + PXI handshake completes
    (dotimes (i 400) (lle-step))

    ;; Verify ARM11, ARM9, and CEVA DSP executed live code and parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (if (> *lle-dsp-insns* insnsdsp-0) 1 0) 1)
    (check-eq 4  (arm-pc *arm11-0*) arm11-park-pc)
    (check-eq 5  (arm-pc *arm9*) arm9-park-pc)
    (check-eq 6  (arm-halted *arm11-0*) 0)
    (check-eq 7  (arm-halted *arm9*) 0)
    (check-eq 8  (ceva-stop *dsp*) 1)
    (check-eq 9  (arm-irq-line *arm11-0*) 0)
    (check-eq 10 (arm-irq-line *arm9*) 0)
    (check-eq 11 (lle-read32 1 #x10001004) 0)
    (check-eq 12 (lle-read32 0 #x17E0010C) 1023)

    ;; Verify ARM11 Core 0 log (CDMA0 #x40, DSP APBP #x4A, PSTS, REP0 #x87D5, PXI #x50, sync #x99, reply FIFO, diff==0)
    (check-eq 13 (lle-read32 0 (+ arm11-log #x00)) #x00000040)
    (check-eq 14 (lle-read32 0 (+ arm11-log #x04)) #x0000004A)
    (check-eq 15 (logand (lle-read32 0 (+ arm11-log #x08)) #x2500) #x0500)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x0C)) #x000087D5)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x10)) #x00000050)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x14)) #x00000099)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x18)) #x8700ACE9)
    (check-eq 20 (lle-read32 0 (+ arm11-log #x1C)) #x708C8D85)
    (check-eq 21 (lle-read32 0 (+ arm11-log #x20)) #xF024F097)
    (check-eq 22 (lle-read32 0 (+ arm11-log #x24)) #x00000000)

    ;; Verify CEVA DSP DMEM mirror in Shared WRAM (#x1FF40060) holds #x87D5
    (check-eq 23 (lle-read16 0 #x1FF40060) #x87D5)

    ;; Verify ARM946E-S log (PXI IRQ9 #12, sync #x87, token, FCRAM addr, NDMA IRQ9 #0, RSA IRQ9 #22, TM9 IRQ9 #8)
    (check-eq 24 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 25 (lle-read32 1 (+ arm9-log #x04)) #x00000087)
    (check-eq 26 (lle-read32 1 (+ arm9-log #x08)) #x8700CAFE)
    (check-eq 27 (lle-read32 1 (+ arm9-log #x0C)) ndma-dst)
    (check-eq 28 (lle-read32 1 (+ arm9-log #x10)) #x00000001)
    (check-eq 29 (lle-read32 1 (+ arm9-log #x14)) #x00400000)
    (check-eq 30 (lle-read32 1 (+ arm9-log #x18)) #x00000100)

    ;; Verify ARM9 NDMA ch0 exact payload in shared FCRAM (#x20008000..#x2000800C)
    (check-eq 31 (lle-read32 0 (+ ndma-dst #x00)) #x87D0A001)
    (check-eq 32 (lle-read32 0 (+ ndma-dst #x04)) #x87D0A002)
    (check-eq 33 (lle-read32 0 (+ ndma-dst #x08)) #x87D0A003)
    (check-eq 34 (lle-read32 0 (+ ndma-dst #x0C)) #x87D0A004)

    ;; Verify ARM9 RSA exact modular exponentiation result in shared FCRAM (#x20008020..#x20008024)
    (check-eq 35 (lle-read32 0 (+ rsa-out #x00)) #x708C8D85)
    (check-eq 36 (lle-read32 0 (+ rsa-out #x04)) #xF024F097)
    (check-eq 37 (lle-read32 1 #x1000B8F0) 0)
    (check-eq 38 (lle-read32 1 #x1000B8F4) 0)

    ;; Verify ARM11 PL330 CDMA0 exact payload in FCRAM (#x20008120..#x2000812C)
    (check-eq 39 (lle-read32 0 (+ cdma-dst #x00)) #xC0DA0001)
    (check-eq 40 (lle-read32 0 (+ cdma-dst #x04)) #xC0DA0002)
    (check-eq 41 (lle-read32 0 (+ cdma-dst #x08)) #xC0DA0003)
    (check-eq 42 (lle-read32 0 (+ cdma-dst #x0C)) #xC0DA0004)

    ;; Verify zero faults and zero unmapped accesses across the entire live dual-CPU + DSP run
    (check-eq 43 *lle-fault* 0)
    (check-eq 44 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-dualcpu-ndma-cdma-rsa-dsp-batch87)
  (when (/= *fail* 0)
    (error "ctr_lle_live_dualcpu_ndma_cdma_rsa_dsp_batch87 failed"))
  (say 0 "ctr_lle_live_dualcpu_ndma_cdma_rsa_dsp_batch87: PASS")
  nil)

(main)
