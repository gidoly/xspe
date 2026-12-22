;;;; live_triplecpu_hw_grand_milestone_batch90.lisp - 3DS (CTR) LLE Grand Milestone Batch 90:
;;;;   Unified Live Triple-CPU ARM11 MPCore + ARM946E-S + CEVA XpertTeak DSP Hardware LLE Milestone
;;;;   combining Batches 86-89 in ONE live lle-step execution:
;;;;   - Live ARM11 MPCore:
;;;;     1) Display & VBlank (B89): configures LCD0/LCD1 (#x10202000) backlight & color fill and PDC0/PDC1
;;;;        (#x10400400/#x10400500) framebuffers, LUT auto-increment, and VBlank IRQ unmask; halts in WFI
;;;;        until live VBlank (pdc-on-vblank -> GIC SPI #x2A/#x2B) wakes ARM11, acks both PDC VBlank IRQs.
;;;;     2) GPU PSC0 (B86): executes PICA200 External Register MemoryFill (#x10400010..#x1040001C) -> VRAM
;;;;        (#x185FFE00) + GIC SPI #x2C ack.
;;;;     3) Media/Audio/Config (B89): executes Y2R (#x10102000) hardware YUV->RGB RGBA8888 conversion + GIC SPI #x4B ack,
;;;;        CSND (#x10103400/#x10103800) Ch0 PCM16 stereo playback + Cap0 Left / Cap1 Right captures,
;;;;        and CFG11/PDN (#x10140FFC/#x10141200..#x10141300) + New3DS PDN_LGR_SOCMODE (0->5) GIC SPI #x59 ack.
;;;;     4) Peripherals (B88): executes I2C1 (#x10144000) MCU (#x4A) FW/battery/RTC/free RAM + GIC SPI #x55 ack,
;;;;        NSPI1 (#x10142000) NVRAM RDID (#x00124020) + GIC SPI #x58 ack + CODEC reg 5 (#xA7) + NSPI2 (#x10143000) FIFO,
;;;;        HID_PAD (#x10146000) + HID_PADIRQ AND-mode GIC SPI #x68 ack, and GPIO (#x10147000) bank 1/2.
;;;;     5) PXI Kick + DMA + Live Teak DSP (B86/B87): kicks ARM9 via PXI11->9 (#x10163000) -> ARM9 IRQ9 #12,
;;;;        runs PL330 CDMA0 (#x10200000) FCRAM copy + GIC SPI #x40 ack, exchanges live APBP command/reply (#x90D5)
;;;;        with live CEVA XpertTeak DSP (#x10103000) + WFI wake on GIC SPI #x4A, waits in WFI for ARM9 completion
;;;;        on GIC SPI #x50, pops 5-word PXI reply, and runs live on-CPU XOR verification over all subsystems (diff == 0).
;;;;   - Live ARM946E-S:
;;;;     Wakes from WFI on PXI_SYNC11 IRQ9 #12, pops token & shared FCRAM base (#x20008000), runs:
;;;;     1) Crypto (B86): AES-128-CBC (NIST SP 800-38A F.2.1, 2 blocks) + IRQ9 #15 ack & SHA-256 (FIPS-180-4) + IRQ9 #21 ack.
;;;;     2) DMA + RSA (B87): NDMA ch0 (#x10002000) + IRQ9 #0 ack & RSA modular exponentiation (#x1000B000) + IRQ9 #22 ack.
;;;;     3) Storage (B88): TMIO0 (#x10006000) SD CMD2 (CID) + SD CMD17 LBA 2 DATA32 FIFO + eMMC CMD2 + IRQ9 #16 acks.
;;;;     4) Config/OTP/PRNG (B89): OTP read (#x10012000), CFG9_CARDPOWER (1->2), CFG9_EXTMEMCNT9 + N3DS ext WRAM
;;;;        (#x08100000), CFG9_BOOTENV/UNITINFO, PRNG (#x10011000) x2, and CFG9_SYSPROT9 OTP lock.
;;;;     5) Timer + Reply (B87/B86): TM9 Timer 0 (#x10003000) WFI wake on IRQ9 #8 + ack, then sends 5-word summary reply
;;;;        over PXI9->11 (#x10008008) + PXI_SYNC9 -> wakes ARM11 Core 0 on GIC SPI #x50.
;;;;   - Verifies live execution on ARM11, ARM9, and CEVA XpertTeak DSP, clean park & IRQ/GIC state,
;;;;     exact hardware outputs across all subsystems, *lle-fault* == 0, and *lle-unmapped* == u0.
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

(declaim (type (simple-array u8 (46)) *dsp-b90-prog*))
(defparameter *dsp-b90-prog*
  (make-array 46 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #xF010 a0)     ; read mirrored DSP_CMD0 (#x90D5)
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

(defun test-live-triplecpu-hw-grand-milestone-batch90 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (insnsdsp-0 *lle-dsp-insns*)
        (fcram-base #x20008000)
        (ndma-src   #x08004100)
        (ndma-dst   #x20008040)
        (cdma-src   #x20008100)
        (cdma-dst   #x20008120)
        (cdma-prog  #x20008200)
        (csnd-src   #x20009000)
        (csnd-capl  #x20009100)
        (csnd-capr  #x20009120)
        (vram-dst   #x185FFE00)
        (arm9-log   #x08004000)
        (arm11-log  #x1FF81000)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0 insns11-0 insns9-0 insnsdsp-0)
             (type u32 fcram-base ndma-src ndma-dst cdma-src cdma-dst cdma-prog
                       csnd-src csnd-capl csnd-capr vram-dst
                       arm9-log arm11-log arm9-park-pc arm11-park-pc))

    ;; Enable all 11 MPCore GIC SPIs on ARM11 Core 0:
    ;;   PDC0 (#x2A), PDC1 (#x2B), PSC0 (#x2C), CDMA0 (#x40), DSP APBP (#x4A), Y2R (#x4B),
    ;;   PXI_SYNC9 (#x50), I2C1/MCU (#x55), NSPI1 (#x58), PDN_LGR_SOCMODE (#x59), HID_PADIRQ (#x68)
    (gic-enable-core-id #x2A 0)
    (gic-enable-core-id #x2B 0)
    (gic-enable-core-id #x2C 0)
    (gic-enable-core-id #x40 0)
    (gic-enable-core-id #x4A 0)
    (gic-enable-core-id #x4B 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x55 0)
    (gic-enable-core-id #x58 0)
    (gic-enable-core-id #x59 0)
    (gic-enable-core-id #x68 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable all 7 IRQ9 sources:
    ;;   #0 (NDMA0), #8 (TM9 Timer 0), #12 (PXI_SYNC11), #15 (AES), #16 (TMIO0), #21 (SHA), #22 (RSA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000
                 (logior (ash 1 0) (ash 1 8) (ash 1 12) (ash 1 15) (ash 1 16) (ash 1 21) (ash 1 22)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero shared FCRAM regions, VRAM target, CSND buffers, and CPU result logs
    (dotimes (i 48)
      (lle-write32 0 (+ fcram-base (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))
    (dotimes (i 32)
      (lle-write32 1 (+ arm9-log (* i 4)) 0))
    (dotimes (i 16)
      (lle-write32 0 (+ cdma-dst (* i 4)) 0)
      (lle-write32 0 (+ csnd-src (* i 4)) 0)
      (lle-write32 0 (+ csnd-capl (* i 4)) 0))
    (dotimes (i 8)
      (lle-write32 0 (+ vram-dst (* i 4)) 0))

    ;; Stage ARM9 NDMA ch0 source payload in ARM9 Internal RAM (#x08004100..#x0800410C)
    (lle-write32 1 (+ ndma-src #x00) #x90D0A001)
    (lle-write32 1 (+ ndma-src #x04) #x90D0A002)
    (lle-write32 1 (+ ndma-src #x08) #x90D0A003)
    (lle-write32 1 (+ ndma-src #x0C) #x90D0A004)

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
      (let ((w (logior (aref *dsp-b90-prog* (* i 2))
                       (ash (aref *dsp-b90-prog* (+ (* i 2) 1)) 8))))
        (declare (type u16 w))
        (lle-write16 0 #x10103000 w)))

    ;; Seed TMIO0 SD card image sector 2 (byte offset #x400) with 4 known 32-bit words
    (tmio-sd-clear)
    (sd-write-word #x400 #x53443930) ; "SD90"
    (sd-write-word #x404 #x11223344)
    (sd-write-word #x408 #x55667788)
    (sd-write-word #x40C #xCAFE9001)
    (tmio-sd-set-inserted 1)

    ;; Seed MCU RTC epoch = 12:34:45 UTC (BCD seconds #x45 at MCU reg #x30)
    (rtc-set-epoch *rtc* (+ (* 12 3600) (* 34 60) 45))

    ;; Inject host HID button state (bits 0, 2, 10 -> active-low HID_PAD = #x0BFA) & GPIO bank 1 bit 0 = 1
    (hid-set-buttons #x0405)
    (gpio-set-input 1 0 1)

    ;; Seed OTP fuse memory (mapped read-only to ARM9 at #x10012000..#x100120FF)
    (mem-write 32 (+ +otp+ #x00) #x4F545039 :le) ; "OTP9"
    (mem-write 32 (+ +otp+ #x04) #x33445390 :le)

    ;; ---- Assemble live ARM11 Core 0 program at #x1FF80100 (literal pool #x1FF80A00) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80A00)

    ;; r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF81000)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)

    ;; 1) Live LCD0/LCD1 (#x10202000) + PDC0/PDC1 (#x10400400/#x10400500) + VBlank WFI (B89)
    (emit-lit 4 #x10202000)
    (emit-mov 1 #x40)
    (emit-str 1 4 #x240)    ; LCD0_BL_LVL = #x40
    (emit-lit 1 #x01AABBCC)
    (emit-str 1 4 #x204)    ; LCD0_FILL
    (emit-mov 1 #x28)
    (emit-str 1 4 #xA40)    ; LCD1_BL_LVL = #x28
    (emit-lit 1 #x01112233)
    (emit-str 1 4 #xA04)    ; LCD1_FILL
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
    (emit-str 1 4 #x070)    ; PDC0_FB_FMT = RGB888
    (emit-lit 1 #x000002D0) ; stride 720
    (emit-str 1 4 #x090)    ; PDC0_FB_STEP
    (emit-mov 1 #x01)
    (emit-str 1 4 #x078)    ; PDC0_SEL = 1 (A1 -> #x18100000)
    (emit-mov 1 #x00)
    (emit-str 1 4 #x080)    ; PDC0_LUT_IDX = 0
    (emit-lit 1 #x00123456)
    (emit-str 1 4 #x084)    ; LUT[0]
    (emit-lit 1 #x00ABCDEF)
    (emit-str 1 4 #x084)    ; LUT[1]
    (emit-mov 1 #x01)
    (emit-str 1 4 #x080)    ; PDC0_LUT_IDX = 1
    (emit-ldr 1 4 #x084)    ; read LUT[1] -> #x00ABCDEF
    (emit-str 1 11 #x008)   ; arm11-log[2]
    (emit-lit 1 #x00000500) ; unmask VBlank (bit 1)
    (emit-str 1 4 #x074)    ; PDC0_INT
    (emit-lit 1 #x014000F0) ; 320x240
    (emit-str 1 4 #x15C)    ; PDC1_FB_SIZE
    (emit-lit 1 #x18200000)
    (emit-str 1 4 #x168)    ; PDC1_FB_A0
    (emit-mov 1 #x02)
    (emit-str 1 4 #x170)    ; PDC1_FB_FMT = RGB565
    (emit-lit 1 #x000001E0) ; stride 480
    (emit-str 1 4 #x190)    ; PDC1_FB_STEP
    (emit-lit 1 #x00000500)
    (emit-str 1 4 #x174)    ; PDC1_INT

    ;; Halt in WFI until live VBlank pulse raises PDC0 (#x2A) & PDC1 (#x2B)
    (emit-wfi)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2A
    (emit-str 3 11 #x00C)   ; arm11-log[3] = #x2A
    (emit-ldr 1 4 #x078)    ; PDC0_SEL -> #x00020011
    (emit-str 1 11 #x010)   ; arm11-log[4]
    (emit-lit 1 #x00020001) ; clear VBlank stat bit 17, keep sel=1
    (emit-str 1 4 #x078)
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x2A)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2B
    (emit-str 3 11 #x014)   ; arm11-log[5] = #x2B
    (emit-ldr 1 4 #x178)    ; PDC1_SEL -> #x00020000
    (emit-str 1 11 #x018)   ; arm11-log[6]
    (emit-lit 1 #x00020000) ; clear VBlank stat bit 17
    (emit-str 1 4 #x178)
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x2B)

    ;; 2) Live PICA200 External Register MemoryFill PSC0 (#x10400010..#x1040001C) + GIC SPI #x2C (B86)
    (emit-lit 4 #x10400000)
    (emit-lit 1 (ash vram-dst -3))
    (emit-str 1 4 #x010)    ; PSC0_START
    (emit-lit 1 (ash (+ vram-dst #x20) -3))
    (emit-str 1 4 #x014)    ; PSC0_END
    (emit-lit 1 #xB900C0DE)
    (emit-str 1 4 #x018)    ; PSC0_VAL
    (emit-lit 1 #x00000201) ; 32-bit fill + trigger -> SPI #x2C
    (emit-str 1 4 #x01C)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x2C
    (emit-str 3 11 #x01C)   ; arm11-log[7] = #x2C
    (emit-mov 1 0)
    (emit-str 1 4 #x01C)    ; ack PSC0
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x2C)

    ;; 3) Live Y2R (#x10102000) hardware YUV->RGB RGBA8888 conversion + GIC SPI #x4B (B89)
    (emit-lit 4 #x10102000)
    (emit-lit 1 #x00020001)
    (emit-str 1 4 #x004)    ; Y2R_DIM = 2x1
    (emit-mov 1 #xFF)
    (emit-str 1 4 #x008)    ; Y2R_ALPHA = #xFF
    (emit-lit 1 #x00000100) ; c0 = c1 = c4 = #x0100
    (emit-str 1 4 #x010)
    (emit-str 1 4 #x014)
    (emit-str 1 4 #x020)
    (emit-mov 1 #x64) (emit-str 1 4 #x030) ; Pixel 0: Y=100, U=32, V=64 -> #xA46484FF
    (emit-mov 1 #x20) (emit-str 1 4 #x034)
    (emit-mov 1 #x40) (emit-str 1 4 #x038)
    (emit-mov 1 #xC8) (emit-str 1 4 #x030) ; Pixel 1: Y=200, U=100, V=20 -> #xDCC8FFFF
    (emit-mov 1 #x64) (emit-str 1 4 #x034)
    (emit-mov 1 #x14) (emit-str 1 4 #x038)
    (emit-lit 1 #xA0000000) ; START | IRQ_EN | RGBA8888 -> SPI #x4B
    (emit-str 1 4 #x000)
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x4B
    (emit-str 3 11 #x020)   ; arm11-log[8] = #x4B
    (emit-ldr 1 4 #x000)    ; Y2R_CNT -> #x60000000
    (emit-str 1 11 #x024)   ; arm11-log[9]
    (emit-lit 1 #x20000000) ; clear IRQ_FLAG -> deassert SPI #x4B
    (emit-str 1 4 #x000)
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x4B)
    (emit-ldr 1 4 #x040)    ; pixel 0 = #xA46484FF
    (emit-str 1 11 #x028)   ; arm11-log[10]
    (emit-ldr 2 4 #x040)    ; pixel 1 = #xDCC8FFFF
    (emit-str 2 11 #x02C)   ; arm11-log[11]

    ;; 4) Live CSND (#x10103400/#x10103800) Ch0 PCM16 playback + stereo Cap0/Cap1 capture (B89)
    (emit-lit 4 csnd-src)
    (emit-lit 1 #x20001000)
    (emit-str 1 4 #x000)
    (emit-lit 1 #xFC00F800)
    (emit-str 1 4 #x004)
    (emit-lit 4 #x10103400)
    (emit-lit 1 #x40008000)
    (emit-str 1 4 #x004)    ; CH0_VOL (L=1.0, R=0.5)
    (emit-lit 1 csnd-src)
    (emit-str 1 4 #x008)    ; CH0_SAD
    (emit-mov 1 #x08)
    (emit-str 1 4 #x00C)    ; CH0_SIZE = 8
    (emit-lit 1 #x80001800) ; START | PCM16 | one-shot
    (emit-str 1 4 #x000)
    (emit-lit 4 #x10103800) ; Cap0 (Left) & Cap1 (Right)
    (emit-lit 1 csnd-capl)
    (emit-str 1 4 #x004)
    (emit-mov 1 #x08)
    (emit-str 1 4 #x008)
    (emit-lit 1 #x80000000)
    (emit-str 1 4 #x000)    ; CAP0_CNT
    (emit-lit 1 csnd-capr)
    (emit-str 1 4 #x014)
    (emit-mov 1 #x08)
    (emit-str 1 4 #x018)
    (emit-lit 1 #x80000000)
    (emit-str 1 4 #x010)    ; CAP1_CNT
    (emit-ldr 1 4 #x000)    ; CAP0_CNT readback -> 0
    (emit-str 1 11 #x030)   ; arm11-log[12]
    (emit-lit 4 #x10103400)
    (emit-lit 1 #x00001800) ; stop Ch0
    (emit-str 1 4 #x000)
    (emit-lit 4 csnd-capl)
    (emit-ldr 1 4 #x000) (emit-str 1 11 #x034) ; arm11-log[13] = #x20001000
    (emit-ldr 1 4 #x004) (emit-str 1 11 #x038) ; arm11-log[14] = #xFC00F800
    (emit-ldr 1 4 #x020) (emit-str 1 11 #x03C) ; arm11-log[15] = #x10000800
    (emit-ldr 1 4 #x024) (emit-str 1 11 #x040) ; arm11-log[16] = #xFE00FC00

    ;; 5) Live CFG11/PDN (#x10140FFC/#x10141200..#x10141300) + PDN_LGR_SOCMODE SPI #x59 (B89)
    (emit-lit 4 #x10140FFC)
    (emit-ldr 1 4 #x000)    ; CFG11_SOCINFO = 7
    (emit-str 1 11 #x044)   ; arm11-log[17]
    (emit-lit 4 #x10141200)
    (emit-mov 1 #x07) (emit-str 1 4 #x000) ; PDN_GPU_CNT = 7
    (emit-mov 1 #x03) (emit-str 1 4 #x020) ; PDN_I2S_CNT = 3
    (emit-mov 1 #x01) (emit-str 1 4 #x024) ; PDN_CAMERA_CNT = 1
    (emit-ldr 1 4 #x000)
    (emit-str 1 11 #x048)   ; arm11-log[18] = 7
    (emit-mov 1 #x05)
    (emit-str 1 4 #x100)    ; PDN_LGR_SOCMODE = 5 -> SPI #x59
    (emit-ldr 3 10 #x00C)   ; GICC_IAR -> #x59
    (emit-str 3 11 #x04C)   ; arm11-log[19] = #x59
    (emit-ldr 1 4 #x100)
    (emit-str 1 11 #x050)   ; arm11-log[20] = 5
    (emit-str 3 10 #x010)   ; GICC_EOIR (#x59)

    ;; 6) Live I2C1 (#x10144000) MCU (#x4A) FW/battery/RTC/free RAM + GIC SPI #x55 (B88)
    (emit-lit 4 #x10144000)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008000) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0) (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00) (emit-str 1 11 #x058) ; arm11-log[22] = FW major #x01
    (emit-mov 1 #xE1) (emit-strb 1 4 #x01)     ; IRQ_EN|DIR_READ|STOP -> SPI #x55
    (emit-ldrb 2 4 #x00) (emit-str 2 11 #x05C) ; arm11-log[23] = FW minor #x00
    (emit-ldr 3 10 #x00C) (emit-str 3 11 #x054) ; arm11-log[21] = #x55
    (emit-str 3 10 #x010)
    ;; Battery % (#x0B = #x50) & voltage (#x0D = #x26)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000800B) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0) (emit-strb 1 4 #x01) (emit-ldrb 1 4 #x00) (emit-str 1 11 #x060) ; arm11-log[24] = #x50
    (emit-mov 1 #xB0) (emit-strb 1 4 #x01) (emit-ldrb 1 4 #x00)
    (emit-mov 1 #xA1) (emit-strb 1 4 #x01) (emit-ldrb 1 4 #x00) (emit-str 1 11 #x064) ; arm11-log[25] = #x26
    ;; RTC seconds (#x30 = #x45)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008030) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xA1) (emit-strb 1 4 #x01) (emit-ldrb 1 4 #x00) (emit-str 1 11 #x068) ; arm11-log[26] = #x45
    ;; MCU free RAM (#x7F = #x90) write & readback
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000807F) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008190) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000807F) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xA1) (emit-strb 1 4 #x01) (emit-ldrb 1 4 #x00) (emit-str 1 11 #x06C) ; arm11-log[27] = #x90

    ;; 7) Live NSPI1 (#x10142000) NVRAM RDID + SPI #x58, CODEC reg 5, NSPI2 (#x10143000) FIFO (B88)
    (emit-lit 4 #x10142000)
    (emit-lit 1 #x0000A040) (emit-str 1 4 #x000) ; NVRAM write -> SPI #x58
    (emit-ldr 3 10 #x00C) (emit-str 3 11 #x070)  ; arm11-log[28] = #x58
    (emit-mov 1 1) (emit-str 1 4 #x01C)          ; W1C NSPI1 INT_STAT
    (emit-str 3 10 #x010)
    (emit-mov 1 #x9F) (emit-strb 1 4 #x00C)      ; RDID
    (emit-mov 1 1) (emit-str 1 4 #x004)          ; CS deassert
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #x074)   ; arm11-log[29] = #x00124020
    (emit-mov 1 #x0F) (emit-str 1 4 #x018)       ; mask NSPI1 IRQ
    (emit-mov 1 2) (emit-str 1 4 #x008)          ; BLKLEN = 2
    (emit-lit 1 #x0000A000) (emit-str 1 4 #x000) ; dev=0 CODEC write
    (emit-lit 1 #x0000A70A) (emit-strh 1 4 #x00C)
    (emit-mov 1 1) (emit-str 1 4 #x004)
    (emit-mov 1 1) (emit-str 1 4 #x008)          ; BLKLEN = 1
    (emit-lit 1 #x00008000) (emit-str 1 4 #x000) ; dev=0 CODEC read
    (emit-mov 1 #x0B) (emit-strb 1 4 #x00C)
    (emit-mov 1 1) (emit-str 1 4 #x004)
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #x078)   ; arm11-log[30] = #xA7
    (emit-mov 1 #x0F) (emit-str 1 4 #x01C)       ; W1C NSPI1 INT_STAT
    (emit-lit 4 #x10143000)
    (emit-lit 1 #x501290CC) (emit-str 1 4 #x00C)
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #x07C)   ; arm11-log[31] = #x501290CC

    ;; 8) Live HID_PAD (#x10146000) + HID_PADIRQ SPI #x68 & GPIO (#x10147000) (B88)
    (emit-lit 4 #x10146000)
    (emit-ldrh 1 4 #x00) (emit-str 1 11 #x084)   ; arm11-log[33] = #x0BFA
    (emit-lit 1 #x0000C405) (emit-strh 1 4 #x02) ; HID_PADIRQ -> SPI #x68
    (emit-ldr 3 10 #x00C) (emit-str 3 11 #x080)  ; arm11-log[32] = #x68
    (emit-mov 1 0) (emit-strh 1 4 #x02)          ; clear HID_PADIRQ
    (emit-str 3 10 #x010)
    (emit-lit 4 #x10147000)
    (emit-ldrh 1 4 #x10) (emit-str 1 11 #x088)   ; arm11-log[34] = #x0001
    (emit-lit 1 #x55AA1357) (emit-str 1 4 #x20)
    (emit-ldr 2 4 #x20) (emit-str 2 11 #x08C)    ; arm11-log[35] = #x55AA1357

    ;; 9) Kick ARM9 via PXI11->9 (#x10163000) -> wakes ARM9 on IRQ9 #12 (B86-B89)
    (emit-lit 0 #x10163000)
    (emit-lit 1 #x00008000) (emit-str 1 0 #x004) ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x80000000) (emit-str 1 0 #x000) ; PXI_SYNC11 IRQ_EN
    (emit-lit 1 #x9000CAFE) (emit-str 1 0 #x008) ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram-base) (emit-str 1 0 #x008) ; PXI_SEND11 word 1 = shared FCRAM base
    (emit-mov 1 #x90) (emit-strb 1 0 #x001)      ; PXI_SYNC11 byte 1 = #x90
    (emit-mov 1 #xA0) (emit-strb 1 0 #x003)      ; PXI_SYNC11 byte 3 = IRQ_EN | trigger -> ARM9 IRQ9 #12

    ;; 10) Concurrent while ARM9 runs: PL330 CDMA0 (#x10200000) + SPI #x40 (B87)
    (emit-lit 4 #x10200000)
    (emit-mov 1 1) (emit-str 1 4 #x020)          ; INTEN bit 0
    (emit-lit 1 #x00A00000) (emit-str 1 4 #xD08) ; DBGINST0 = DMAGO ch0
    (emit-lit 1 cdma-prog)  (emit-str 1 4 #xD0C) ; DBGINST1 = microcode addr
    (emit-mov 1 0) (emit-str 1 4 #xD04)          ; DBGCMD -> SPI #x40
    (emit-ldr 3 10 #x00C) (emit-str 3 11 #x090)  ; arm11-log[36] = #x40
    (emit-mov 1 1) (emit-str 1 4 #x02C)          ; INTCLR bit 0
    (emit-str 3 10 #x010)

    ;; 11) Concurrent Triple-CPU: live CEVA XpertTeak DSP APBP (#x10103000) + WFI SPI #x4A (B87)
    (emit-lit 4 #x10103000)
    (emit-lit 1 #x000090D5) (emit-strh 1 4 #x20) ; DSP_PCOM0 = #x90D5
    (emit-mov 1 #x05) (emit-strh 1 4 #x10)       ; DSP_PSEM = bits 0 & 2
    (emit-lit 1 #x0000FFFB) (emit-strh 1 4 #x14) ; DSP_PMASK = unmask bit 2
    (emit-lit 1 #x00000202) (emit-strh 1 4 #x08) ; DSP_PCFG: release reset + REP0 IRQ_EN
    (emit-wfi)                                   ; wake on live CEVA DSP doorbell -> SPI #x4A
    (emit-ldr 3 10 #x00C) (emit-str 3 11 #x094)  ; arm11-log[37] = #x4A
    (emit-ldrh 1 4 #x0C)  (emit-str 1 11 #x098)  ; arm11-log[38] = DSP_PSTS
    (emit-ldrh 9 4 #x24)  (emit-str 9 11 #x09C)  ; arm11-log[39] = DSP_PREP0 (#x90D5)
    (emit-mov 1 #x04) (emit-strh 1 4 #x18)       ; DSP_PCLEAR bit 2 -> deassert SPI #x4A
    (emit-str 3 10 #x010)

    ;; 12) Wait for ARM9 completion on PXI_SYNC9 -> GIC SPI #x50 & pop 5-word reply
    (emit-wfi)
    (emit-ldr 3 10 #x00C) (emit-str 3 11 #x0A0)  ; arm11-log[40] = #x50
    (emit-str 3 10 #x010)
    (emit-ldrb 2 0 #x000) (emit-str 2 11 #x0A4)  ; arm11-log[41] = sync #x9A
    (emit-ldr 4 0 #x00C)  (emit-str 4 11 #x0A8)  ; arm11-log[42] = ack #x9000ACE9
    (emit-ldr 5 0 #x00C)  (emit-str 5 11 #x0AC)  ; arm11-log[43] = SHA-256 H0 (#x0C9230B2)
    (emit-ldr 6 0 #x00C)  (emit-str 6 11 #x0B0)  ; arm11-log[44] = RSA C_hi (#x708C8D85)
    (emit-ldr 1 0 #x00C)  (emit-str 1 11 #x0B4)  ; arm11-log[45] = SD blk2 w0 (#x53443930)
    (emit-ldr 2 0 #x00C)  (emit-str 2 11 #x0B8)  ; arm11-log[46] = PRNG[0] (#x87985AA5)

    ;; 13) Live on-CPU ARM11 XOR summary check over ALL subsystems (r8 == 0 on exact match)
    (emit-mov 8 0)
    (emit-lit 7 fcram-base)
    ;; B86 AES + SHA
    (emit-ldr 1 7 #x000) (emit-lit 2 #x7649ABAC) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x010) (emit-lit 2 #x5086CB9B) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x020) (emit-eor 2 1 5) (emit-orr 8 8 2) ; matches PXI SHA-256 H0
    (emit-lit 2 #x0C9230B2) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x024) (emit-lit 2 #x869B3671) (emit-eor 1 1 2) (emit-orr 8 8 1)
    ;; B87 NDMA + RSA + CDMA0 + DSP
    (emit-ldr 1 7 #x040) (emit-lit 2 #x90D0A001) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x04C) (emit-lit 2 #x90D0A004) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x050) (emit-eor 2 1 6) (emit-orr 8 8 2) ; matches PXI RSA C_hi
    (emit-lit 2 #x708C8D85) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x054) (emit-lit 2 #xF024F097) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-lit 2 #x000090D5) (emit-eor 1 9 2) (emit-orr 8 8 1) ; DSP_PREP0
    ;; B88 TMIO0 + I2C/MCU + NSPI + HID + GPIO
    (emit-ldr 1 7 #x060) (emit-lit 2 #x53444843) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x068) (emit-lit 2 #x12345678) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x070) (emit-ldr 2 11 #x0B4) (emit-eor 2 1 2) (emit-orr 8 8 2)
    (emit-lit 2 #x53443930) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x07C) (emit-lit 2 #xCAFE9001) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 11 #x060) (emit-mov 2 #x50) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 11 #x068) (emit-mov 2 #x45) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 11 #x074) (emit-lit 2 #x00124020) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 11 #x078) (emit-mov 2 #xA7) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 11 #x084) (emit-lit 2 #x00000BFA) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 11 #x08C) (emit-lit 2 #x55AA1357) (emit-eor 1 1 2) (emit-orr 8 8 1)
    ;; B89 OTP/CFG9/PRNG + Y2R + CSND
    (emit-ldr 1 7 #x080) (emit-lit 2 #x4F545039) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x08C) (emit-lit 2 #x9E3D9001) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x098) (emit-ldr 2 11 #x0B8) (emit-eor 2 1 2) (emit-orr 8 8 2)
    (emit-lit 2 #x87985AA5) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 11 #x028) (emit-lit 2 #xA46484FF) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 11 #x03C) (emit-lit 2 #x10000800) (emit-eor 1 1 2) (emit-orr 8 8 1)
    ;; CDMA0 + PXI ack token
    (emit-lit 7 cdma-dst)
    (emit-ldr 1 7 #x000) (emit-lit 2 #xC0DA0001) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 7 #x00C) (emit-lit 2 #xC0DA0004) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-lit 2 #x9000ACE9) (emit-eor 1 4 2) (emit-orr 8 8 1)
    (emit-str 8 11 #x0BC)   ; arm11-log[47] = 0 on bit-for-bit match

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM946E-S program at #x00000100 (ITCM, literal pool #x00000800) ----
    (setq *emit-arm9* 1
          *emit-pc* #x00000100
          *emit-lit* #x00000800)

    ;; r0 = PXI9 (#x10008000), r10 = IRQ9 (#x10001000), r11 = arm9-log (#x08004000)
    (emit-lit 0 #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 arm9-log)

    ;; 1) Woke from WFI on IRQ9 #12: ack IRQ9_IF, read PXI_SYNC9 byte 0, pop token & FCRAM base
    (emit-ldr 3 10 #x004) (emit-str 3 11 #x000) (emit-str 3 10 #x004) ; arm9-log[0] = #x00001000
    (emit-ldrb 2 0 #x000) (emit-str 2 11 #x004)                       ; arm9-log[1] = #x90
    (emit-ldr 4 0 #x00C)  (emit-str 4 11 #x008)                       ; arm9-log[2] = #x9000CAFE
    (emit-ldr 9 0 #x00C)  (emit-str 9 11 #x00C)                       ; arm9-log[3] = #x20008000 (r9)

    ;; 2) Live AES-128-CBC (#x10009000, NIST SP 800-38A F.2.1, 2 blocks) + IRQ9 #15 ack (B86)
    (emit-lit 4 #x10009000)
    (emit-mov 2 #x91) (emit-strb 2 4 #x011) ; AES_KEYCNT = slot #x11 | flush
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100)
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100)
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100)
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100)
    (emit-mov 2 #x11) (emit-strb 2 4 #x010) ; AES_KEYSEL = #x11
    (emit-lit 2 #x00010203) (emit-str 2 4 #x020)
    (emit-lit 2 #x04050607) (emit-str 2 4 #x024)
    (emit-lit 2 #x08090A0B) (emit-str 2 4 #x028)
    (emit-lit 2 #x0C0D0E0F) (emit-str 2 4 #x02C)
    (emit-lit 2 #x00020000) (emit-str 2 4 #x004) ; 2 blocks
    (emit-lit 2 #xE8C00C00) (emit-str 2 4 #x000) ; START|IRQ_EN|CBC enc|IN_BE|OUT_BE|flush
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 4 #x008)
    (emit-lit 2 #x2E409F96) (emit-str 2 4 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 4 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 4 #x008)
    (emit-lit 2 #xAE2D8A57) (emit-str 2 4 #x008)
    (emit-lit 2 #x1E03AC9C) (emit-str 2 4 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 4 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 4 #x008)
    (emit-ldr 3 10 #x004) (emit-str 3 11 #x010) (emit-str 3 10 #x004) ; arm9-log[4] = #x00008000

    ;; 3) Live SHA-256 (#x1000A000, FIPS-180-4) over AES ciphertext + IRQ9 #21 ack (B86)
    (emit-lit 5 #x1000A000)
    (emit-mov 1 #x0D) (emit-str 1 5 #x000) ; INIT|IRQ_EN|OUT_BE|SHA-256
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)
      (emit-str 2 9 (* i 4))          ; FCRAM #x20008000..#x2000801C
      (emit-str 2 5 #x080))
    (emit-mov 1 #x0E) (emit-str 1 5 #x000) ; FINAL|IRQ_EN|OUT_BE|SHA-256 -> IRQ9 #21
    (emit-ldr 3 10 #x004) (emit-str 3 11 #x014) (emit-str 3 10 #x004) ; arm9-log[5] = #x00200000
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x040 (* i 4)))
      (emit-str 2 9 (+ #x020 (* i 4)))) ; FCRAM #x20008020..#x2000803C

    ;; 4) Live NDMA ch0 (#x10002000) copy #x08004100 -> #x20008040 + IRQ9 #0 ack (B87)
    (emit-lit 4 #x10002000)
    (emit-mov 1 1) (emit-str 1 4 #x000)          ; NDMA_GCNT
    (emit-lit 1 ndma-src) (emit-str 1 4 #x004)   ; NDMA0_SAD
    (emit-lit 1 ndma-dst) (emit-str 1 4 #x008)   ; NDMA0_DAD
    (emit-mov 1 4) (emit-str 1 4 #x00C)          ; TCNT
    (emit-str 1 4 #x010)                         ; WCNT
    (emit-mov 1 0) (emit-str 1 4 #x014) (emit-str 1 4 #x018)
    (emit-lit 1 #xD0000000) (emit-str 1 4 #x01C) ; ENABLE|IRQ_EN|IMMEDIATE -> IRQ9 #0
    (emit-ldr 3 10 #x004) (emit-str 3 11 #x018) (emit-str 3 10 #x004) ; arm9-log[6] = #x00000001

    ;; 5) Live RSA (#x1000B000): M^65537 mod N -> #x20008050..#x20008054 + IRQ9 #22 ack (B87)
    (emit-lit 5 #x1000B000)
    (emit-mov 1 0) (emit-str 1 5 #x000)
    (emit-lit 1 #x00010001) (emit-str 1 5 #x200)
    (emit-lit 1 #xFFFFFFC0) (emit-str 1 5 #x4F8)
    (emit-lit 1 #x00000127) (emit-str 1 5 #x4FC)
    (emit-lit 1 #x12345678) (emit-str 1 5 #x8F8)
    (emit-lit 1 #x9ABCDEF0) (emit-str 1 5 #x8FC)
    (emit-mov 1 #x03) (emit-str 1 5 #x000) ; START|IRQ_EN -> IRQ9 #22
    (emit-ldr 3 10 #x004) (emit-str 3 11 #x01C) (emit-str 3 10 #x004) ; arm9-log[7] = #x00400000
    (emit-ldr 6 5 #x8F8) (emit-str 6 9 #x050) ; C_hi (#x708C8D85)
    (emit-ldr 7 5 #x8FC) (emit-str 7 9 #x054) ; C_lo (#xF024F097)

    ;; 6) Live TMIO0 (#x10006000) SD CMD2 + SD CMD17 LBA 2 DATA32 + eMMC CMD2 + IRQ9 #16 acks (B88)
    (emit-lit 5 #x10006000)
    (emit-lit 1 #x0000FFFA) (emit-strh 1 5 #x20) (emit-strh 1 5 #x1C)
    (emit-mov 1 0) (emit-strh 1 5 #x02) (emit-str 1 5 #x004)
    (emit-mov 1 2) (emit-strh 1 5 #x00) ; SD CMD2 -> IRQ9 #16
    (emit-ldr 3 10 #x004) (emit-str 3 11 #x020) ; arm9-log[8] = #x00010000
    (emit-lit 1 #x0000FFFE) (emit-strh 1 5 #x1C)
    (emit-str 3 10 #x004)
    (emit-ldr 1 5 #x00C) (emit-str 1 9 #x060) ; SD CID w0 (#x53444843)
    (emit-ldr 1 5 #x010) (emit-str 1 9 #x064) ; SD CID w1 (#x33445300)
    ;; SD CMD17 LBA 2 via DATA32 FIFO
    (emit-mov 1 2) (emit-str 1 5 #x100)       ; SD_DATA32_CTL
    (emit-mov 1 16) (emit-str 1 5 #x104)      ; SD_DATA32_BLKLEN = 16
    (emit-mov 1 2) (emit-str 1 5 #x004)       ; LBA 2
    (emit-mov 1 17) (emit-strh 1 5 #x00)      ; CMD17 -> IRQ9 #16
    (emit-lit 1 #x0000FFFE) (emit-strh 1 5 #x1C)
    (emit-lit 3 #x00010000) (emit-str 3 10 #x004)
    (emit-ldr 1 5 #x10C) (emit-str 1 9 #x070) ; word 0 (#x53443930)
    (emit-ldr 1 5 #x10C) (emit-str 1 9 #x074) ; word 1 (#x11223344)
    (emit-ldr 1 5 #x10C) (emit-str 1 9 #x078) ; word 2 (#x55667788)
    (emit-ldr 1 5 #x10C) (emit-str 1 9 #x07C) ; word 3 (#xCAFE9001) -> DATA_END IRQ9 #16
    (emit-ldrh 1 5 #x1C) (emit-str 1 11 #x024) ; arm9-log[9] = SD_STAT0 (bit 2 set)
    (emit-ldr 3 10 #x004) (emit-str 3 11 #x028) ; arm9-log[10] = #x00010000
    (emit-lit 1 #x0000FFFA) (emit-strh 1 5 #x1C)
    (emit-str 3 10 #x004)
    ;; eMMC port 1 CMD2
    (emit-mov 1 1) (emit-strh 1 5 #x02)
    (emit-mov 1 0) (emit-str 1 5 #x004)
    (emit-mov 1 2) (emit-strh 1 5 #x00)
    (emit-ldr 1 5 #x00C) (emit-str 1 9 #x068) ; eMMC CID w0 (#x12345678)
    (emit-ldr 1 5 #x018) (emit-str 1 9 #x06C) ; eMMC CID w3 (#x44334453)
    (emit-lit 1 #x0000FFFE) (emit-strh 1 5 #x1C)
    (emit-lit 3 #x00010000) (emit-str 3 10 #x004)

    ;; 7) Live OTP + CFG9 + N3DS Ext WRAM + PRNG + SYSPROT9 lock (B89)
    (emit-lit 5 #x10012000)
    (emit-ldr 1 5 #x000) (emit-str 1 9 #x080) ; OTP w0 (#x4F545039)
    (emit-ldr 1 5 #x004) (emit-str 1 9 #x084) ; OTP w1 (#x33445390)
    (emit-lit 5 #x10000000)
    (emit-mov 1 #x01) (emit-strb 1 5 #x010) (emit-ldr 1 5 #x010) (emit-str 1 9 #x088) ; CARDPOWER = 2
    (emit-mov 1 #x01) (emit-str 1 5 #x200) ; CFG9_EXTMEMCNT9 = 1
    (emit-lit 4 #x08100000)
    (emit-lit 1 #x9E3D9001) (emit-str 1 4 #x000)
    (emit-ldr 2 4 #x000) (emit-str 2 9 #x08C) ; N3DS ext WRAM = #x9E3D9001
    (emit-lit 5 #x10010000)
    (emit-mov 1 #x07) (emit-str 1 5 #x000) (emit-ldr 1 5 #x000) (emit-str 1 9 #x090) ; BOOTENV = 7
    (emit-mov 1 #x01) (emit-str 1 5 #x010) (emit-ldr 1 5 #x010) (emit-str 1 9 #x094) ; UNITINFO = 1
    (emit-lit 5 #x10011000)
    (emit-ldr 1 5 #x000) (emit-str 1 9 #x098)  ; PRNG[0] = #x87985AA5
    (emit-ldr 1 5 #x000) (emit-str 1 11 #x02C) ; arm9-log[11] = PRNG[1] (#x155B24A3)
    (emit-lit 5 #x10000000)
    (emit-mov 1 #x02) (emit-strb 1 5 #x000) (emit-ldr 1 5 #x000) (emit-str 1 9 #x09C) ; SYSPROT9 = 2

    ;; 8) Live ARM9 Hardware Timer 0 (TM9 #x10003000): WFI wake on IRQ9 #8 + ack (B87)
    (emit-lit 4 #x10003000)
    (emit-lit 1 #x00C0FE80) (emit-str 1 4 #x000) ; START|IRQ_EN|div1, reload #xFE80
    (emit-wfi)
    (emit-lit 1 #x0000FE80) (emit-str 1 4 #x000) ; stop Timer 0
    (emit-ldr 3 10 #x004) (emit-str 3 11 #x030) (emit-str 3 10 #x004) ; arm9-log[12] = #x00000100

    ;; 9) Send 5-word summary reply over PXI9->11 and pulse PXI_SYNC9 -> ARM11 GIC SPI #x50
    (emit-lit 1 #x9000ACE9) (emit-str 1 0 #x008) ; word 0 = ack token
    (emit-ldr 1 9 #x020)    (emit-str 1 0 #x008) ; word 1 = SHA-256 H0
    (emit-ldr 1 9 #x050)    (emit-str 1 0 #x008) ; word 2 = RSA C_hi
    (emit-ldr 1 9 #x070)    (emit-str 1 0 #x008) ; word 3 = SD blk2 w0
    (emit-ldr 1 9 #x098)    (emit-str 1 0 #x008) ; word 4 = PRNG[0]
    (emit-lit 1 #xA0009A00) (emit-str 1 0 #x000) ; IRQ_EN | pulse SPI #x50 | sync byte #x9A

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

    ;; Phase 2: Complete unified live Triple-CPU execution (ARM11 + ARM9 + CEVA XpertTeak DSP)
    (dotimes (i 1200) (lle-step))

    ;; Verify all 3 CPUs executed live code and parked/stopped cleanly with zero pending IRQs
    (check-eq 3  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 4  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 5  (if (> *lle-dsp-insns* insnsdsp-0) 1 0) 1)
    (check-eq 6  (arm-pc *arm11-0*) arm11-park-pc)
    (check-eq 7  (arm-pc *arm9*) arm9-park-pc)
    (check-eq 8  (arm-halted *arm11-0*) 0)
    (check-eq 9  (arm-halted *arm9*) 0)
    (check-eq 10 (ceva-stop *dsp*) 1)
    (check-eq 11 (arm-irq-line *arm11-0*) 0)
    (check-eq 12 (arm-irq-line *arm9*) 0)
    (check-eq 13 (lle-read32 1 #x10001004) 0)
    (check-eq 14 (lle-read32 0 #x17E0010C) 1023)

    ;; Verify ARM11 Core 0 log (LCD/PDC, PSC0, Y2R, CSND, CFG11/PDN, I2C/MCU, NSPI, HID/GPIO, CDMA0, DSP, PXI, diff==0)
    (check-eq 15 (lle-read32 0 (+ arm11-log #x00)) #x01AABBCC)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x04)) #x00000028)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x08)) #x00ABCDEF)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x0C)) #x0000002A)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x10)) #x00020011)
    (check-eq 20 (lle-read32 0 (+ arm11-log #x14)) #x0000002B)
    (check-eq 21 (lle-read32 0 (+ arm11-log #x18)) #x00020000)
    (check-eq 22 (lle-read32 0 (+ arm11-log #x1C)) #x0000002C)
    (check-eq 23 (lle-read32 0 (+ arm11-log #x20)) #x0000004B)
    (check-eq 24 (lle-read32 0 (+ arm11-log #x24)) #x60000000)
    (check-eq 25 (lle-read32 0 (+ arm11-log #x28)) #xA46484FF)
    (check-eq 26 (lle-read32 0 (+ arm11-log #x2C)) #xDCC8FFFF)
    (check-eq 27 (lle-read32 0 (+ arm11-log #x30)) #x00000000)
    (check-eq 28 (lle-read32 0 (+ arm11-log #x34)) #x20001000)
    (check-eq 29 (lle-read32 0 (+ arm11-log #x38)) #xFC00F800)
    (check-eq 30 (lle-read32 0 (+ arm11-log #x3C)) #x10000800)
    (check-eq 31 (lle-read32 0 (+ arm11-log #x40)) #xFE00FC00)
    (check-eq 32 (lle-read32 0 (+ arm11-log #x44)) #x00000007)
    (check-eq 33 (lle-read32 0 (+ arm11-log #x48)) #x00000007)
    (check-eq 34 (lle-read32 0 (+ arm11-log #x4C)) #x00000059)
    (check-eq 35 (lle-read32 0 (+ arm11-log #x50)) #x00000005)
    (check-eq 36 (lle-read32 0 (+ arm11-log #x54)) #x00000055)
    (check-eq 37 (lle-read32 0 (+ arm11-log #x58)) #x00000001)
    (check-eq 38 (lle-read32 0 (+ arm11-log #x5C)) #x00000000)
    (check-eq 39 (lle-read32 0 (+ arm11-log #x60)) #x00000050)
    (check-eq 40 (lle-read32 0 (+ arm11-log #x64)) #x00000026)
    (check-eq 41 (lle-read32 0 (+ arm11-log #x68)) #x00000045)
    (check-eq 42 (lle-read32 0 (+ arm11-log #x6C)) #x00000090)
    (check-eq 43 (lle-read32 0 (+ arm11-log #x70)) #x00000058)
    (check-eq 44 (lle-read32 0 (+ arm11-log #x74)) #x00124020)
    (check-eq 45 (lle-read32 0 (+ arm11-log #x78)) #x000000A7)
    (check-eq 46 (lle-read32 0 (+ arm11-log #x7C)) #x501290CC)
    (check-eq 47 (lle-read32 0 (+ arm11-log #x80)) #x00000068)
    (check-eq 48 (lle-read32 0 (+ arm11-log #x84)) #x00000BFA)
    (check-eq 49 (lle-read32 0 (+ arm11-log #x88)) #x00000001)
    (check-eq 50 (lle-read32 0 (+ arm11-log #x8C)) #x55AA1357)
    (check-eq 51 (lle-read32 0 (+ arm11-log #x90)) #x00000040)
    (check-eq 52 (lle-read32 0 (+ arm11-log #x94)) #x0000004A)
    (check-eq 53 (logand (lle-read32 0 (+ arm11-log #x98)) #x2500) #x0500)
    (check-eq 54 (lle-read32 0 (+ arm11-log #x9C)) #x000090D5)
    (check-eq 55 (lle-read32 0 (+ arm11-log #xA0)) #x00000050)
    (check-eq 56 (lle-read32 0 (+ arm11-log #xA4)) #x0000009A)
    (check-eq 57 (lle-read32 0 (+ arm11-log #xA8)) #x9000ACE9)
    (check-eq 58 (lle-read32 0 (+ arm11-log #xAC)) #x0C9230B2)
    (check-eq 59 (lle-read32 0 (+ arm11-log #xB0)) #x708C8D85)
    (check-eq 60 (lle-read32 0 (+ arm11-log #xB4)) #x53443930)
    (check-eq 61 (lle-read32 0 (+ arm11-log #xB8)) #x87985AA5)
    (check-eq 62 (lle-read32 0 (+ arm11-log #xBC)) #x00000000)

    ;; Verify ARM946E-S log (all 7 IRQ9 sources + sync/token/FCRAM/SD_STAT0/PRNG[1])
    (check-eq 63 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 64 (lle-read32 1 (+ arm9-log #x04)) #x00000090)
    (check-eq 65 (lle-read32 1 (+ arm9-log #x08)) #x9000CAFE)
    (check-eq 66 (lle-read32 1 (+ arm9-log #x0C)) fcram-base)
    (check-eq 67 (lle-read32 1 (+ arm9-log #x10)) #x00008000)
    (check-eq 68 (lle-read32 1 (+ arm9-log #x14)) #x00200000)
    (check-eq 69 (lle-read32 1 (+ arm9-log #x18)) #x00000001)
    (check-eq 70 (lle-read32 1 (+ arm9-log #x1C)) #x00400000)
    (check-eq 71 (lle-read32 1 (+ arm9-log #x20)) #x00010000)
    (check-eq 72 (logand (lle-read32 1 (+ arm9-log #x24)) #x0004) #x0004)
    (check-eq 73 (lle-read32 1 (+ arm9-log #x28)) #x00010000)
    (check-eq 74 (lle-read32 1 (+ arm9-log #x2C)) #x155B24A3)
    (check-eq 75 (lle-read32 1 (+ arm9-log #x30)) #x00000100)

    ;; Verify PSC0 VRAM fill, CEVA DSP Shared WRAM DMEM mirror, and CDMA0 output
    (check-eq 76 (lle-read32 0 (+ vram-dst #x00)) #xB900C0DE)
    (check-eq 77 (lle-read32 0 (+ vram-dst #x1C)) #xB900C0DE)
    (check-eq 78 (lle-read16 0 #x1FF40060) #x90D5)
    (check-eq 79 (lle-read32 0 (+ cdma-dst #x00)) #xC0DA0001)
    (check-eq 80 (lle-read32 0 (+ cdma-dst #x0C)) #xC0DA0004)

    ;; Verify shared FCRAM outputs from ARM9 (AES, SHA-256, NDMA, RSA, TMIO0 SD/eMMC, OTP/CFG9/PRNG)
    (check-eq 81 (lle-read32 0 (+ fcram-base #x00)) #x7649ABAC)
    (check-eq 82 (lle-read32 0 (+ fcram-base #x10)) #x5086CB9B)
    (check-eq 83 (lle-read32 0 (+ fcram-base #x1C)) #x917678B2)
    (check-eq 84 (lle-read32 0 (+ fcram-base #x20)) #x0C9230B2)
    (check-eq 85 (lle-read32 0 (+ fcram-base #x3C)) #x49FF02E6)
    (check-eq 86 (lle-read32 0 (+ fcram-base #x40)) #x90D0A001)
    (check-eq 87 (lle-read32 0 (+ fcram-base #x4C)) #x90D0A004)
    (check-eq 88 (lle-read32 0 (+ fcram-base #x50)) #x708C8D85)
    (check-eq 89 (lle-read32 0 (+ fcram-base #x54)) #xF024F097)
    (check-eq 90 (lle-read32 0 (+ fcram-base #x60)) #x53444843)
    (check-eq 91 (lle-read32 0 (+ fcram-base #x68)) #x12345678)
    (check-eq 92 (lle-read32 0 (+ fcram-base #x70)) #x53443930)
    (check-eq 93 (lle-read32 0 (+ fcram-base #x7C)) #xCAFE9001)
    (check-eq 94 (lle-read32 0 (+ fcram-base #x80)) #x4F545039)
    (check-eq 95 (lle-read32 0 (+ fcram-base #x84)) #x33445390)
    (check-eq 96 (lle-read32 0 (+ fcram-base #x88)) #x00000002)
    (check-eq 97 (lle-read32 0 (+ fcram-base #x8C)) #x9E3D9001)
    (check-eq 98 (lle-read32 0 (+ fcram-base #x90)) #x00000007)
    (check-eq 99 (lle-read32 0 (+ fcram-base #x94)) #x00000001)
    (check-eq 100 (lle-read32 0 (+ fcram-base #x98)) #x87985AA5)
    (check-eq 101 (lle-read32 0 (+ fcram-base #x9C)) #x00000002)

    ;; Verify hardware state side effects + zero faults + zero unmapped accesses
    (check-eq 102 (aref *pdc-lt1* 0) #x18100000)
    (check-eq 103 (aref *pdc-sel* 0) 1)
    (check-eq 104 *pdn-i2s-cnt* 3)
    (check-eq 105 *pdn-camera-cnt* 1)
    (check-eq 106 *cfg9-sysprot9* 2)
    (check-eq 107 *lle-fault* 0)
    (check-eq 108 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-triplecpu-hw-grand-milestone-batch90)
  (when (/= *fail* 0)
    (error "ctr_lle_live_triplecpu_hw_grand_milestone_batch90 failed"))
  (say 0 "ctr_lle_live_triplecpu_hw_grand_milestone_batch90: PASS")
  nil)

(main)
