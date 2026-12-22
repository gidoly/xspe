;;;; pxi_card_aes_gpu_smp.lisp - Unit tests for 3DS LLE Batch 17:
;;;;   - PXI ARM11->ARM9 PXI_SYNC11 bit 29 IRQ trigger (word & byte lane), disabled-FIFO PXI_RECV, & SEND_FIFO_CLEAR
;;;;   - NTRCARD/CTRCARD subword lane access on AUXSPICNT/ROMCTRL/CARDCNT/CARDSECCTRL/CARDSECSEED/BLKCNT, DRQ preserve, & IRQ deassert
;;;;   - AES START clearing stale CCM MAC_VALID, AES-CTR 128-bit counter carry, & ARM9 SHA1 NDMA IN_DMA_EN trigger
;;;;   - PICA200/GPU 16-bit & 24-bit MemoryFill (PSC0/PSC1), strided PPF TextureCopy, & invalid-scaling DisplayTransfer refusal
;;;;   - ARM11 Core 1 + ARM9 dual-core exception dispatch via lle-step with per-core *bus-master* isolation
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-spi (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (setq *bus-master* 0)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw)
                 (logior (lle-read32 0 (+ #x17E01800 tw)) (ash 1 tb)))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun ndma-ch-reg (ch off)
  (declare (type u32 ch off))
  (+ #x10002004 (* ch #x1C) off))

(defun test-pxi-sync29-and-disabled-fifo ()
  (lle-reset)
  ;; Enable ARM9 IRQ 12 (PXI_SYNC)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 12))
  ;; While PXI_SYNC9 bit 31 = 0, ARM11 bit 29 write must NOT fire ARM9 IRQ 12
  (lle-write32 0 #x10163000 #x20000000)
  (check-eq 1 (logand (lle-read32 1 #x10001004) (ash 1 12)) 0)
  (check-eq 2 (arm-irq-line *arm9*) 0)
  ;; Enable PXI_SYNC9 bit 31 -> ARM11 bit 29 (32-bit write) fires ARM9 IRQ 12
  (lle-write32 1 #x10008000 #x80000000)
  (lle-write32 0 #x10163000 #x20000000)
  (check-eq 3 (logand (lle-read32 1 #x10001004) (ash 1 12)) (ash 1 12))
  (check-eq 4 (arm-irq-line *arm9*) 1)
  (lle-write32 1 #x10001004 (ash 1 12))
  (check-eq 5 (arm-irq-line *arm9*) 0)
  ;; ARM11 bit 29 via byte lane at #x10163003 (#x20) also fires ARM9 IRQ 12
  (lle-write8 0 #x10163003 #x20)
  (check-eq 6 (logand (lle-read32 1 #x10001004) (ash 1 12)) (ash 1 12))
  (check-eq 7 (arm-irq-line *arm9*) 1)
  (lle-write32 1 #x10001004 (ash 1 12))

  ;; Disabled-FIFO PXI_RECV returns last word without popping or setting error bit 14
  (lle-write32 1 #x10008004 #x8000)
  (lle-write32 0 #x10163004 #x8000)
  (lle-write32 0 #x10163008 #x11223344)
  (lle-write32 0 #x10163008 #x55667788)
  (check-eq 8 (lle-read32 1 #x1000800C) #x11223344)
  ;; Disable ARM9 FIFO (bit 15 = 0)
  (lle-write32 1 #x10008004 #x0000)
  (check-eq 9 (lle-read32 1 #x1000800C) #x11223344)
  (check-eq 10 (logand (lle-read32 1 #x10008004) #x4100) 0)
  ;; Re-enable ARM9 FIFO -> second word is still intact
  (lle-write32 1 #x10008004 #x8000)
  (check-eq 11 (lle-read32 1 #x1000800C) #x55667788)
  (check-eq 12 (lle-read32 1 #x10008004) #x8101)

  ;; SEND_FIFO_CLEAR (bit 3) on ARM11 resets send FIFO and re-asserts GIC SPI #x52
  (gic-enable-spi #x52)
  (lle-write32 0 #x10163004 #x8004) ; FIFO_EN | SEND_EMPTY_IRQ
  (check-eq 13 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x10163008 #xCAFE0001)
  (check-eq 14 (logand (lle-read32 0 #x10163004) 1) 0)
  (check-eq 15 (arm-irq-line *arm11-0*) 0)
  (lle-write32 0 #x10163004 #x800C) ; SEND_FIFO_CLEAR
  (check-eq 16 (logand (lle-read32 0 #x10163004) 1) 1)
  (check-eq 17 (arm-irq-line *arm11-0*) 1)
  nil)

(defun test-card-subword-lanes-and-irq ()
  (lle-reset)
  ;; Prepare 1024-byte ROM in FCRAM
  (dotimes (i 256)
    (lle-write32 0 (+ #x20008000 (* i 4)) (+ #xCA170000 i)))
  (card-load-rom #x20008000 1024 1)
  (card-set-chip-id #xC2171790)

  ;; NTRCARD subword lanes on AUXSPICNT (+0x01) and ROMCTRL (+0x04..+0x07)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 23))
  (lle-write8 1 #x10004001 #xC0) ; AUXSPICNT enable (bit 15) + IRQ enable (bit 14)
  (check-eq 20 (lle-read16 1 #x10004000) #xC000)
  (check-eq 21 (lle-read8 1 #x10004001) #xC0)
  (lle-write8 1 #x10004008 #x90) ; chip ID cmd
  ;; Trigger ROMCTRL via byte write to +0x07 (bit 31)
  (lle-write8 1 #x10004007 #x80)
  ;; Poll DRQ bit 23 via byte read at +0x06
  (check-eq 22 (lle-read8 1 #x10004006) #x80)
  ;; Non-start byte write to +0x04 preserves DRQ bit 23
  (lle-write8 1 #x10004004 #x12)
  (check-eq 23 (lle-read8 1 #x10004004) #x12)
  (check-eq 24 (lle-read8 1 #x10004006) #x80)
  ;; Pop chip ID -> DRQ clears, ARM9 IRQ 23 fires
  (check-eq 25 (lle-read32 1 #x10004010) #xC2171790)
  (check-eq 26 (lle-read8 1 #x10004006) 0)
  (check-eq 27 (logand (lle-read32 1 #x10001004) (ash 1 23)) (ash 1 23))
  (lle-write32 1 #x10001004 (ash 1 23))

  ;; CTRCARD subword lanes on CARDSECCTRL, CARDSECSEED, BLKCNT, and CARDCNT
  (gic-enable-spi #x4E)
  (lle-write16 0 #x10164004 #x3412)
  (lle-write16 0 #x10164006 #x7856)
  (check-eq 28 (lle-read32 0 #x10164004) #x78563412)
  (lle-write8 0 #x10164008 #xAA)
  (lle-write8 0 #x10164009 #xBB)
  (lle-write8 0 #x1016400A #xCC)
  (lle-write8 0 #x1016400B #xDD)
  (check-eq 29 (lle-read32 0 #x10164008) #xDDCCBBAA)
  (lle-write8 0 #x1016400C #x05)
  (lle-write8 0 #x1016400D #x01)
  (check-eq 30 (lle-read16 0 #x1016400C) #x0105)
  ;; Set BLKCNT = 0 (1 sector = 128 words), CMD0 = #xBF000000, CMD1 = 0
  (lle-write16 0 #x1016400C 0)
  (lle-write32 0 #x10164020 #xBF000000)
  (lle-write32 0 #x10164024 0)
  ;; Trigger CARDCNT via byte write #xC0 to +0x03 (START | IRQ_EN)
  (lle-write8 0 #x10164003 #xC0)
  (check-eq 31 (lle-read8 0 #x10164003) #x48) ; IRQ_EN (bit 30) | DRQ (bit 27)
  (check-eq 32 (arm-irq-line *arm11-0*) 1)
  ;; Clear IRQ_EN via non-start byte write #x00 to +0x03 -> DRQ preserved, SPI #x4E deasserts
  (lle-write8 0 #x10164003 #x00)
  (check-eq 33 (lle-read8 0 #x10164003) #x08)
  (check-eq 34 (arm-irq-line *arm11-0*) 0)
  (check-eq 35 (lle-read32 0 #x10164018) #xCA170000)
  (check-eq 36 (lle-read32 0 #x10164018) #xCA170001)
  nil)

(defun test-aes-mac-valid-ctr-carry-and-sha-ndma ()
  (lle-reset)
  ;; Load all-zero key into AES slot 4
  (lle-write8 1 #x10009011 #x84)
  (dotimes (i 4) (lle-write32 1 #x10009100 0))
  (lle-write8 1 #x10009010 4)
  ;; Zero nonce & BLKCNT=0 (0 AAD, 0 payload)
  (dotimes (i 4) (lle-write32 1 (+ #x10009020 (* i 4)) 0))
  (lle-write32 1 #x10009004 0)
  ;; AES-CCM encrypt (mode 1, MAC_SIZE=3 = 8B, START | FLUSH)
  (lle-write32 1 #x10009000 #x88030C00)
  (let ((t0 (lle-read32 1 #x1000900C))
        (t1 (lle-read32 1 #x1000900C))
        (t2 (lle-read32 1 #x1000900C))
        (t3 (lle-read32 1 #x1000900C)))
    (declare (type u32 t0 t1 t2 t3))
    (lle-write32 1 #x10009030 t0)
    (lle-write32 1 #x10009034 t1)
    (lle-write32 1 #x10009038 t2)
    (lle-write32 1 #x1000903C t3))
  ;; AES-CCM decrypt (mode 0, MAC_INPUT_SRC=0 from AES_MAC) -> MAC_VALID (bit 21) = 1
  (lle-write32 1 #x10009000 #x80030C00)
  (check-eq 40 (if (logbitp 21 (lle-read32 1 #x10009000)) 1 0) 1)

  ;; Starting AES-CTR (mode 2) clears stale MAC_VALID bit 21
  (lle-write32 1 #x10009004 #x00010000) ; 1 payload block
  (lle-write32 1 #x10009020 0)
  (lle-write32 1 #x10009024 0)
  (lle-write32 1 #x10009028 0)
  (lle-write32 1 #x1000902C #xFFFFFFFF)
  (lle-write32 1 #x10009000 #x90000C00) ; START | mode 2 (CTR) | FLUSH
  (check-eq 41 (if (logbitp 21 (lle-read32 1 #x10009000)) 1 0) 0)
  ;; Push 1 block -> 128-bit BE counter carries from word 3 (#xFFFFFFFF) into word 2 (#x00000001)
  (dotimes (i 4) (lle-write32 1 #x10009008 0))
  (check-eq 42 (lle-read32 1 #x10009028) #x00000001)
  (check-eq 43 (lle-read32 1 #x1000902C) #x00000000)

  ;; ARM9 SHA1 NDMA triggered by IN_DMA_EN (bit 10)
  (dotimes (i 16)
    (lle-write32 1 (+ #x08005000 (* i 4)) (+ #x17000000 i)))
  ;; Reference SHA-256 via CPU writes
  (lle-write32 1 #x1000A000 #x00000001) ; INIT, mode 0 (SHA-256)
  (dotimes (i 16)
    (lle-write32 1 #x1000A080 (+ #x17000000 i)))
  (lle-write32 1 #x1000A000 #x00000002) ; FINAL_ROUND
  (let ((ref0 (lle-read32 1 #x1000A040))
        (ref1 (lle-read32 1 #x1000A044)))
    (declare (type u32 ref0 ref1))
    ;; Now feed same 64 bytes via NDMA ch 0 (mode 10 = SHA-in) + SHA_CNT IN_DMA_EN (bit 10)
    (lle-write32 1 #x1000A000 #x00000001) ; INIT
    (lle-write32 1 #x10002000 #x00000001) ; NDMA_GCNT global enable
    (lle-write32 1 (ndma-ch-reg 0 #x00) #x08005000) ; SAD
    (lle-write32 1 (ndma-ch-reg 0 #x04) #x1000A080) ; DAD = SHA_INFIFO
    (lle-write32 1 (ndma-ch-reg 0 #x08) 16)         ; TCNT = 16 words
    (lle-write32 1 (ndma-ch-reg 0 #x0C) 16)         ; WCNT = 16 words
    (lle-write32 1 (ndma-ch-reg 0 #x18) #x8A000800) ; ENABLE | mode=10 | dst=fixed | src=inc
    (lle-write32 1 #x1000A000 #x00000400) ; IN_DMA_EN (bit 10)
    (check-eq 44 (lle-read32 1 #x1000A004) 1) ; SHA_BLKCNT = 1 block
    (lle-write32 1 #x1000A000 #x00000002) ; FINAL_ROUND
    (check-eq 45 (lle-read32 1 #x1000A040) ref0)
    (check-eq 46 (lle-read32 1 #x1000A044) ref1))
  nil)

(defun test-gpu-fill-texcopy-disptransfer ()
  (lle-reset)
  (gic-enable-spi #x2C) ; PSC0
  (gic-enable-spi #x2D) ; PSC1
  (gic-enable-spi #x2E) ; PPF

  ;; PSC0 16-bit MemoryFill into VRAM #x18000000..#x18000010
  (lle-write32 0 #x10400010 (ash #x18000000 -3))
  (lle-write32 0 #x10400014 (ash #x18000010 -3))
  (lle-write32 0 #x10400018 #x0000ABCD)
  (lle-write32 0 #x1040001C #x00000001) ; 16-bit fill + trigger
  (check-eq 50 (lle-read32 0 #x18000000) #xABCDABCD)
  (check-eq 51 (lle-read32 0 #x1800000C) #xABCDABCD)
  (check-eq 52 (logand (lle-read32 0 #x1040001C) 3) 2) ; FINISHED=1, START=0
  (check-eq 53 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x1040001C 0) ; ack PSC0
  (check-eq 54 (arm-irq-line *arm11-0*) 0)

  ;; PSC1 24-bit MemoryFill into VRAM #x18000100..#x18000118 (24 bytes = 8 pixels)
  (lle-write32 0 #x10400020 (ash #x18000100 -3))
  (lle-write32 0 #x10400024 (ash #x18000118 -3))
  (lle-write32 0 #x10400028 #x00123456)
  (lle-write32 0 #x1040002C #x00000101) ; 24-bit fill (bit 8) + trigger
  (check-eq 55 (lle-read32 0 #x18000100) #x56123456)
  (check-eq 56 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x1040002C #x00000100) ; ack PSC1 preserving bit 8
  (check-eq 57 (arm-irq-line *arm11-0*) 0)

  ;; PPF strided TextureCopy (flags bit 3 = 1): 2 rows of 16B separated by 16B gap
  (dotimes (i 4)
    (lle-write32 0 (+ #x18001000 (* i 4)) (+ #xAA110000 i))
    (lle-write32 0 (+ #x18001010 (* i 4)) #xDEADBEEF)
    (lle-write32 0 (+ #x18001020 (* i 4)) (+ #xBB220000 i)))
  (dotimes (i 16)
    (lle-write32 0 (+ #x18001100 (* i 4)) 0))
  (lle-write32 0 #x10400C00 (ash #x18001000 -3)) ; in
  (lle-write32 0 #x10400C04 (ash #x18001100 -3)) ; out
  (lle-write32 0 #x10400C10 #x00000008)         ; flags: TextureCopy (bit 3)
  (lle-write32 0 #x10400C20 32)                  ; size = 32 bytes
  (lle-write32 0 #x10400C24 #x00010001)         ; in: width=16B, gap=16B
  (lle-write32 0 #x10400C28 #x00010001)         ; out: width=16B, gap=16B
  (lle-write32 0 #x10400C18 1)                   ; trigger
  (check-eq 58 (lle-read32 0 #x18001100) #xAA110000)
  (check-eq 59 (lle-read32 0 #x18001110) 0)
  (check-eq 60 (lle-read32 0 #x18001120) #xBB220000)
  (check-eq 61 (lle-read32 0 #x10400C18) 0) ; self-cleared
  (check-eq 62 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x10400C18 0) ; ack PPF
  (check-eq 63 (arm-irq-line *arm11-0*) 0)

  ;; PPF DisplayTransfer invalid scaling (= 3) refusal increments *gx-refused*
  (let ((r0 sys.ctr::*gx-refused*))
    (declare (type u32 r0))
    (lle-write32 0 #x10400C00 (ash #x18001000 -3))
    (lle-write32 0 #x10400C04 (ash #x18001200 -3))
    (lle-write32 0 #x10400C08 #x00080008) ; outsize 8x8
    (lle-write32 0 #x10400C0C #x00080008) ; insize 8x8
    (lle-write32 0 #x10400C10 #x03000000) ; scaling = 3 (invalid)
    (lle-write32 0 #x10400C18 1)
    (check-eq 64 sys.ctr::*gx-refused* (wrap 32 (+ r0 1)))
    (lle-write32 0 #x10400C18 0))
  nil)

(defun test-smp-arm9-lle-step-exceptions ()
  (lle-reset)
  ;; Park ARM11 Core 0 in B .
  (lle-write32 0 #x1FF80100 #xEAFFFFFE)
  (setf (arm-pc *arm11-0*) #x1FF80100
        (arm-cpsr *arm11-0*) #xD3)

  ;; ARM11 Core 1 SVC vector at #x1FF80008 -> B #x1FF80040
  (lle-write32 0 #x1FF80008 #xEA00000C)
  (lle-write32 0 #x1FF80040 #xE3A05051) ; mov r5, #0x51
  (lle-write32 0 #x1FF80044 #xE1B0F00E) ; movs pc, lr
  (lle-write32 0 #x1FF80200 #xEF000000) ; svc #0
  (lle-write32 0 #x1FF80204 #xE3A06061) ; mov r6, #0x61
  (lle-write32 0 #x1FF80208 #xEAFFFFFE) ; b .
  (lle-wake-arm11-1 #x1FF80200)
  (setf (arm-vbase *arm11-1*) #x1FF80000
        (arm-cpsr *arm11-1*) #xD0)

  ;; ARM9 SVC vector at #x00000008 -> B #x00000040
  (lle-write32 1 #x00000008 #xEA00000C)
  (lle-write32 1 #x00000040 #xE3A05059) ; mov r5, #0x59
  (lle-write32 1 #x00000044 #xE1B0F00E) ; movs pc, lr
  (lle-write32 1 #x00000100 #xEF000000) ; svc #0
  (lle-write32 1 #x00000104 #xE3A06069) ; mov r6, #0x69
  (lle-write32 1 #x00000108 #xEAFFFFFE) ; b .
  (setf (arm-vbase *arm9*) 0
        (arm-pc *arm9*) #x00000100
        (arm-cpsr *arm9*) #xD0)

  ;; Step 1: Core 1 takes SVC #0 with *bus-master* = 1, then restores *bus-master* = 0
  (lle-step)
  (check-eq 70 *lle-fault* 0)
  (check-eq 71 *bus-master* 0)
  (check-eq 72 (logand (arm-cpsr *arm11-1*) #x1F) #x13)
  (check-eq 73 (arm-pc *arm11-1*) #x1FF80008)
  (check-eq 74 (aref (arm-r *arm11-1*) 14) #x1FF80204)

  ;; Step 2: ARM9 takes SVC #0 (at 1:2 step ratio) with *bus-master* = 2, then restores *bus-master* = 0
  (lle-step)
  (check-eq 75 *lle-fault* 0)
  (check-eq 76 *bus-master* 0)
  (check-eq 77 (logand (arm-cpsr *arm9*) #x1F) #x13)
  (check-eq 78 (arm-pc *arm9*) #x00000008)
  (check-eq 79 (aref (arm-r *arm9*) 14) #x00000104)

  ;; Run 12 more steps so both handlers return via MOVS PC, LR and execute MOV R6
  (dotimes (i 12)
    (lle-step))
  (check-eq 80 *lle-fault* 0)
  (check-eq 81 (aref (arm-r *arm11-1*) 5) #x51)
  (check-eq 82 (aref (arm-r *arm11-1*) 6) #x61)
  (check-eq 83 (logand (arm-cpsr *arm11-1*) #x1F) #x10)
  (check-eq 84 (aref (arm-r *arm9*) 5) #x59)
  (check-eq 85 (aref (arm-r *arm9*) 6) #x69)
  (check-eq 86 (logand (arm-cpsr *arm9*) #x1F) #x10)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-pxi-sync29-and-disabled-fifo)
  (test-card-subword-lanes-and-irq)
  (test-aes-mac-valid-ctr-carry-and-sha-ndma)
  (test-gpu-fill-texcopy-disptransfer)
  (test-smp-arm9-lle-step-exceptions)
  (say 0 "ctr_lle_pxi_card_aes_gpu_smp: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_pxi_card_aes_gpu_smp failed"))
