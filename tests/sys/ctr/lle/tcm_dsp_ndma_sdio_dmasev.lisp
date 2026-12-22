;;;; tcm_dsp_ndma_sdio_dmasev.lisp - Unit tests for 3DS LLE Batch 25:
;;;;   - ARM946E-S DTCM size-aligned base & 4 GiB (sz-code=23) ITCM/DTCM mapping + reserved sz>23 guard
;;;;   - Teak DSP DSP_PCFG MEMSEL=8 (#x8000, Code Bank 3) without Data Bank 0 corruption
;;;;   - ARM9 NDMA repeat-mode infinite-pump guard on SHA-in (mode 10)
;;;;   - TMIO2 SDIO CCCR #x04 IRQ mask clear/reassert & CMD53 FBR1 #x110/#x111 block-size fallback
;;;;   - PL330 CDMA0 manager-thread DBGCMD DMASEV (#x34) event/IRQ signaling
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

(defun gic-enable-spi0 (id)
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

(defun tmio2-cmd52 (rw fn addr data)
  "Issue CMD52 on TMIO2 (#x10122000) and return R5 response low byte."
  (declare (type u8 rw fn data) (type u32 addr))
  (let ((arg (logior (if (/= rw 0) #x80000000 0)
                     (ash (logand fn 7) 28)
                     (ash (logand addr #x1FFFF) 9)
                     data)))
    (declare (type u32 arg))
    (lle-write16 0 #x10122004 (logand arg #xFFFF))
    (lle-write16 0 #x10122006 (logand (ash arg -16) #xFFFF))
    (lle-write16 0 #x10122000 52)
    (logand (lle-read16 0 #x1012200C) #xFF)))

(defun test-arm9-tcm-align-4gib ()
  (lle-reset)
  (setq *bus-master* 2)
  ;; 1a: Unaligned DTCM base #xFFF0300E (sz-code=7 -> 64 KiB) aligns down to #xFFF00000
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x00010000 ; DTCM enable only
        (aref (arm-cp15 *arm9*) +cp15-dtcm+)    #xFFF0300E)
  (lle-write32 1 #xFFF00020 #x12345678)
  (check-eq 1 (lle-read32 1 #xFFF00020) #x12345678)
  ;; 16 KiB physical DTCM mirrors across the 64 KiB window (#xFFF04020 == #xFFF00020)
  (check-eq 2 (lle-read32 1 #xFFF04020) #x12345678)
  ;; Just past 64 KiB (#xFFF10020) is outside DTCM (unmapped)
  (let ((unm0 *lle-unmapped*))
    (declare (type u64 unm0))
    (check-eq 3 (lle-read32 1 #xFFF10020) 0)
    (check-eq 4 (if (> *lle-unmapped* unm0) 1 0) 1))
  ;; 1b: DTCM sz-code=23 (4 GiB, #x0000002E) must not overflow u32 and matches high address #xF0000040
  (setf (aref (arm-cp15 *arm9*) +cp15-dtcm+) #x1234502E)
  (lle-write32 1 #xF0000040 #xCAFEBABE)
  (check-eq 5 (lle-read32 1 #xF0000040) #xCAFEBABE)
  (check-eq 6 (lle-read32 1 #x00000040) #xCAFEBABE)
  ;; 1c: ITCM sz-code=23 (4 GiB, #x0000002E) with DTCM disabled matches #xE0000010
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x00040000 ; ITCM enable only
        (aref (arm-cp15 *arm9*) +cp15-itcm+)    #x0000002E)
  (lle-write32 1 #xE0000010 #xDEADBEEF)
  (check-eq 7 (lle-read32 1 #xE0000010) #xDEADBEEF)
  (check-eq 8 (lle-read32 1 #x00000010) #xDEADBEEF)
  ;; 1d: Reserved sz-code=24 (#x00000030) is rejected
  (setf (aref (arm-cp15 *arm9*) +cp15-itcm+) #x00000030)
  (let ((unm1 *lle-unmapped*))
    (declare (type u64 unm1))
    (check-eq 9 (lle-read32 1 #xE0000010) 0)
    (check-eq 10 (if (> *lle-unmapped* unm1) 1 0) 1))
  nil)

(defun test-dsp-memsel-code-bank3 ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Seed Data Bank 0 word #x0010 with sentinel #x1122
  (lle-write16 0 #x10103008 #x0003) ; MEMSEL=0 (Data0), auto-inc, reset
  (lle-write16 0 #x10103004 #x0010)
  (lle-write16 0 #x10103000 #x1122)
  ;; Write Code Bank 3 via MEMSEL=8 (#x8003): must target +dsp-code+ bank 3, NOT Data Bank 0
  (lle-write16 0 #x10103008 #x8003) ; MEMSEL=8 (Code3), auto-inc, reset
  (lle-write16 0 #x10103004 #x0010)
  (lle-write16 0 #x10103000 #xCAFE)
  (lle-write16 0 #x10103000 #xBABE)
  ;; Verify Data Bank 0 word #x0010 is untouched
  (lle-write16 0 #x10103008 #x0003)
  (lle-write16 0 #x10103004 #x0010)
  (check-eq 20 (lle-read16 0 #x10103000) #x1122)
  ;; Verify Code Bank 3 reads back via both MEMSEL=8 and legacy MEMSEL=7
  (lle-write16 0 #x10103008 #x8003)
  (lle-write16 0 #x10103004 #x0010)
  (check-eq 21 (lle-read16 0 #x10103000) #xCAFE)
  (check-eq 22 (lle-read16 0 #x10103000) #xBABE)
  (lle-write16 0 #x10103008 #x7003)
  (lle-write16 0 #x10103004 #x0010)
  (check-eq 23 (lle-read16 0 #x10103000) #xCAFE)
  (check-eq 24 (lle-read16 0 #x10103000) #xBABE)
  nil)

(defun test-ndma-repeat-pump-guard ()
  (lle-reset)
  (setq *bus-master* 2)
  (dotimes (i 16)
    (lle-write32 1 (+ #x08005000 (* i 4)) (+ #x30313233 i)))
  (lle-write32 1 #x10002000 #x00000001) ; NDMA_GCNT enable
  (lle-write32 1 #x1000A000 #x00000009) ; SHA-256 INIT | BE out
  ;; NDMA ch4: REPEAT (bit 29) | STARTUP=10 (SHA-in) | SAD_RELOAD (bit 15) | DST_FIXED (bit 11)
  (lle-write32 1 (+ #x10002004 (* 4 #x1C) #x00) #x08005000) ; SAD
  (lle-write32 1 (+ #x10002004 (* 4 #x1C) #x04) #x1000A080) ; DAD (SHA FIFO)
  (lle-write32 1 (+ #x10002004 (* 4 #x1C) #x08) 16)         ; TCNT
  (lle-write32 1 (+ #x10002004 (* 4 #x1C) #x0C) 16)         ; WCNT = 16 words (1 SHA block)
  (lle-write32 1 (+ #x10002004 (* 4 #x1C) #x18) #xAA008800) ; ENABLE | REPEAT | STARTUP=10 | SAD_RELOAD | DST_FIXED
  ;; Must pump exactly 1 block (not 65536), leaving channel enabled in repeat mode
  (check-eq 30 (lle-read32 1 #x1000A004) 1)
  (check-eq 31 (if (logbitp 31 (lle-read32 1 (+ #x10002004 (* 4 #x1C) #x18))) 1 0) 1)
  ;; Second pump via SHA_CNT IN_DMA_EN advances cleanly from 1 to 2 blocks
  (lle-write32 1 #x1000A000 #x00000408)
  (check-eq 32 (lle-read32 1 #x1000A004) 2)
  ;; Disarm channel
  (lle-write32 1 (+ #x10002004 (* 4 #x1C) #x18) 0)
  nil)

(defun test-tmio-sdio-irq-mask-and-fbr1-blklen ()
  (lle-reset)
  (gic-enable-spi0 #x4C)
  ;; Unmask SDIO_IRQ_MASK bit 0 on TMIO2 (#x1012203A, active-low)
  (lle-write16 0 #x1012203A #xFFFE)
  ;; Raise Fn1 pending bit in CCCR #x05, then enable CCCR #x04 IENM|IEN1 (#x03)
  (tmio-sdio-raise-irq 2)
  (check-eq 40 (logand (lle-read16 0 #x10122038) 1) 0)
  (tmio2-cmd52 1 0 #x04 #x03)
  (check-eq 41 (logand (lle-read16 0 #x10122038) 1) 1)
  (check-eq 42 (arm-irq-line *arm11-0*) 1)
  ;; Clearing IEN1 in CCCR #x04 (#x01) must deassert SDIO_IRQ_STAT bit 0 and SPI #x4C
  (tmio2-cmd52 1 0 #x04 #x01)
  (check-eq 43 (logand (lle-read16 0 #x10122038) 1) 0)
  (check-eq 44 (arm-irq-line *arm11-0*) 0)
  ;; Re-enabling IENM|IEN1 (#x03) re-asserts SDIO_IRQ_STAT bit 0
  (tmio2-cmd52 1 0 #x04 #x03)
  (check-eq 45 (logand (lle-read16 0 #x10122038) 1) 1)
  ;; Configure FBR1 block size = 32 (#x0020) at #x110/#x111, leave controller BLKLEN = 0
  (tmio2-cmd52 1 0 #x110 #x20)
  (tmio2-cmd52 1 0 #x111 #x00)
  (lle-write16 0 #x10122026 0) ; SD_BLKLEN = 0
  ;; Issue CMD53 block-mode write (rw=1, fn=1, blk=1, inc=1, addr=0, cnt=1)
  (let ((arg (logior #x80000000 (ash 1 28) (ash 1 27) (ash 1 26) 1)))
    (declare (type u32 arg))
    (lle-write16 0 #x10122004 (logand arg #xFFFF))
    (lle-write16 0 #x10122006 (logand (ash arg -16) #xFFFF))
    (lle-write16 0 #x10122000 53))
  ;; Must fall back to FBR1 block size (32) rather than 512
  (check-eq 46 (aref *tmio-data-blen* 2) 32)
  (check-eq 47 (aref *tmio-data-rem* 2) 32)
  nil)

(defun test-pl330-dbgcmd-dmasev ()
  (lle-reset)
  ;; CDMA0 event 2 maps to ARM11 GIC SPI #x42
  (gic-enable-spi0 #x42)
  (lle-write32 0 #x10200020 #x00000004) ; CDMA0 INTEN bit 2
  (check-eq 50 (arm-irq-line *arm11-0*) 0)
  ;; Issue manager-thread DMASEV 2 via DBGINST0=(2<<27)|(#x34<<16), DBGCMD=0
  (lle-write32 0 #x10200D08 (logior (ash 2 27) (ash #x34 16)))
  (lle-write32 0 #x10200D04 0)
  (check-eq 51 (lle-read32 0 #x10200024) #x00000004) ; INT_EVENT_RIS
  (check-eq 52 (lle-read32 0 #x10200028) #x00000004) ; INTMIS
  (check-eq 53 (arm-irq-line *arm11-0*) 1)
  ;; Clear event 2 via INTCLR (#x02C) and verify IRQ deasserts
  (lle-write32 0 #x1020002C #x00000004)
  (check-eq 54 (lle-read32 0 #x10200024) 0)
  (check-eq 55 (arm-irq-line *arm11-0*) 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-arm9-tcm-align-4gib)
  (test-dsp-memsel-code-bank3)
  (test-ndma-repeat-pump-guard)
  (test-tmio-sdio-irq-mask-and-fbr1-blklen)
  (test-pl330-dbgcmd-dmasev)
  (if (= *fail* 0)
      (say 0 "ctr_lle_tcm_dsp_ndma_sdio_dmasev: PASS")
      (say 0 "ctr_lle_tcm_dsp_ndma_sdio_dmasev: FAIL (" (udec *fail*) ")"))
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_tcm_dsp_ndma_sdio_dmasev failed"))
