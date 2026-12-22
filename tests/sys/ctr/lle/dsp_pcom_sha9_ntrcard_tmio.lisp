;;;; dsp_pcom_sha9_ntrcard_tmio.lisp - Unit tests for 3DS LLE Batch 32:
;;;;   - DSP_PCOM0..2 split byte-lane writes deferring PSTS cmd-pending until high byte / >=16-bit write
;;;;   - ARM9 SHA (#x1000A000) finalize firing ARM9 IRQ 21 when IRQ_EN (bit 2) is set
;;;;   - NTRCARD absent-card Chip-ID ROMDATA read pulsing ARM9 IRQ 23 when AUXSPICNT.14 is set
;;;;   - TMIO CMD0 transfer abort cleanup (multi/d32) & FIFO underrun/overrun STAT1/IRQ sync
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

(defun test-dsp-pcom-subword-writes ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Split byte-lane write to DSP_PCOM0 (#x10103020): low byte must NOT latch PSTS bit 13 (#x2000)
  (lle-write8 0 #x10103020 #x34)
  (check-eq 1 (lle-read16 0 #x10103020) #x0034)
  (check-eq 2 (logand (lle-read16 0 #x1010300C) #x2000) 0)
  (check-eq 3 (logand (aref (ceva-dmem *dsp*) #xF014) #x2000) 0)
  ;; High byte completes the 16-bit command and latches PSTS bit 13 + APBP mirror
  (lle-write8 0 #x10103021 #x12)
  (check-eq 4 (lle-read16 0 #x10103020) #x1234)
  (check-eq 5 (logand (lle-read16 0 #x1010300C) #x2000) #x2000)
  (check-eq 6 (aref (ceva-dmem *dsp*) #xF010) #x1234)
  (check-eq 7 (logand (aref (ceva-dmem *dsp*) #xF014) #x2000) #x2000)
  ;; Same split-byte deferral for DSP_PCOM1 (#x10103028, PSTS bit 14 = #x4000)
  (lle-write8 0 #x10103028 #x78)
  (check-eq 8 (logand (lle-read16 0 #x1010300C) #x4000) 0)
  (lle-write8 0 #x10103029 #x56)
  (check-eq 9 (lle-read16 0 #x10103028) #x5678)
  (check-eq 10 (logand (lle-read16 0 #x1010300C) #x4000) #x4000)
  ;; Normal 16-bit write to DSP_PCOM2 (#x10103030) immediately latches PSTS bit 15 (#x8000)
  (lle-write16 0 #x10103030 #x9ABC)
  (check-eq 11 (lle-read16 0 #x10103030) #x9ABC)
  (check-eq 12 (logand (lle-read16 0 #x1010300C) #x8000) #x8000)
  nil)

(defun test-arm9-sha-finalize-irq21 ()
  (lle-reset)
  (setq *bus-master* 2)
  (lle-write32 1 #x10001000 (ash 1 21)) ; Enable ARM9 IRQ 21 (SHA)
  (check-eq 20 (logand (lle-read32 1 #x10001004) (ash 1 21)) 0)
  ;; Finalize WITHOUT IRQ_EN (bit 2 = 0) must not raise ARM9 IRQ 21
  (lle-write32 1 #x1000A000 #x00000001) ; INIT SHA-256
  (lle-write32 1 #x1000A080 #x61626300)
  (lle-write32 1 #x1000A000 #x00000002) ; FINAL
  (check-eq 21 (logand (lle-read32 1 #x10001004) (ash 1 21)) 0)
  (check-eq 22 (arm-irq-line *arm9*) 0)
  ;; Finalize WITH IRQ_EN (bit 2 = 1) must raise ARM9 IRQ 21 and assert ARM9 IRQ line
  (lle-write32 1 #x1000A000 #x00000005) ; INIT | IRQ_EN
  (lle-write32 1 #x1000A080 #x61626300)
  (lle-write32 1 #x1000A000 #x00000006) ; FINAL | IRQ_EN
  (check-eq 23 (logand (lle-read32 1 #x10001004) (ash 1 21)) (ash 1 21))
  (check-eq 24 (arm-irq-line *arm9*) 1)
  ;; Acknowledge IRQ9_IF bit 21 -> clears pending and IRQ line
  (lle-write32 1 #x10001004 (ash 1 21))
  (check-eq 25 (logand (lle-read32 1 #x10001004) (ash 1 21)) 0)
  (check-eq 26 (arm-irq-line *arm9*) 0)
  nil)

(defun test-ntrcard-absent-chipid-irq23 ()
  (lle-reset)
  (setq *bus-master* 2)
  ;; No card inserted; enable ARM9 IRQ 23 and NTRCARD AUXSPICNT.14 (IRQ_EN)
  (lle-write32 1 #x10001000 (ash 1 23))
  (lle-write16 1 #x10004000 #x4000)
  (lle-write32 1 #x10004008 #x00000090) ; Chip-ID command #x90
  (lle-write32 1 #x1000400C 0)
  (lle-write32 1 #x10004004 #x80000000) ; Start
  (check-eq 30 (logand (lle-read32 1 #x10004004) #x00800000) #x00800000)
  (check-eq 31 (logand (lle-read32 1 #x10001004) (ash 1 23)) 0)
  ;; Reading ROMDATA returns #xFFFFFFFF, clears DRQ, and fires ARM9 IRQ 23
  (check-eq 32 (lle-read32 1 #x10004010) #xFFFFFFFF)
  (check-eq 33 (logand (lle-read32 1 #x10004004) #x00800000) 0)
  (check-eq 34 (logand (lle-read32 1 #x10001004) (ash 1 23)) (ash 1 23))
  (check-eq 35 (arm-irq-line *arm9*) 1)
  ;; Clear IRQ 23 and disable AUXSPICNT.14 -> absent Chip-ID must not fire IRQ 23
  (lle-write32 1 #x10001004 (ash 1 23))
  (lle-write16 1 #x10004000 #x0000)
  (lle-write32 1 #x10004004 #x80000000)
  (check-eq 36 (lle-read32 1 #x10004010) #xFFFFFFFF)
  (check-eq 37 (logand (lle-read32 1 #x10001004) (ash 1 23)) 0)
  nil)

(defun test-tmio-cmd0-cleanup-and-fifo-err-irq ()
  (lle-reset)
  (setq *bus-master* 2)
  ;; Start multi-block DATA32 read (CMD18) then abort with CMD0 (GO_IDLE_STATE)
  (lle-write16 1 #x10006100 #x0002) ; SD_DATA32_CTL enable
  (lle-write16 1 #x10006108 2)      ; SD_DATA32_BLKCNT = 2
  (lle-write16 1 #x1000600A 2)      ; SD_BLKCNT = 2
  (lle-write16 1 #x10006000 18)     ; CMD18 READ_MULTIPLE_BLOCK
  (check-eq 40 (aref *tmio-data-multi* 0) 1)
  (check-eq 41 (aref *tmio-data-d32* 0) 1)
  (check-eq 42 (logand (lle-read16 1 #x1000601E) #x0100) #x0100)
  (lle-write16 1 #x10006000 0)      ; CMD0 GO_IDLE_STATE
  (check-eq 43 (aref *tmio-data-multi* 0) 0)
  (check-eq 44 (aref *tmio-data-d32* 0) 0)
  (check-eq 45 (aref *tmio-data-mode* 0) 0)
  (check-eq 46 (logand (lle-read16 1 #x1000601E) #x0300) 0)
  ;; Enable ARM9 IRQ 16 (TMIO0) and unmask SD_IRQMASK1 bits 4/5 (FIFO underrun/overrun)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 16))
  (lle-write16 1 #x10006020 #xFFFF)
  (lle-write16 1 #x10006022 #xFFCF) ; unmask STAT1 bits 4 (underrun) & 5 (overrun)
  ;; Trigger FIFO underrun on idle SD_FIFO read -> latches ERR1/STAT1 bit 4 & fires IRQ 16
  (lle-read16 1 #x10006030)
  (check-eq 47 (logand (lle-read16 1 #x10006036) #x0010) #x0010)
  (check-eq 48 (logand (lle-read16 1 #x1000601E) #x0010) #x0010)
  (check-eq 49 (logand (lle-read32 1 #x10001004) (ash 1 16)) (ash 1 16))
  ;; Clear IRQ 16 and STAT1 bit 4; trigger FIFO overrun on idle SD_FIFO write -> bit 5 & IRQ 16
  (lle-write16 1 #x1000601E #xFFEF)
  (lle-write32 1 #x10001004 (ash 1 16))
  (lle-write16 1 #x10006030 #x5678)
  (check-eq 50 (logand (lle-read16 1 #x10006036) #x0020) #x0020)
  (check-eq 51 (logand (lle-read16 1 #x1000601E) #x0020) #x0020)
  (check-eq 52 (logand (lle-read32 1 #x10001004) (ash 1 16)) (ash 1 16))
  ;; SD_SWRST clears STAT1 FIFO error bits (#x0030)
  (lle-write16 1 #x100060E0 0)
  (check-eq 53 (logand (lle-read16 1 #x1000601E) #x0030) 0)
  nil)

(defun main ()
  (test-dsp-pcom-subword-writes)
  (test-arm9-sha-finalize-irq21)
  (test-ntrcard-absent-chipid-irq23)
  (test-tmio-cmd0-cleanup-and-fifo-err-irq)
  (if (= *fail* 0)
      (say 0 "ctr_lle_dsp_pcom_sha9_ntrcard_tmio: PASS")
      (say 0 "ctr_lle_dsp_pcom_sha9_ntrcard_tmio: FAIL (" (udec *fail*) ")"))
  *fail*)

(unless (= (main) 0)
  (error "ctr_lle_dsp_pcom_sha9_ntrcard_tmio failed"))
