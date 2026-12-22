;;;; y2r_aes_ntrcard_tmio.lisp - Unit tests for 3DS LLE Batch 34:
;;;;   - Y2R_RGB_FIFO (#x10102040) split sub-word reads deferring FIFO pop until byte 3
;;;;   - AES_RDFIFO (#x1000900C) split sub-word reads deferring FIFO pop until byte 3
;;;;   - NTRCARD_ROMCTRL (#x10004004) non-start writes preserving absent-card Chip-ID DRQ bit 23
;;;;   - TMIO 8-bit writes to SD_SWRST+1 (#xE1) non-strobe & SD_CMD (#x00/#x01) split-byte staging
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

(defun test-y2r-rgb-fifo-subword-pop ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Coeffs: c0=256 (#x0100), c5=0, c6=#x0200 (+16 G), c7=#x0400 (+32 B), alpha=#xAA
  (lle-write32 0 #x10102010 #x0100)
  (lle-write32 0 #x10102028 #x0200)
  (lle-write32 0 #x1010202C #x0400)
  (lle-write32 0 #x10102008 #x00AA)
  ;; Push 2 pixels: Y=#x10 -> #x102030AA, Y=#x40 -> #x405060AA
  (lle-write32 0 #x10102030 #x10)
  (lle-write32 0 #x10102034 #x80)
  (lle-write32 0 #x10102038 #x80)
  (lle-write32 0 #x10102030 #x40)
  (lle-write32 0 #x10102034 #x80)
  (lle-write32 0 #x10102038 #x80)
  (lle-write32 0 #x10102000 #x80000000) ; START (RGBA8888)
  (check-eq 1 *lle-y2r-rgb-n* 2)
  ;; Split 8-bit reads of bytes 0..2 must NOT pop the first pixel
  (check-eq 2 (lle-read8 0 #x10102040) #xAA)
  (check-eq 3 (lle-read8 0 #x10102041) #x30)
  (check-eq 4 (lle-read8 0 #x10102042) #x20)
  (check-eq 5 *lle-y2r-rgb-n* 2)
  ;; Byte 3 pops the first pixel
  (check-eq 6 (lle-read8 0 #x10102043) #x10)
  (check-eq 7 *lle-y2r-rgb-n* 1)
  ;; Split 16-bit reads of second pixel pop on upper halfword (+0x42)
  (check-eq 8 (lle-read16 0 #x10102040) #x60AA)
  (check-eq 9 *lle-y2r-rgb-n* 1)
  (check-eq 10 (lle-read16 0 #x10102042) #x4050)
  (check-eq 11 *lle-y2r-rgb-n* 0)
  (check-eq 12 (lle-read32 0 #x10102040) 0)
  nil)

(defun test-aes-rdfifo-subword-pop ()
  (lle-reset)
  (setq *bus-master* 2)
  ;; AES-128-ECB encrypt (mode 7) of 16 zero bytes with zero key slot 0
  ;; Expected ciphertext bytes: 66 E9 4B D4 EF 8A 2C 3B 88 4C FA 59 CA 34 2B 2E
  ;; LE words: #xD44BE966, #x3B2C8AEF, #x59FA4C88, #x2E2B34CA
  (lle-write32 1 #x10009004 #x00010000) ; BLKCNT = 1
  (lle-write32 1 #x10009000 #xB8000C00) ; START | ECB_ENC | flush FIFOs
  (lle-write32 1 #x10009008 0)
  (lle-write32 1 #x10009008 0)
  (lle-write32 1 #x10009008 0)
  (lle-write32 1 #x10009008 0)
  (check-eq 20 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 4)
  ;; Split 8-bit reads of word 0 (+0x0C..+0x0E) must NOT pop
  (check-eq 21 (lle-read8 1 #x1000900C) #x66)
  (check-eq 22 (lle-read8 1 #x1000900D) #xE9)
  (check-eq 23 (lle-read8 1 #x1000900E) #x4B)
  (check-eq 24 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 4)
  ;; Byte 3 (+0x0F) pops word 0
  (check-eq 25 (lle-read8 1 #x1000900F) #xD4)
  (check-eq 26 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 3)
  ;; Split 16-bit reads of word 1 pop on upper halfword (+0x0E)
  (check-eq 27 (lle-read16 1 #x1000900C) #x8AEF)
  (check-eq 28 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 3)
  (check-eq 29 (lle-read16 1 #x1000900E) #x3B2C)
  (check-eq 30 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 2)
  ;; Remaining 2 words via 32-bit reads
  (check-eq 31 (lle-read32 1 #x1000900C) #x59FA4C88)
  (check-eq 32 (lle-read32 1 #x1000900C) #x2E2B34CA)
  (check-eq 33 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 0)
  nil)

(defun test-ntrcard-absent-drq-preserve ()
  (lle-reset)
  (setq *bus-master* 2)
  (card-eject)
  ;; Enable AUXSPICNT IRQ (bit 14) and issue absent-card Chip-ID (#x90)
  (lle-write16 1 #x10004000 #x4000)
  (lle-write32 1 #x10004008 #x00000090)
  (lle-write32 1 #x1000400C 0)
  (lle-write32 1 #x10004004 #x80000000)
  (check-eq 40 (logand (lle-read32 1 #x10004004) #x00800000) #x00800000)
  (check-eq 41 (logand (lle-read32 1 #x10001004) #x00800000) 0)
  ;; Non-start write to NTRCARD_ROMCTRL must preserve pending absent-card DRQ bit 23
  (lle-write32 1 #x10004004 #x00001234)
  (check-eq 42 (lle-read32 1 #x10004004) #x00801234)
  ;; Reading ROMDATA consumes the absent-card Chip-ID word, clears DRQ, and fires IRQ 23
  (check-eq 43 (lle-read32 1 #x10004010) #xFFFFFFFF)
  (check-eq 44 (lle-read32 1 #x10004004) #x00001234)
  (check-eq 45 (logand (lle-read32 1 #x10001004) #x00800000) #x00800000)
  nil)

(defun test-tmio-byte-swrst-and-cmd ()
  (lle-reset)
  (setq *bus-master* 2)
  ;; Issue CMD13 (16-bit) so SD_IRQSTATUS0 bit 0 (CMDRESPEND) is latched while SD_SWRST=1
  (check-eq 50 (lle-read16 1 #x100060E0) 1)
  (lle-write16 1 #x10006000 13)
  (check-eq 51 (logand (lle-read16 1 #x1000601C) 1) 1)
  ;; Upper-byte write to SD_SWRST+1 (#xE1) must update high byte without triggering soft reset
  (lle-write8 1 #x100060E1 #x5A)
  (check-eq 52 (lle-read16 1 #x100060E0) #x5A01)
  (check-eq 53 (logand (lle-read16 1 #x1000601C) 1) 1)
  ;; Clear CMDRESPEND, then test split-byte SD_CMD write: low byte stages, high byte executes
  (lle-write16 1 #x1000601C #xFFFE)
  (check-eq 54 (logand (lle-read16 1 #x1000601C) 1) 0)
  (lle-write8 1 #x10006000 13)
  (check-eq 55 (logand (lle-read16 1 #x1000601C) 1) 0)
  (check-eq 56 (logand (lle-read16 1 #x10006000) #xFF) 13)
  (lle-write8 1 #x10006001 0)
  (check-eq 57 (logand (lle-read16 1 #x1000601C) 1) 1)
  ;; Explicit byte-0 write of 0 to SD_SWRST (#xE0) DOES trigger soft reset and clears CMDRESPEND
  (lle-write8 1 #x100060E0 0)
  (check-eq 58 (logand (lle-read16 1 #x1000601C) 1) 0)
  nil)

(defun main ()
  (test-y2r-rgb-fifo-subword-pop)
  (test-aes-rdfifo-subword-pop)
  (test-ntrcard-absent-drq-preserve)
  (test-tmio-byte-swrst-and-cmd)
  (if (= *fail* 0)
      (say 0 "ctr_lle_y2r_aes_ntrcard_tmio: PASS")
      (say 0 "ctr_lle_y2r_aes_ntrcard_tmio: FAIL (" (udec *fail*) ")"))
  *fail*)

(unless (= (main) 0)
  (error "ctr_lle_y2r_aes_ntrcard_tmio failed"))
