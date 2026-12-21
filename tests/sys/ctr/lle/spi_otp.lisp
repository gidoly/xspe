;;;; spi_otp.lisp - Unit tests for 3DS LLE OTP RO/SYSPROT9 lock and 3-bus NSPI controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-otp-lock ()
  ;; Seed OTP via direct backing memory write (bypasses bus protection)
  (mem-write 32 +otp+ #x11223344 :le)
  ;; Readable when CFG9_SYSPROT9 bit 0 is 0
  (check-eq 1 (lle-read32 1 #x10012000) #x11223344)
  ;; Read-only: write via lle-write32 is ignored
  (lle-write32 1 #x10012000 #xDEADBEEF)
  (check-eq 2 (lle-read32 1 #x10012000) #x11223344)
  ;; Lock via CFG9_SYSPROT9 bit 1 (#x02 at #x10000000); bit 0 is Boot9 lock only
  (lle-write8 1 #x10000000 #x01)
  (check-eq 3 (lle-read32 1 #x10012000) #x11223344)
  (lle-write8 1 #x10000000 #x02)
  (check-eq 4 (lle-read32 1 #x10012000) 0)
  ;; 16-bit write to #x10000000 updates both SYSPROT9 (byte 0) and SYSPROT11 (byte 1)
  (lle-write16 1 #x10000000 #x0500)
  (check-eq 5 (lle-read8 1 #x10000000) #x03)
  (check-eq 6 (lle-read8 1 #x10000001) #x05)
  nil)

(defun test-nspi-nvram ()
  ;; Bus 1 base #x10142000, dev 1 (bits 6..7 = 1 -> #x0040)
  ;; FIFO initially empty (bit 2 = #x04)
  (check-eq 10 (logand (lle-read32 0 #x10142010) 4) 4)
  ;; RDID (#x9F) -> JEDEC ID #x00124020
  (lle-write32 0 #x10142000 #x0000A040) ; enable (bit 15) + write (bit 13) + dev 1 (bit 6)
  (check-eq 11 (logand (lle-read32 0 #x10142000) #x8000) 0) ; bit 15 self-clears
  (check-eq 12 (logand (lle-read32 0 #x1014201C) 1) 1)      ; INT_STAT bit 0 set
  (lle-write32 0 #x1014201C 1)                              ; W1C clear
  (check-eq 13 (logand (lle-read32 0 #x1014201C) 1) 0)
  (lle-write32 0 #x1014200C #x9F)
  (check-eq 14 (logand (lle-read32 0 #x10142010) 4) 0)      ; FIFO non-empty
  (check-eq 15 (lle-read32 0 #x1014200C) #x00124020)
  (check-eq 16 (logand (lle-read32 0 #x10142010) 4) 4)      ; FIFO empty again
  ;; Deselect chip
  (lle-write32 0 #x10142004 1)
  ;; PP (#x02) write 4 bytes to addr 0
  (lle-write32 0 #x10142008 4)         ; BLKLEN = 4
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C #x00000002) ; cmd #x02 + 24-bit BE addr 0
  (lle-write32 0 #x1014200C #xA5B6C7D8) ; 4 data bytes
  ;; Deselect chip via NSPI_DONE
  (lle-write32 0 #x10142004 1)
  ;; READ (#x03) back 4 bytes from addr 0
  (lle-write32 0 #x10142008 4)
  (lle-write32 0 #x10142000 #x00008040) ; enable + read + dev 1
  (lle-write32 0 #x1014200C #x00000003) ; cmd #x03 + 24-bit BE addr 0
  (check-eq 17 (logand (lle-read32 0 #x10142010) 4) 0)
  (check-eq 18 (lle-read32 0 #x1014200C) #xA5B6C7D8)
  (check-eq 19 (logand (lle-read32 0 #x10142010) 4) 4)
  nil)

(defun run-spi-otp-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-otp-lock)
  (test-nspi-nvram)
  (say 0 "ctr_lle_spi_otp: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-spi-otp-tests) 0)
  (error "ctr_lle_spi_otp failed"))
