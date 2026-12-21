;;;; hid_csnd_init.lisp - Unit tests for 3DS LLE HID_PAD, CSND mirror/channel init, and PDN/LCD/PDC polish.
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

(defun test-hid-pad ()
  (lle-reset)
  ;; Default active-low HID_PAD: no buttons pressed -> #x0FFF
  (check-eq 1 (lle-read16 0 #x10146000) #x0FFF)
  (check-eq 2 (lle-read32 0 #x10146000) #x00000FFF)
  ;; Writes to HID_PAD are ignored (read-only)
  (lle-write16 0 #x10146000 #x0000)
  (check-eq 3 (lle-read16 0 #x10146000) #x0FFF)
  ;; Inject A (bit 0) + START (bit 3) + UP (bit 6) -> active-low cleared
  (hid-set-buttons #x0049)
  (check-eq 4 (lle-read16 0 #x10146000) #x0FB6)
  ;; High bits above 12-bit pad mask are ignored
  (hid-set-buttons #xF000)
  (check-eq 5 (lle-read16 0 #x10146000) #x0FB6)
  ;; Clear START (bit 3) while keeping A and UP pressed
  (hid-clear-buttons #x0008)
  (check-eq 6 (lle-read16 0 #x10146000) #x0FBE)
  ;; Clear remaining buttons -> back to #x0FFF
  (hid-clear-buttons #xFFFF)
  (check-eq 7 (lle-read16 0 #x10146000) #x0FFF)
  ;; Verify lle-reset restores #x0FFF
  (hid-set-buttons #x0001)
  (check-eq 8 (lle-read16 0 #x10146000) #x0FFE)
  (lle-reset)
  (check-eq 9 (lle-read16 0 #x10146000) #x0FFF)
  nil)

(defun test-csnd-mirror-and-channels ()
  (lle-reset)
  ;; Channel 0 write via primary base #x10103400, readback via mirror #x10203400
  (lle-write32 0 #x10103408 #x20040000) ; ch0 SAD
  (lle-write32 0 #x1010340C #x00000080) ; ch0 SIZE
  (lle-write32 0 #x10103400 #x80000800) ; ch0 CNT PLAY + one-shot (loop mode 2)
  (check-eq 20 (lle-read32 0 #x10203408) #x20040000)
  (check-eq 21 (lle-read32 0 #x1020340C) #x00000080)
  (check-eq 22 (lle-read32 0 #x10203400) #x80000800)
  ;; Step ch0 to completion -> PLAY bit 31 clears cleanly, visible on both bases
  (csnd-step-channels #x80)
  (check-eq 23 (lle-read32 0 #x10103400) #x00000800)
  (check-eq 24 (lle-read32 0 #x10203400) #x00000800)
  ;; Channel 31 write via mirror #x102035F0, readback via primary #x101035F0
  (lle-write32 0 #x102035F8 #x20050000) ; ch31 SAD
  (lle-write32 0 #x102035FC #x00000100) ; ch31 SIZE
  (lle-write32 0 #x102035F0 #x80000400) ; ch31 CNT PLAY + repeat (loop mode 1)
  (check-eq 25 (lle-read32 0 #x101035F8) #x20050000)
  (check-eq 26 (lle-read32 0 #x101035F0) #x80000400)
  ;; Global CSND register space (#x10103800..#x10103BFF) R/W & mirror coherence
  (lle-write32 0 #x10103BF0 #x12345678)
  (check-eq 27 (lle-read32 0 #x10203BF0) #x12345678)
  ;; NSPI bus 1 at #x10142000 remains distinct from CSND
  (lle-write32 0 #x10142008 #x00000034)
  (check-eq 28 (lle-read32 0 #x10142808) #x00000034)
  (check-eq 29 (lle-read32 0 #x10103408) #x20040000)
  nil)

(defun test-pdn-lcd-pdc-no-unmapped ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; HID_PAD read
    (check-eq 30 (lle-read16 0 #x10146000) #x0FFF)
    ;; CSND primary + mirror
    (lle-write32 0 #x10103400 #x00000000)
    (check-eq 31 (lle-read32 0 #x10203400) 0)
    ;; PDN LCD/VRAM/DSP/FCRAM
    (check-eq 32 (lle-read8 0 #x10141204) 1)
    (check-eq 33 (lle-read8 0 #x10141208) 1)
    (check-eq 34 (lle-read16 0 #x10141210) 3)
    (lle-write8 0 #x10141230 #x03)
    (check-eq 35 (lle-read8 0 #x10141230) #x03)
    ;; LCD top/bottom backlight & fill
    (lle-write32 0 #x10202240 #x00000050)
    (lle-write32 0 #x10202A40 #x00000060)
    (check-eq 36 (lle-read32 0 #x10202240) #x00000050)
    (check-eq 37 (lle-read32 0 #x10202A40) #x00000060)
    ;; PDC0/PDC1 framebuffer format + irq mask
    (lle-write32 0 #x10400470 #x00000001)
    (lle-write32 0 #x10400570 #x00000002)
    (check-eq 38 (lle-read32 0 #x10400470) #x00000001)
    (check-eq 39 (lle-read32 0 #x10400570) #x00000002)
    ;; Zero unmapped MMIO accesses across the whole sequence
    (check-eq 40 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-hid-pad)
  (test-csnd-mirror-and-channels)
  (test-pdn-lcd-pdc-no-unmapped)
  (say 0 "ctr_lle_hid_csnd_init: " (udec *fail*) " failures")
  (when (/= *fail* 0) (error "ctr_lle_hid_csnd_init failed")))

(main)
