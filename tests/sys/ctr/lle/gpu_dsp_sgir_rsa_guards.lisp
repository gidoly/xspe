;;;; gpu_dsp_sgir_rsa_guards.lisp - Unit tests for 3DS LLE Batch 38:
;;;;   - PICA200 GPU IRQ-clear (#x1040001C/#x002C/#x0C18/#x1044) sub-word lane guard
;;;;   - DSP_PDATA (#x10103000) byte-0 staging without premature RAM clobber & DSP reset APBP sync
;;;;   - GICD_SGIR (#x17E01F00) 32-bit word-only core-wake guard
;;;;   - RSA_SLOTCNT (#x1000B100..#x130) KEY_SET forge guard & RSA_SLOTSIZE (+0x04) read-only guard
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
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw) (ash 1 tb))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun gic-spi-pending-p (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (v    (lle-read32 0 (+ #x17E01200 (* word 4)))))
    (declare (type u32 word bit v))
    (if (logbitp bit v) 1 0)))

(defun test-gpu-irq-subword-lane-guard ()
  (lle-reset)
  (setq *bus-master* 0)
  (gic-enable-spi #x2C)
  (gic-enable-spi #x2D)
  (gic-enable-spi #x2E)
  (gic-enable-spi #x2F)
  ;; Simulate latched GPU IRQ completions while engine status regs are idle (0)
  (setq *gpu-irq-latch* #x33)
  (lle-irq11 #x2C 1)
  (lle-irq11 #x2D 1)
  (lle-irq11 #x2E 1)
  (lle-irq11 #x2F 1)
  ;; Upper-byte writes to PSC0/PSC1/PPF must NOT spuriously acknowledge IRQ latches
  (lle-write8  0 #x1040001D 0)
  (lle-write16 0 #x1040001E 0)
  (lle-write8  0 #x1040002D 0)
  (lle-write16 0 #x1040002E 0)
  (lle-write8  0 #x10400C19 0)
  (lle-write16 0 #x10400C1A 0)
  ;; Zero sub-word write to P3D must NOT clear #x2F
  (lle-write8  0 #x10401044 0)
  (lle-write8  0 #x10401045 0)
  (check-eq 1 *gpu-irq-latch* #x33)
  (check-eq 2 (gic-spi-pending-p #x2C) 1)
  (check-eq 3 (gic-spi-pending-p #x2D) 1)
  (check-eq 4 (gic-spi-pending-p #x2E) 1)
  (check-eq 5 (gic-spi-pending-p #x2F) 1)
  ;; Explicit byte-0 acknowledge clears PSC0/PSC1/PPF and non-zero clears P3D
  (lle-write8 0 #x1040001C 0)
  (check-eq 6 (logand *gpu-irq-latch* #x01) 0)
  (check-eq 7 (gic-spi-pending-p #x2C) 0)
  (lle-write8 0 #x1040002C 0)
  (check-eq 8 (logand *gpu-irq-latch* #x02) 0)
  (check-eq 9 (gic-spi-pending-p #x2D) 0)
  (lle-write8 0 #x10400C18 0)
  (check-eq 10 (logand *gpu-irq-latch* #x10) 0)
  (check-eq 11 (gic-spi-pending-p #x2E) 0)
  (lle-write8 0 #x10401044 1)
  (check-eq 12 (logand *gpu-irq-latch* #x20) 0)
  (check-eq 13 (gic-spi-pending-p #x2F) 0)
  nil)

(defun test-dsp-pdata-stage-and-reset-apbp ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; After reset, APBP DMEM #xF014 must mirror PSTS (#x0020 PDATA_RDY)
  (check-eq 20 (aref (ceva-dmem *dsp*) #xF014) #x0020)
  ;; Select data memory bank 0 + auto-increment (PCFG = #x0003: reset + autoinc)
  (lle-write16 0 #x10103008 #x0003)
  (lle-write16 0 #x10103004 #x0010)
  ;; Seed word #x0010 = #xBEEF, word #x0011 = #x1234
  (lle-write16 0 #x10103000 #xBEEF)
  (lle-write16 0 #x10103000 #x1234)
  (check-eq 21 (lle-read16 0 #x10103004) #x0012)
  ;; Point PADR back to #x0011 (currently #x1234, *dsp-pdata* still #x1234)
  (lle-write16 0 #x10103004 #x0011)
  ;; Stage byte 0 (#x78) via 8-bit write: must NOT clobber DMEM #x0011 or advance PADR
  (lle-write8 0 #x10103000 #x78)
  (check-eq 22 (aref (ceva-dmem *dsp*) #x0011) #x1234)
  (check-eq 23 (lle-read16 0 #x10103004) #x0011)
  ;; Write byte 1 (#x56): commits assembled #x5678 and advances PADR to #x0012
  (lle-write8 0 #x10103001 #x56)
  (check-eq 24 (aref (ceva-dmem *dsp*) #x0011) #x5678)
  (check-eq 25 (lle-read16 0 #x10103004) #x0012)
  ;; Release DSP from reset (bit 0 -> 0), then re-assert reset (bit 0 -> 1): APBP #xF014 must remain synced (#x0020)
  (lle-write16 0 #x10103008 #x0000)
  (check-eq 26 (aref (ceva-dmem *dsp*) #xF014) #x0024)
  (lle-write16 0 #x10103008 #x0001)
  (check-eq 27 (aref (ceva-dmem *dsp*) #xF014) #x0020)
  nil)

(defun test-gicd-sgir-subword-guard ()
  (lle-reset)
  (setq *bus-master* 0)
  (lle-write16 0 #x10140FFC 7) ; New3DS 4 cores
  (lle-write32 0 #x17E01000 1) ; GICD enable
  ;; Ensure cores 1..3 start asleep/halted
  (setq *arm11-1-awake* 0 *arm11-2-awake* 0 *arm11-3-awake* 0)
  (setf (arm-halted *arm11-1*) 1
        (arm-halted *arm11-2*) 1
        (arm-halted *arm11-3*) 1)
  ;; Sub-word writes to GICD_SGIR (#x17E01F00..#x17E01F03) must NOT wake any core
  (lle-write8  0 #x17E01F02 #x0E) ; target list bits for cores 1..3
  (lle-write8  0 #x17E01F03 #x01) ; filter=1 (all other CPUs)
  (lle-write16 0 #x17E01F02 #x010E)
  (check-eq 40 *arm11-1-awake* 0)
  (check-eq 41 *arm11-2-awake* 0)
  (check-eq 42 *arm11-3-awake* 0)
  (check-eq 43 (arm-halted *arm11-1*) 1)
  (check-eq 44 (aref *cfg11-mp-bootcnt* 2) 0)
  ;; Full 32-bit write to GICD_SGIR targeting Core 1 (bit 17 = #x00020000) wakes Core 1 only
  (lle-write32 0 #x17E01F00 #x00020001)
  (check-eq 45 *arm11-1-awake* 1)
  (check-eq 46 (arm-halted *arm11-1*) 0)
  (check-eq 47 *arm11-2-awake* 0)
  (check-eq 48 (arm-halted *arm11-2*) 1)
  nil)

(defun test-rsa-slotcnt-slotsize-guards ()
  (lle-reset)
  ;; Select RSA slot 0
  (lle-write32 1 #x1000B000 #x00000000)
  ;; Software must NOT be able to forge KEY_SET (bit 0) without pushing to EXPFIFO
  (lle-write32 1 #x1000B100 #x00000001)
  (check-eq 60 (lle-read32 1 #x1000B100) 0)
  ;; RSA_SLOTSIZE (+0x04) is read-only and must ignore writes
  (lle-write32 1 #x1000B104 #x00000020)
  (lle-write16 1 #x1000B104 #x0010)
  (lle-write8  1 #x1000B104 #x05)
  (check-eq 61 (lle-read32 1 #x1000B104) 0)
  ;; Push 1 word to EXPFIFO -> hardware latches KEY_SET=1 and SLOTSIZE=1
  (lle-write32 1 #x1000B200 17)
  (check-eq 62 (lle-read32 1 #x1000B100) 1)
  (check-eq 63 (lle-read32 1 #x1000B104) 1)
  ;; Writes to RSA_SLOTSIZE still ignored after EXPFIFO push
  (lle-write32 1 #x1000B104 #x00000040)
  (check-eq 64 (lle-read32 1 #x1000B104) 1)
  ;; Clearing bit 0 on unlocked slot clears KEY_SET and resets SLOTSIZE to 0
  (lle-write32 1 #x1000B100 0)
  (check-eq 65 (lle-read32 1 #x1000B100) 0)
  (check-eq 66 (lle-read32 1 #x1000B104) 0)
  ;; Slot 1: push EXPFIFO, then write #x00000003 to lock WRITE_PROTECT while keeping KEY_SET=1
  (lle-write32 1 #x1000B000 #x00000010)
  (lle-write32 1 #x1000B200 65537)
  (lle-write32 1 #x1000B110 #x00000003)
  (check-eq 67 (lle-read32 1 #x1000B110) 3)
  (check-eq 68 (lle-read32 1 #x1000B114) 1)
  nil)

(defun main ()
  (test-gpu-irq-subword-lane-guard)
  (test-dsp-pdata-stage-and-reset-apbp)
  (test-gicd-sgir-subword-guard)
  (test-rsa-slotcnt-slotsize-guards)
  (if (= *fail* 0)
      (progn (say 0 "ctr_lle_gpu_dsp_sgir_rsa_guards: PASS") 0)
      1))

(unless (= (main) 0) (error "ctr_lle_gpu_dsp_sgir_rsa_guards failed"))
