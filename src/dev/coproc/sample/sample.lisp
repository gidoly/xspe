;;;; sample.lisp - instructional coprocessor device: MMIO command doorbell + DMA descriptor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a fixed-function coprocessor / DSP mailbox in src/dev/coproc/:
;;;;   - Derive from DEV (:include dev) for MMIO registers, IRQ lines, and wide-space DMA.
;;;;   - Programmable instruction-set coprocessors belong in src/isa/; src/dev/coproc/ models
;;;;     register/mailbox/DMA accelerator blocks without an independent instruction stream.

(in-package :dev.coproc.sample)

(defconstant +reg-cmd+ #x00)       ; write 1 to execute descriptor at DESC_LO/DESC_HI
(defconstant +reg-status+ #x04)    ; bit 0: done (W1C)
(defconstant +reg-desc-lo+ #x08)
(defconstant +reg-desc-hi+ #x0C)
(defconstant +reg-result+ #x10)
(defconstant +rf-bad-op+ 0)

(defstruct (sample-coproc (:include dev) (:conc-name scp-))
  (irq-en 0 :type u32)
  (jobs 0 :type u64))

(defun sample-coproc-reset (c)
  (declare (type sample-coproc c))
  (dev-reset c)
  (setf (scp-irq-en c) 0 (scp-jobs c) 0)
  nil)

(defun sample-coproc-read (c off)
  (declare (type sample-coproc c) (type u32 off))
  (dev-read c off))

(defun run-job (c)
  (declare (type sample-coproc c))
  (let* ((pa (logior (dev-reg c +reg-desc-lo+) (ash (dev-reg c +reg-desc-hi+) 32)))
         (op (dev-dma-read32 pa))
         (a (dev-dma-read32 (+ pa 4)))
         (b (dev-dma-read32 (+ pa 8))))
    (declare (type u64 pa) (type u32 op a b))
    (cond ((= op 1)
           (setf (dev-reg c +reg-result+) (wrap 32 (+ a b)))
           (dev-dma-write32 (+ pa 12) (dev-reg c +reg-result+)))
          (t
           (dev-refuse c +rf-bad-op+ "sample-coproc: unknown op ~X" op)))
    (setf (scp-jobs c) (+ (scp-jobs c) 1))
    (dev-set-bits c +reg-status+ 1)
    (when (/= (scp-irq-en c) 0)
      (setf (dev-irq c) 1)))
  nil)

(defun sample-coproc-write (c off v mask)
  (declare (type sample-coproc c) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-cmd+
     (dev-store c +reg-cmd+ v mask)
     (when (= (logand v mask 1) 1)
       (run-job c)))
    (#.+reg-status+
     (dev-w1c c +reg-status+ v mask)
     (when (= (logand (dev-reg c +reg-status+) 1) 0)
       (setf (dev-irq c) 0)))
    (otherwise
     (dev-store c off v mask)))
  nil)
