;;;; sample.lisp - instructional interrupt controller: pending/enable/claim/EOI bitmasks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a programmable interrupt controller under src/dev/irq/:
;;;;   - Derive from DEV (:include dev) and drive DEV-IRQ as the CPU line.
;;;;   - Keep routing/masking pure and deterministic with zero host-threading assumptions.

(in-package :dev.irq.sample)

(defconstant +reg-pending+ #x00)   ; bitmask of asserted lines (RO)
(defconstant +reg-enable+ #x04)    ; bitmask of enabled lines
(defconstant +reg-claim+ #x08)     ; highest-priority enabled pending index + 1, or 0
(defconstant +reg-eoi+ #x0C)       ; write index (0..31) to acknowledge

(defstruct (sample-irq (:include dev) (:conc-name sirq-))
  (active 0 :type u32))

(defun sample-irq-reset (ic)
  (declare (type sample-irq ic))
  (dev-reset ic)
  (setf (sirq-active ic) 0)
  nil)

(defun update-irq-line (ic)
  (declare (type sample-irq ic))
  (let ((vis (logand (dev-reg ic +reg-pending+) (dev-reg ic +reg-enable+) (lognot (sirq-active ic)))))
    (setf (dev-irq ic) (if (/= vis 0) 1 0)))
  nil)

(defun sample-irq-raise (ic line)
  (declare (type sample-irq ic) (type u32 line))
  (when (< line 32)
    (dev-set-bits ic +reg-pending+ (ash 1 line))
    (update-irq-line ic))
  nil)

(defun sample-irq-lower (ic line)
  (declare (type sample-irq ic) (type u32 line))
  (when (< line 32)
    (dev-clear-bits ic +reg-pending+ (ash 1 line))
    (update-irq-line ic))
  nil)

(defun sample-irq-pending-p (ic)
  (declare (type sample-irq ic))
  (/= (dev-irq ic) 0))

(defun sample-irq-read (ic off)
  (declare (type sample-irq ic) (type u32 off))
  (case (logand off #xFFC)
    (#.+reg-claim+
     (let ((vis (logand (dev-reg ic +reg-pending+) (dev-reg ic +reg-enable+) (lognot (sirq-active ic)))))
       (declare (type u32 vis))
       (if (= vis 0)
           0
           (let ((idx (ctz vis)))
             (setf (sirq-active ic) (logior (sirq-active ic) (ash 1 idx)))
             (update-irq-line ic)
             (+ idx 1)))))
    (otherwise (dev-read ic off))))

(defun sample-irq-write (ic off v mask)
  (declare (type sample-irq ic) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-pending+ nil)
    (#.+reg-enable+
     (dev-store ic +reg-enable+ v mask)
     (update-irq-line ic))
    (#.+reg-eoi+
     (let ((idx (logand v 31)))
       (setf (sirq-active ic) (logand (sirq-active ic) (wrap 32 (lognot (ash 1 idx)))))
       (update-irq-line ic)))
    (otherwise (dev-store ic off v mask)))
  nil)
