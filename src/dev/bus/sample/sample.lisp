;;;; sample.lisp - instructional bus/bridge device: declarative address decoding and slot routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a bus controller or bridge under src/dev/bus/:
;;;;   - Derive from DEV (:include dev) for bridge control registers and unmapped-access refusals.
;;;;   - Decode fixed-size downstream windows deterministically with zero host-backend code.

(in-package :dev.bus.sample)

(defconstant +bus-slots+ 4)
(defconstant +reg-ctrl+ #x00)
(defconstant +reg-last-miss+ #x04)
(defconstant +rf-unmapped+ 0)

(defstruct (sample-bus (:include dev) (:conc-name sb-))
  (base (make-array +bus-slots+ :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (mask (make-array +bus-slots+ :element-type 'u32 :initial-element 0) :type (simple-array u32 (4)))
  (present (make-array +bus-slots+ :element-type 'u8 :initial-element 0) :type (simple-array u8 (4)))
  (ctrl 0 :type u32))

(defun sample-bus-reset (b)
  (declare (type sample-bus b))
  (dev-reset b)
  (setf (sb-ctrl b) 0)
  (dotimes (i +bus-slots+)
    (setf (aref (sb-base b) i) 0 (aref (sb-mask b) i) 0 (aref (sb-present b) i) 0))
  nil)

(defun sample-bus-attach (b slot base mask)
  "Map downstream device SLOT at BASE with address MASK."
  (declare (type sample-bus b) (type u32 slot base mask))
  (when (< slot +bus-slots+)
    (setf (aref (sb-base b) slot) base
          (aref (sb-mask b) slot) mask
          (aref (sb-present b) slot) 1))
  nil)

(defun find-slot (b addr)
  (declare (type sample-bus b) (type u32 addr))
  (dotimes (i +bus-slots+ +bus-slots+)
    (when (and (= (aref (sb-present b) i) 1)
               (= (logand addr (aref (sb-mask b) i)) (aref (sb-base b) i)))
      (return i))))

(defun sample-bus-read (b addr)
  (declare (type sample-bus b) (type u32 addr))
  (let ((slot (find-slot b addr)))
    (cond ((= addr +reg-ctrl+) (sb-ctrl b))
          ((< slot +bus-slots+) (dev-read b (logand addr #xFFC)))
          (t (setf (dev-reg b +reg-last-miss+) addr)
             (dev-refuse b +rf-unmapped+ "sample-bus: unmapped read at ~X" addr)
             #xFFFFFFFF))))

(defun sample-bus-write (b addr v mask)
  (declare (type sample-bus b) (type u32 addr v mask))
  (let ((slot (find-slot b addr)))
    (cond ((= addr +reg-ctrl+) (setf (sb-ctrl b) (dev-merge (sb-ctrl b) v mask)))
          ((< slot +bus-slots+) (dev-store b (logand addr #xFFC) v mask))
          (t (setf (dev-reg b +reg-last-miss+) addr)
             (dev-refuse b +rf-unmapped+ "sample-bus: unmapped write at ~X" addr))))
  nil)
