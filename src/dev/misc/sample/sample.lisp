;;;; sample.lisp - instructional misc board-glue device: selector/data firmware config.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model firmware config or board-glue blocks under src/dev/misc/:
;;;;   - Derive from DEV (:include dev) for selector/data MMIO registers and refusals.
;;;;   - Keep static tables fixed-size and allocation-free at run time.

(in-package :dev.misc.sample)

(defconstant +reg-sel+ #x00)
(defconstant +reg-data+ #x04)
(defconstant +reg-id+ #x08)
(defconstant +sample-id+ #x58535045) ; "XSPE"
(defconstant +rf-bad-sel+ 0)

(defstruct (sample-misc (:include dev) (:conc-name smisc-))
  (slots (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16))))

(defun sample-misc-reset (d)
  (declare (type sample-misc d))
  (dev-reset d)
  (dotimes (i 16) (setf (aref (smisc-slots d) i) 0))
  (setf (dev-reg d +reg-id+) +sample-id+)
  nil)

(defun sample-misc-read (d off)
  (declare (type sample-misc d) (type u32 off))
  (case (logand off #xFFC)
    (#.+reg-id+ +sample-id+)
    (#.+reg-data+
     (let ((sel (dev-reg d +reg-sel+)))
       (if (< sel 16)
           (aref (smisc-slots d) sel)
           (progn
             (dev-refuse d +rf-bad-sel+ "sample-misc: selector ~X out of range" sel)
             0))))
    (otherwise (dev-read d off))))

(defun sample-misc-write (d off v mask)
  (declare (type sample-misc d) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-id+ nil)
    (#.+reg-data+
     (let ((sel (dev-reg d +reg-sel+)))
       (if (< sel 16)
           (setf (aref (smisc-slots d) sel) (dev-merge (aref (smisc-slots d) sel) v mask))
           (dev-refuse d +rf-bad-sel+ "sample-misc: write selector ~X out of range" sel))))
    (otherwise (dev-store d off v mask)))
  nil)
