;;;; sample.lisp - instructional memory controller: aperture bounds & wide-space mapping.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a memory controller, DRAM config block, or mapper under src/dev/mem/:
;;;;   - Derive from DEV (:include dev) for aperture, remap, and fault-status registers.
;;;;   - Translate/check physical ranges cleanly against core's wide space (WMEM-READ / WMEM-WRITE).
;;;;   - Keep host VM primitives (mmap, VirtualAlloc, etc.) out of src/dev/.

(in-package :dev.mem.sample)

(defconstant +reg-base+ #x00)      ; aperture base (page-aligned)
(defconstant +reg-limit+ #x04)     ; aperture size in bytes
(defconstant +reg-ctrl+ #x08)      ; bit 0: aperture enable
(defconstant +reg-fault-addr+ #x0C)
(defconstant +rf-out-of-range+ 0)

(defstruct (sample-mem (:include dev) (:conc-name smem-))
  (phys-bias 0 :type u64))

(defun sample-mem-reset (m)
  (declare (type sample-mem m))
  (dev-reset m)
  (setf (smem-phys-bias m) 0)
  nil)

(defun sample-mem-translate (m ea)
  "Translate guest address EA through the enabled aperture, or signal out-of-range."
  (declare (type sample-mem m) (type u64 ea))
  (let ((base (dev-reg m +reg-base+))
        (limit (dev-reg m +reg-limit+)))
    (declare (type u64 base limit))
    (if (and (logbitp 0 (dev-reg m +reg-ctrl+))
             (>= ea base)
             (< (- ea base) limit))
        (+ (smem-phys-bias m) (- ea base))
        (progn
          (setf (dev-reg m +reg-fault-addr+) (wrap 32 ea))
          (dev-refuse m +rf-out-of-range+ "sample-mem: address ~X outside aperture" ea)
          (dev-set-bits m +reg-ctrl+ 2)
          (setf (dev-irq m) 1)
          0))))

(defun sample-mem-read (m off)
  (declare (type sample-mem m) (type u32 off))
  (dev-read m off))

(defun sample-mem-write (m off v mask)
  (declare (type sample-mem m) (type u32 off v mask))
  (dev-store m off v mask)
  nil)
