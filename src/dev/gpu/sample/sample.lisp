;;;; sample.lisp - instructional GPU device block: MMIO -> abstract core:gfx state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a GPU device block under src/dev/gpu/:
;;;;   - Derive from DEV (:include dev) for MMIO registers and IRQ lines.
;;;;   - Emit all rendering effects exclusively into core's abstract GFX state
;;;;     (src/core/gfx/gfx.lisp: GFX-REF, GFX-CLEAR, GFX-DRAW, GFX-FLIP).
;;;;   - NEVER reference host graphics APIs (isa.vk, isa.dx12, isa.mtl, hostisa.*).
;;;;     The shared presenter (src/present) and grv RVSDG lowerer target every host.

(in-package :dev.gpu.sample)

(defconstant +reg-cmd+ #x00)       ; 1: clear, 2: draw triangle-list
(defconstant +reg-status+ #x04)    ; bit 0: draw/clear done (W1C)
(defconstant +reg-width+ #x08)
(defconstant +reg-height+ #x0C)
(defconstant +reg-vtx-count+ #x10)
(defconstant +rf-bad-cmd+ 0)

(defstruct (sample-gpu (:include dev) (:conc-name sgpu-))
  (gfx (make-gfx) :type gfx)
  (draws 0 :type u64))

(defun sample-gpu-reset (g)
  (declare (type sample-gpu g))
  (dev-reset g)
  (setf (sgpu-gfx g) (make-gfx) (sgpu-draws g) 0)
  nil)

(defun sample-gpu-read (g off)
  (declare (type sample-gpu g) (type u32 off))
  (dev-read g off))

(defun sample-gpu-write (g off v mask)
  (declare (type sample-gpu g) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-cmd+
     (dev-store g +reg-cmd+ v mask)
     (let ((cmd (logand v mask))
           (st (sgpu-gfx g)))
       (cond ((= cmd 1)
              (gfx-clear st 1 0 0.0 0.0 0.0 1.0 1.0 0
                         0 0 (max 1 (dev-reg g +reg-width+)) (max 1 (dev-reg g +reg-height+)))
              (dev-set-bits g +reg-status+ 1)
              (setf (dev-irq g) 1))
             ((= cmd 2)
              (setf (gfx-ref st primitive topology) (gfx-code topology triangle-list))
              (gfx-draw st (gfx-code draw-kind direct) (dev-reg g +reg-vtx-count+) 1 0 0 0)
              (setf (sgpu-draws g) (+ (sgpu-draws g) 1))
              (dev-set-bits g +reg-status+ 1)
              (setf (dev-irq g) 1))
             ((/= cmd 0)
              (dev-refuse g +rf-bad-cmd+ "sample-gpu: unknown cmd ~X" cmd)))))
    (#.+reg-status+
     (dev-w1c g +reg-status+ v mask)
     (when (= (logand (dev-reg g +reg-status+) 1) 0)
       (setf (dev-irq g) 0)))
    (otherwise
     (dev-store g off v mask)))
  nil)
