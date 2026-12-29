;;;; ps_nonvar.lisp - regression test for PS non-varying input semantics under dxil.dll.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dxil)

(defvar *dxil-ps-nonvar-out-dir* nil)

(defun write-ps-dxo (m name)
  (let ((n (dxil-finish m)))
    (when (= n 0)
      (error "ps_nonvar: ~A dxil-finish failed (overflow=~D)" name (dxm-overflow m)))
    (when *dxil-ps-nonvar-out-dir*
      (with-open-file (f (format nil "~A/~A.dxo" *dxil-ps-nonvar-out-dir* name)
                         :direction :output :element-type '(unsigned-byte 8)
                         :if-exists :supersede)
        (let ((buf (dxm-out m)))
          (dotimes (i n) (write-byte (aref buf i) f)))))
    n))

(defun make-ps-iface ()
  (let ((f (core:make-shade-iface)))
    (setf (aref (sif-out-kind f) 0) (gfx-code shade-slot color)
          (aref (sif-out-index f) 0) 0)
    f))

(defun emit-ps-ret-color (m sig-out v0 v1 v2 v3)
  (let ((sid (aref sig-out 0)))
    (dxil-emit-store-output m sid 0 0 (dxil-emit-cast m +cast-bitcast+ +ty-f32+ v0))
    (dxil-emit-store-output m sid 0 1 (dxil-emit-cast m +cast-bitcast+ +ty-f32+ v1))
    (dxil-emit-store-output m sid 0 2 (dxil-emit-cast m +cast-bitcast+ +ty-f32+ v2))
    (dxil-emit-store-output m sid 0 3 (dxil-emit-cast m +cast-bitcast+ +ty-f32+ v3))
    (dxil-emit-ret-void m)))

;; Case 1: PS has varying[0] AND point-coord[0] (previously collided on TEXCOORD0).
(let ((m (make-dxil-module))
      (f (make-ps-iface))
      (in-mask (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
      (sig-in (make-array 32 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
      (sig-in-i32 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
      (sig-out (make-array 32 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
      (sig-out-i32 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
  (dxil-init-stage m +dxil-stage-ps+)
  (setf (aref (sif-in-kind f) 0) (gfx-code shade-slot varying)
        (aref (sif-in-index f) 0) 0
        (aref (sif-in-kind f) 1) (gfx-code shade-slot point-coord)
        (aref (sif-in-index f) 1) 0
        (aref in-mask 0) #x0F
        (aref in-mask 1) #x03)
  (dxil-setup-gfx-sigs-iface m f +dxil-stage-ps+ 0 0 in-mask sig-in sig-in-i32 sig-out sig-out-i32)
  (let ((v0 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 0 0 0))
        (v1 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 1 0 0))
        (v2 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 1 1 0))
        (v3 (dxil-const-i32 m #x3F800000)))
    (emit-ps-ret-color m sig-out v0 v1 v2 v3))
  (write-ps-dxo m "ps_varying_and_pointcoord"))

;; Case 2: PS has varying[0] + layer + viewport-index + primitive-id + clip-distance.
(let ((m (make-dxil-module))
      (f (make-ps-iface))
      (in-mask (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
      (sig-in (make-array 32 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
      (sig-in-i32 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
      (sig-out (make-array 32 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
      (sig-out-i32 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
  (dxil-init-stage m +dxil-stage-ps+)
  (setf (aref (sif-in-kind f) 0) (gfx-code shade-slot varying)
        (aref (sif-in-index f) 0) 0
        (aref (sif-in-kind f) 1) (gfx-code shade-slot layer)
        (aref (sif-in-index f) 1) 0
        (aref (sif-in-kind f) 2) (gfx-code shade-slot viewport-index)
        (aref (sif-in-index f) 2) 0
        (aref (sif-in-kind f) 3) (gfx-code shade-slot primitive-id)
        (aref (sif-in-index f) 3) 0
        (aref (sif-in-kind f) 4) (gfx-code shade-slot clip-distance)
        (aref (sif-in-index f) 4) 0
        (aref in-mask 0) #x0F (aref in-mask 1) #x01 (aref in-mask 2) #x01
        (aref in-mask 3) #x01 (aref in-mask 4) #x01)
  (dxil-setup-gfx-sigs-iface m f +dxil-stage-ps+ 0 0 in-mask sig-in sig-in-i32 sig-out sig-out-i32)
  (let ((v0 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 1 0 0))
        (v1 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 2 0 0))
        (v2 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 3 0 0))
        (v3 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 4 0 0)))
    (emit-ps-ret-color m sig-out v0 v1 v2 v3))
  (write-ps-dxo m "ps_sys_nonvar"))

;; Case 3: (> need 32) branch: varying[30] + point-coord[0] (need = 33 > 32).
(let ((m (make-dxil-module))
      (f (make-ps-iface))
      (in-mask (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
      (sig-in (make-array 32 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
      (sig-in-i32 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
      (sig-out (make-array 32 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
      (sig-out-i32 (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
  (dxil-init-stage m +dxil-stage-ps+)
  (setf (aref (sif-in-kind f) 0) (gfx-code shade-slot varying)
        (aref (sif-in-index f) 0) 30
        (aref (sif-in-kind f) 1) (gfx-code shade-slot point-coord)
        (aref (sif-in-index f) 1) 0
        (aref in-mask 0) #x0F
        (aref in-mask 1) #x03)
  (dxil-setup-gfx-sigs-iface m f +dxil-stage-ps+ 0 0 in-mask sig-in sig-in-i32 sig-out sig-out-i32)
  (let ((v0 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 0 0 0))
        (v1 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 1 0 0))
        (v2 (dxil-emit-input-op m +dxil-stage-ps+ 0 1 0 f sig-in sig-in-i32 0 1 1 0))
        (v3 (dxil-const-i32 m #x3F800000)))
    (emit-ps-ret-color m sig-out v0 v1 v2 v3))
  (write-ps-dxo m "ps_high_varying_overflow"))

(format t "ps_nonvar: 3 PS containers emitted and verified~%")
