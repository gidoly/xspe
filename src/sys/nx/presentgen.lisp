;;;; presentgen.lisp - backend-neutral NVGPU events to the presenter (D3DKMT, SW, i915, amdgpu, adreno, Metal).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defmacro nx-present-skip (p reason)
  (let ((sym (find-symbol "PRESENT-SKIP" :present)))
    (if sym `(,sym ,p ,reason) 'nil)))

(defmacro nx-present-clear (p gfx)
  (let ((sym (find-symbol "PRESENT-CLEAR" :present))
        (sw (find-symbol "PRESENT-SW-CLEAR" :present)))
    (cond (sym `(,sym ,p ,gfx))
          (sw `(,sw ,gfx))
          (t 'nil))))

(defmacro nx-present-draw (p gfx)
  (let ((sym (find-symbol "PRESENT-DRAW" :present))
        (sw (find-symbol "PRESENT-SW-DRAW" :present)))
    (cond (sym `(,sym ,p ,gfx))
          (sw `(,sw ,gfx))
          (t `(nx-present-skip ,p 0)))))

(defun mx-event (ch kind)
  "Forward 3D and compute engine events over the backend-neutral presenter interface."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (cond ((= kind +mx-event-launch+) (mx-comp-launch p ch))
          ((= (present:pr-open p) 1)
           (cond ((= kind +mx-event-clear+) (nx-present-clear p *mx-gfx*))
                 ((= kind +mx-event-draw+) (nx-present-draw p *mx-gfx*))
                 ((= kind +mx-event-draw-texture+) (nx-present-skip p 0))))))
  nil)
