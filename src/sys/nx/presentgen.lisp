;;;; presentgen.lisp - backend-neutral NVGPU events to the presenter (D3DKMT, SW, i915, amdgpu, adreno, Metal).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defmacro nx-present-draw (p gfx)
  (if (find-symbol "PRESENT-DRAW" :present)
      `(present:present-draw ,p ,gfx)
      `(present:present-skip ,p 0)))

(defun mx-event (ch kind)
  "Forward 3D and compute engine events over the backend-neutral presenter interface."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (cond ((= kind +mx-event-launch+) (mx-comp-launch p ch))
          ((= (present:pr-open p) 1)
           (cond ((= kind +mx-event-clear+) (present:present-clear p *mx-gfx*))
                 ((= kind +mx-event-draw+) (nx-present-draw p *mx-gfx*))
                 ((= kind +mx-event-draw-texture+) (present:present-skip p 0))))))
  nil)

(defun mx-show-buffer (cpu-addr width height pitch layout block-height-log2 format
                       crop-l crop-t crop-r crop-b transform cpu-bytes)
  "Show the guest display surface at CPU-ADDR through the backend-neutral presenter."
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes))
  (if (or (= (present:pr-open present:*present*) 0) (= cpu-addr 0))
      0
      (mx-show-cpu-buffer cpu-addr width height pitch layout block-height-log2 format
                          crop-l crop-t crop-r crop-b transform cpu-bytes)))
