;; mxclear.lisp against the reference device and Vulkan model: verifies layered image creation,
;; partial stencil clears (layer 0 and layer 2), masked colour clear on layer 2, and OOB layer skip.

(in-package :dev.gpu.nvgpu)

(defun present-mxcleart-run ()
  (let ((model (isa.vk:make-vk-model)))
    (setq present:*present-arena* (isa.vk:vkm-arena model)
          isa.vk:*vk-reference-model* model)
    (present-mxclear-test:main)
    (let ((g (isa.vk:vkm-gfx model)))
      (format t "model: clears ~D draws ~D, stencil mask #x~X, layer ~D~%"
              (gfx-clear-serial g) (gfx-draw-serial g)
              (gfx-ref g stencil-face 0 write-mask) (gfx-clear-layer g)))))

(unless (and (fboundp '%setting) (equal (%setting "mx-trace-kit") "1"))
  (present-mxcleart-run))
