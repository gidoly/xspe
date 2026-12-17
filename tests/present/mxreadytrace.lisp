;; mxready.lisp against the reference device and Vulkan (the DEFVK model), the bytes not read back: the uploads, the
;; detile dispatches and the copies into the images, then the draw's staged buffers, as the device calls them.

(in-package :dev.gpu.nvgpu)

(defun present-mxreadytrace-run ()
  (let ((model (isa.vk:make-vk-model)))
    (setq present:*present-arena* (isa.vk:vkm-arena model)
          isa.vk:*vk-reference-model* model
          present-mxready-test:*check* nil
          present:*present-trace* t)
    (present-mxready-test:main)))

(unless (and (fboundp '%setting) (equal (%setting "mx-trace-kit") "1"))
  (present-mxreadytrace-run))
