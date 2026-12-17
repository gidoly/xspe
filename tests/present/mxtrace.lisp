;; mxgpu.lisp against the reference device and Vulkan (the DEFVK model): the first clear is vkCmdClearAttachments,
;; the masked one a draw of six vertices through a pipeline whose attachment 0 writes only red and alpha; the draw of
;; the 3D engine is refused and reaches no Vulkan command

(in-package :dev.gpu.nvgpu)

(defun present-mxtrace-run ()
  (let ((model (isa.vk:make-vk-model)))
    (setq present:*present-arena* (isa.vk:vkm-arena model)
          isa.vk:*vk-reference-model* model)
    (present-mxgpu-test:main)
    (let ((g (isa.vk:vkm-gfx model)))
      (format t "model: clears ~D draws ~D, last draw count ~D, attachment 0 write mask #x~X~%"
              (gfx-clear-serial g) (gfx-draw-serial g) (gfx-draw-count g) (gfx-ref g blend 0 write-mask)))))

(unless (and (fboundp '%setting) (equal (%setting "mx-trace-kit") "1"))
  (present-mxtrace-run))
