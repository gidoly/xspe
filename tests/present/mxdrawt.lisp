;; mxdraw.lisp against the reference device and Vulkan (the DEFVK model): the first draws of the 3D engine reach the
;; model as Vulkan draws with their pipeline's modules (step 9f), the draw with a bad branch reaches none

(in-package :isa.sm53)

(defvar *model* (isa.vk:make-vk-model))
(setq present:*present-arena* (isa.vk:vkm-arena *model*)
      isa.vk:*vk-reference-model* *model*)
(main)
(let ((g (isa.vk:vkm-gfx *model*)))
  (format t "model: clears ~D draws ~D, last draw count ~D, attachment 0 write mask #x~X~%"
          (gfx-clear-serial g) (gfx-draw-serial g) (gfx-draw-count g) (gfx-ref g blend 0 write-mask)))
