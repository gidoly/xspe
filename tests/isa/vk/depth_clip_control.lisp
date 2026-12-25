;; Regression test for VUID-VkPipelineViewportDepthClipControlCreateInfoEXT-negativeOneToOne-06470:
;; vk-emit-graphics-pipeline must not chain VkPipelineViewportDepthClipControlCreateInfoEXT with
;; negativeOneToOne = VK_TRUE when VK_EXT_depth_clip_control is disabled/unavailable, and must
;; still chain it when enabled. (Loaded after tests/isa/vk/state.lisp.)

(in-package :isa.vk)

(defvar *m* (make-vk-model))
(defvar *a* (vkm-arena *m*))
(vka-init *a*)
(setq *vk-reference-model* *m*)

(defvar *g* (make-gfx))
(set-up-state *g*)
(setf (gfx-raster-depth-negative-one *g*) 1)

;; 1. With VK_EXT_depth_clip_control enabled, negativeOneToOne is chained and baked as 1.
(setq *vk-reference-off* nil)
(let ((p1 (vk-emit-graphics-pipeline *a* 1 2 *g* 0)))
  (vk-emit-bind-pipeline *a* 7 p1)
  (format t "enabled: neg1=~D~%" (gfx-raster-depth-negative-one (vkm-gfx *m*))))

;; 2. With VK_EXT_depth_clip_control disabled, negativeOneToOne is NOT chained (baked as 0).
(setq *vk-reference-off* (list (vk-key-hash "VK_EXT_depth_clip_control")))
(let ((p2 (vk-emit-graphics-pipeline *a* 1 2 *g* 0)))
  (vk-emit-bind-pipeline *a* 7 p2)
  (format t "disabled: neg1=~D~%" (gfx-raster-depth-negative-one (vkm-gfx *m*))))

;; 3. With depth-negative-one = 0 and extension enabled, negativeOneToOne is 0.
(setq *vk-reference-off* nil)
(setf (gfx-raster-depth-negative-one *g*) 0)
(let ((p3 (vk-emit-graphics-pipeline *a* 1 2 *g* 0)))
  (vk-emit-bind-pipeline *a* 7 p3)
  (format t "zero: neg1=~D~%" (gfx-raster-depth-negative-one (vkm-gfx *m*))))
