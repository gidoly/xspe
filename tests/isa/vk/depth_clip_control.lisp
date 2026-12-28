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

;; 4. Depth-only no-FS pipeline (fs=0, discard=0): emits 1 stage (VS only), zeroes color write masks,
;;    keeps rasterizerDiscard=0, and hashes distinctly from normal (fs!=0) and stream-out (so=1, discard=1).
(let ((k-norm (gfx-hash-graphics-pipeline *g* 3 1)))
  (setf (gfx-ref *g* program (gfx-code shade-stage fragment) identity) 0
        (gfx-ref *g* raster discard) 0
        (gfx-ref *g* stream-out enable) 0
        (gfx-ref *g* blend 0 write-mask) #xF
        (gfx-ref *g* blend 0 write-enable) 1)
  (let* ((k-depth (gfx-hash-graphics-pipeline *g* 3 1))
         (p4 (vk-emit-graphics-pipeline *a* 1 2 *g* 0)))
    (vk-emit-bind-pipeline *a* 7 p4)
    (let ((mg (vkm-gfx *m*)))
      (format t "no-fs: fs=~D mask=~D wen=~D disc=~D~%"
              (gfx-ref mg program (gfx-code shade-stage fragment) identity)
              (gfx-ref mg blend 0 write-mask)
              (gfx-ref mg blend 0 write-enable)
              (gfx-ref mg raster discard)))
    (setf (gfx-ref *g* raster discard) 1
          (gfx-ref *g* stream-out enable) 1)
    (let ((k-so (gfx-hash-graphics-pipeline *g* 3 1)))
      (format t "keys-distinct: ~D~%"
              (if (and (/= k-norm k-depth) (/= k-depth k-so) (/= k-norm k-so)) 1 0)))))
