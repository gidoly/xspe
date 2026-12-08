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
(let* ((x (isel::make-mxspv-xl))
       (words (sm53-program '((fadd-r :rd 4 :ra 1 :rb 2 :ftz 1) (exit)))))
  (loop for w across words for i from 0 do (setf (aref (isel::mxspv-code x) i) w))
  (setf (isel::mxspv-stage x) (gfx-code shade-stage fragment))
  (let ((n (isel::mxspv-translate x (length words) 0 0))
        (caps 0) (modes 0))
    (loop with at = 5 while (< at n)
          for w = (aref (isel::mxspv-words x) at)
          for len = (ash w -16) for op = (logand w #xFFFF)
          do (when (= op 17)
               (case (aref (isel::mxspv-words x) (+ at 1))
                 ((4464 4465) (incf caps))))
             (when (= op 16)
               (case (aref (isel::mxspv-words x) (+ at 2))
                 ((4459 4460) (incf modes))))
             (incf at len))
    (format t "mxspv ftz: ok ~D, modes-missing ~D, denorm-cap ~D, denorm-mode ~D~%"
            (if (> n 0) 1 0) (isel::mxspv-modes-missing x) caps modes)))
