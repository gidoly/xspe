;; The block linear layout (src/dev/gpu/nvgpu/gob.lisp): a GOB's offsets, then 400 bytes of random surfaces (the last
;; 100 past 4 GiB) and the bytes of each surface. The lines are those of tests/isa/sm53/blref.c, which computes
;; them with ScarletNX's blocklinear.h and gpu.c's bl_offset ([SCARLETNX]); the test
;; maxwell_blocklinear_scarletnx runs it on a checkout.

(in-package :dev.gpu.nvgpu)

(format t "gob x:~{ ~D~}~%" (loop for x below 64 collect (mx-gob-x x)))
(format t "gob y:~{ ~D~}~%" (loop for y below 8 collect (mx-gob-y y)))

;; the cases: a 32-bit LCG (Numerical Recipes' constants), the same as blref.c's
(defvar *seed* 12345)
(defun rnd (n)
  (setq *seed* (wrap 32 (+ (* *seed* 1664525) 1013904223)))
  (mod (ash *seed* -8) n))

(dotimes (i 400)
  (let* ((big (>= i 300))
         (wb (+ 1 (rnd (if big (ash 1 20) 4096)))) (h (+ 1 (rnd (if big (ash 1 14) 2048))))
         (d (+ 1 (rnd (if big 64 16)))) (bh (rnd 6)) (bd (rnd 6))
         (x (rnd wb)) (y (rnd h)) (z (rnd d)))
    (format t "~D ~D ~D ~D ~D at ~D ~D ~D: ~D of ~D~%" wb h d bh bd x y z (mx-bl-offset x y z wb h bh bd)
            (mx-bl-size wb h d bh bd))))
