;; The block linear layout (src/dev/gpu/nvgpu/gob.lisp) lowered to C (lower_maxwell_gob): the lines of
;; blocklin.lisp, from the same cases, so that the C a build makes gives ScarletNX's offsets too (64-bit offsets of
;; surfaces past 4 GiB included). Its golden file has maxwell_blocklinear's lines, but
;; the exit line that ctil --eval adds.

(in-package :dev.gpu.nvgpu)

(defparameter *seed* 12345)
(declaim (type (unsigned-byte 32) *seed*))
(defun rnd (n)
  (declare (type (unsigned-byte 32) n))
  (setq *seed* (wrap 32 (+ (* *seed* 1664525) 1013904223)))
  (mod (ash *seed* -8) n))

(defun put (x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string " ")
  (host-write-dec x))

(define-entry main "main" ()
  (host-write-string "gob x:")
  (dotimes (x 64) (put (mx-gob-x x)))
  (host-newline)
  (host-write-string "gob y:")
  (dotimes (y 8) (put (mx-gob-y y)))
  (host-newline)
  (dotimes (i 400)
    (let* ((big (>= i 300))
           (wb (+ 1 (rnd (if big (ash 1 20) 4096)))) (h (+ 1 (rnd (if big (ash 1 14) 2048))))
           (d (+ 1 (rnd (if big 64 16)))) (bh (rnd 6)) (bd (rnd 6))
           (x (rnd wb)) (y (rnd h)) (z (rnd d)))
      (declare (type (unsigned-byte 32) wb h d bh bd x y z))
      (host-write-dec wb) (put h) (put d) (put bh) (put bd)
      (host-write-string " at") (put x) (put y) (put z)
      (host-write-string ":") (put (mx-bl-offset x y z wb h bh bd))
      (host-write-string " of") (put (mx-bl-size wb h d bh bd))
      (host-newline))))
