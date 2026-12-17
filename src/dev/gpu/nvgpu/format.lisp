;;;; format.lisp - the lookups of the GPU's formats, and a surface's bytes from its format.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The three kinds of fmtdef.lisp, each with its run-time lookups:
;;;;   (mx-tex-bw code) (mx-tex-bh code) (mx-tex-bits code) (mx-tex-bytes code)
;;;;   mx-color-... and mx-zeta-... the same
;;;; A code that names no format gives 0: the description that reads it
;;;; refuses the surface, with a message, as "a render target of format 0
;;;; is refused".

(in-package :dev.gpu.nvgpu)

(define-mx-format-lookup :texture mx-tex)
(define-mx-format-lookup :color mx-color)
(define-mx-format-lookup :zeta mx-zeta)

(defun mx-tex-row-bytes (code width)
  "the bytes of a row of blocks of a texture WIDTH texels wide in format CODE (0: no format, or one the kit does not
   size)"
  (declare (type (unsigned-byte 32) code width))
  (let ((bw (mx-tex-bw code)))
    (declare (type (unsigned-byte 32) bw))
    (if (= bw 0)
        0
        (* (floor (+ width (- bw 1)) bw) (mx-tex-bytes code)))))

(defun mx-tex-block-rows (code height)
  "the rows of blocks of a texture HEIGHT texels high in format CODE (0: no format)"
  (declare (type (unsigned-byte 32) code height))
  (let ((bh (mx-tex-bh code)))
    (declare (type (unsigned-byte 32) bh))
    (if (= bh 0) 0 (floor (+ height (- bh 1)) bh))))
