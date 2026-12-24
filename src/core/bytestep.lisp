;;;; bytestep.lisp - steps on bytes that lie side by side (core/step.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a decompressor does with a match that is nearer than a copy is wide: its bytes over and over (LZ4, DEFLATE,
;;;; Zstandard). x86's PSHUFB and A64's TBL pick each result byte by an index.

(in-package :core)

;; byte I of the 16 bytes in X0 and X1, the lowest first, for each I of 16 indices: the bytes of two words again
(define-step bytes-pick (64 (x0 x1) (4 i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 i13 i14 i15))
  (macrolet ((word (&rest is)
               `(logior ,@(loop for i in is for k from 0
                                collect `(ash (logand (ash (if (< ,i 8) x0 x1) (- (* 8 (logand ,i 7)))) #xFF) ,(* 8 k))))))
    (values (word i0 i1 i2 i3 i4 i5 i6 i7) (word i8 i9 i10 i11 i12 i13 i14 i15))))
