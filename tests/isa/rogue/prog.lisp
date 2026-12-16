;;;; prog.lisp - End-to-end PowerVR Rogue USC shader program (evaluated & lowered to C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rogue)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rogue-src*
    '((fmad r0 vi0 cf0 sc64)               ; 2.0 * 3.0 + 1.0 = 7.0 (40E00000)
      (rsq  r1 sc66)                       ; 1/sqrt(4.0) = 0.5 (3F000000)
      (tst.g.f32 r2 r0 sc65)               ; 7.0 > 2.0 => p0=1, r2=FFFFFFFF
      (b.p0.link sub_fn)
      (byp r5 #x6000)
      (byp r6 10)
      (st r5 r6)
      (atomic.add r7 r5 r6)                ; r7 = 10 (0A), mem[6000h] = 20 (14)
      (ld r8 r5)                           ; r8 = 20 (14)
      (nop.end)
      sub_fn
      (madd32 r3 sh0 sh1 sh2)              ; 7 * 6 + 5 = 47 (2F)
      (bitwise r4 r3 sc0 sc0 0 0 7 3)      ; cbs(47) = 5
      (lapc)))

  (defmacro define-rogue-prog ()
    (let ((words (rogue-assemble *rogue-src*)))
      `(progn
         (defparameter *rogue-prog* (coerce ',words 'vector))
         (declaim (type (simple-array (unsigned-byte 32) (,(length words))) *rogue-prog*)))))
  (define-rogue-prog))

(defvar *rogue-usc* (make-rogue-usc))
(declaim (type rogue-usc *rogue-usc*))

(define-entry main "main" ()
  (let ((usc *rogue-usc*))
    (rogue-start usc 0)
    (dotimes (i (length *rogue-prog*))
      (setf (aref (rogue-usc-code usc) i) (aref *rogue-prog* i)))
    (setf (rogue-usc-code-len usc) (truncate (length *rogue-prog*) 4))
    (rogue-write-reg usc +bank-vtxin+ 0 #x40000000) ; vi0 = 2.0f
    (rogue-write-reg usc +bank-coeff+ 0 #x40400000) ; cf0 = 3.0f
    (rogue-write-reg usc +bank-shared+ 0 7)
    (rogue-write-reg usc +bank-shared+ 1 6)
    (rogue-write-reg usc +bank-shared+ 2 5)
    (let ((steps (rogue-run usc 100)))
      (host-write-string "rogue: steps=")
      (host-write-dec steps)
      (host-write-string " stop=")
      (host-write-dec (rogue-usc-stop usc))
      (host-write-string " p0=")
      (host-write-dec (rogue-usc-p0 usc))
      (host-newline)
      (dotimes (i 9)
        (host-write-string (if (= (logand i 3) 0) " r" " r"))
        (host-write-dec i)
        (host-write-string "=")
        (host-write-hex (rogue-read-reg usc +bank-temp+ i) 8)
        (when (or (= (logand i 3) 3) (= i 8)) (host-newline))))))

#-ctil (main)
