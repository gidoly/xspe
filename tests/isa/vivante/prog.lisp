;;;; prog.lisp - End-to-end Vivante GC2000 shader program (evaluated & lowered to C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vivante)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *viv-src*
    '((mov t0 void void u0)                 ; t0 = [1.0, 2.0, 3.0, 4.0]
      (mul t1 t0 u1.xxxx void)               ; t1 = t0 * 2.0 = [2.0, 4.0, 6.0, 8.0]
      (mad t2 t1 u1.yyyy u0)                 ; t2 = t1 * 0.5 + u0 = [2.0, 4.0, 6.0, 8.0]
      (dp3 t3.x t0.xyz u0.xyz void)          ; 14.0 (0x41600000)
      (rsq t3.y void void u2.xxxx)           ; rsq(4.0) = 0.5 (0x3F000000)
      (call.true void void void helper)
      (select.lt t3.w u0.xxxx t3.yyyy u0.wwww) ; 1.0 < 0.5 ? -> false -> u0.w (4.0)
      (ret void void void void)
      helper
      (imadlo0.u32 t4.x u3.xxxx u3.yyyy u3.zzzz) ; 7 * 6 + 5 = 47 (0x2F)
      (popcount.u32 t4.y void void t4.xxxx)      ; popcount(47 = 0x2F = 101111) = 5
      (ret void void void void)))

  (defmacro define-viv-prog ()
    (let ((words (viv-assemble *viv-src*)))
      `(progn
         (defparameter *viv-prog* (coerce ',words 'vector))
         (declaim (type (simple-array (unsigned-byte 32) (,(length words))) *viv-prog*)))))
  (define-viv-prog))

(defvar *viv-gpu* (make-viv-gpu))
(declaim (type viv-gpu *viv-gpu*))

(define-entry main "main" ()
  (let ((gpu *viv-gpu*))
    (viv-start gpu 0)
    (dotimes (i (length *viv-prog*))
      (setf (aref (viv-gpu-code gpu) i) (aref *viv-prog* i)))
    (setf (viv-gpu-code-len gpu) (truncate (length *viv-prog*) 4))
    (viv-set-uniform gpu 0 0 #x3F800000) ; 1.0
    (viv-set-uniform gpu 0 1 #x40000000) ; 2.0
    (viv-set-uniform gpu 0 2 #x40400000) ; 3.0
    (viv-set-uniform gpu 0 3 #x40800000) ; 4.0
    (viv-set-uniform gpu 1 0 #x40000000) ; 2.0
    (viv-set-uniform gpu 1 1 #x3F000000) ; 0.5
    (viv-set-uniform gpu 2 0 #x40800000) ; 4.0
    (viv-set-uniform gpu 3 0 7)
    (viv-set-uniform gpu 3 1 6)
    (viv-set-uniform gpu 3 2 5)
    (let ((steps (viv-run gpu 100)))
      (host-write-string "vivante: steps=")
      (host-write-dec steps)
      (host-write-string " stop=")
      (host-write-dec (viv-gpu-stop gpu))
      (host-write-string " exc=")
      (host-write-dec (viv-gpu-exc gpu))
      (host-newline)
      (host-write-string " t1")
      (dotimes (i 4) (host-write-string (if (= i 0) "=" " ")) (host-write-hex (viv-read-temp gpu 1 i) 8))
      (host-newline)
      (host-write-string " t3")
      (dotimes (i 4) (host-write-string (if (= i 0) "=" " ")) (host-write-hex (viv-read-temp gpu 3 i) 8))
      (host-newline)
      (host-write-string " t4")
      (dotimes (i 2) (host-write-string (if (= i 0) "=" " ")) (host-write-hex (viv-read-temp gpu 4 i) 8))
      (host-newline))))

#-ctil (main)
