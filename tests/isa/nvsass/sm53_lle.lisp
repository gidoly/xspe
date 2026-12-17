;;;; lle.lisp - SM53 in an lle build (sm53_lle): a misaligned LDG faults.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The hardware faults on a global access at an address that its size does
;;;; not divide (Maty's answer 6 to PR 9b). With llemodel.lisp loaded first,
;;;; LDG raises :misaligned there and writes no register; an aligned LDG
;;;; reads as in sem.lisp. sem.lisp shows the mle and hle builds' read.

(in-package :isa.nvsass)

(defun lle-ldg (cpu offset size)
  (setf (sm53-exc cpu) 0 (aref (sm53-r cpu) 14) #xDEADBEEF)
  (sm53-execute cpu (isa-encode 'sm53 'ldg :rd 14 :ra 12 :offset offset :size size))
  (format t "ldg size ~D at #x~X: exc ~D r14 ~8,'0X~%" size (+ #x2010 (- offset #x1000000))
          (sm53-exc cpu) (aref (sm53-r cpu) 14)))

(let ((cpu (make-sm53)))
  (setf (aref (sm53-r cpu) 12) #x2010)
  (with-isa (sm53) (set-mem 32 #x2000 #x11223344) (set-mem 32 #x2004 #x55667788))
  (lle-ldg cpu #xFFFFF0 4)
  (lle-ldg cpu #xFFFFF1 4)
  (lle-ldg cpu #xFFFFF2 2)
  (lle-ldg cpu #xFFFFF1 2)
  (lle-ldg cpu #xFFFFF3 0)
  (lle-ldg cpu #xFFFFF4 5))
