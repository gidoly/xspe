;;;; semall.lisp - every read form's semantics on one state, ctil against ECL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Not a check of the values (sem.lisp and vec.lisp are): each form runs on
;;;; the same patterned state and prints a digest of what it leaves, so that
;;;; ctil and ECL must agree on every body the generator wrote. The bodies
;;;; with floating-point arithmetic (core's IEEE primitives, exact on any
;;;; bits) print MXCSR too.

(in-package :isa.x86)

(defun patterned ()
  (let ((cpu (make-x86)))
    (dotimes (i 16)
      (setf (aref (x86-gprs cpu) i) (ldb (byte 64 0) (* (+ i 1) #x9E3779B97F4A7C15)))
      (setf (aref (x86-xmm cpu) i) (ldb (byte 128 0) (* (+ i 3) #x9E3779B97F4A7C15F39CC0605CEDC835)))
      (setf (aref (x86-ymmh cpu) i) (ldb (byte 128 0) (* (+ i 5) #xD1B54A32D192ED03ABA1A1C0AAA6A5A5))))
    ;; a small count in CL (rcx), so that the shift loops are short
    (setf (aref (x86-gprs cpu) 1) 5)
    (x86-set-flag cpu 'cf 1)
    (x86-set-flag cpu 'zf 1)
    (setf (x86-mval cpu) #x0123456789ABCDEFFEDCBA9876543210)
    cpu))

(defun digest (cpu)
  (let ((d 0))
    (dotimes (i 16)
      (setq d (logxor (ldb (byte 64 0) (* d 31)) (aref (x86-gprs cpu) i)
                      (ldb (byte 64 0) (aref (x86-xmm cpu) i)) (ldb (byte 64 64) (aref (x86-xmm cpu) i))
                      (ldb (byte 64 0) (aref (x86-ymmh cpu) i)) (ldb (byte 64 64) (aref (x86-ymmh cpu) i)))))
    (dotimes (i 8) (setq d (logxor d (aref (x86-k cpu) i))))
    (list d (x86-cf cpu) (x86-pf cpu) (x86-af cpu) (x86-zf cpu) (x86-sf cpu) (x86-of cpu) (x86-fault cpu)
          (ldb (byte 64 0) (x86-mval cpu)))))

;; each form's call, made at compile time: operands 2, 3, 4, 6 (registers), #x85 (immediates)
(defmacro run-all ()
  `(progn
     ,@(loop for f in (x86-form-list)
             when (x86f-fn f)
               collect `(let ((cpu (patterned)))
                          (,(x86f-fn f) cpu ,@(loop for o in (remove-if-not #'x86-explicit-p (x86f-operands f))
                                                    for r in '(2 3 4 6)
                                                    collect (if (member (third o) '(imm rel)) #x85 r)))
                          (format t "~A ~{~X~^ ~}~%" ',(x86f-name f)
                                  ,(if (x86f-float f) '(append (digest cpu) (list (x86-mxcsr cpu))) '(digest cpu)))))))

(run-all)
