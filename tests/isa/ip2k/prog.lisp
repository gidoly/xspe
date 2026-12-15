;;;; prog.lisp - Ubicom IP2K guest program assembled with ip2k-assemble, run via eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(defconstant +org+ 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    `(start
      (movw_l 0)
      (movfr_w #x80)
      (movw_l 5)
      (movfr_w #x81)
      loop
      (movw_fr #x81)
      (addfr_w #x80)
      (decsz_fr #x81)
      (jmp loop)
      (call scale)
      (movfr_w #x82)
      done
      (jmp done)
      scale
      (muluw_l 3)
      (ret))))

(defun show-u8 (name v)
  (declare (type (unsigned-byte 8) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 2))

(defvar *cpu* (make-ip2k))
(declaim (type ip2k *cpu*))

(defmacro store-prog ()
  `(progn ,@(loop for b in (ip2k-assemble *prog-forms* +org+) for a from (* 2 +org+)
                  collect `(mem-write 8 ,a ,b :big))))

(defmacro end-pc ()
  (cdr (assoc 'done (ip2k-labels *prog-forms* +org+))))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (store-prog)
    (ip2k-start cpu +org+)
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (loop while (and (< n 200) (/= (ip2k-pc cpu) (end-pc)) (= (ip2k-stop cpu) 0))
            do (ip2k-step cpu)
               (setq n (+ n 1)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (ip2k-stop cpu)))
    (host-newline)
    (show-u8 "w" (ip2k-w cpu))
    (show-u8 "fr80" (aref (ip2k-fr cpu) #x80))
    (show-u8 "fr82" (aref (ip2k-fr cpu) #x82))
    (show-u8 "mulh" (aref (ip2k-fr cpu) +spr-mulh+))
    (show-u8 "status" (ip2k-status cpu))
    (host-newline)))

#-ctil (main)
