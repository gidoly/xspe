;;;; cevax_prog.lisp - CEVA-X DSP guest program (BKREP MAC loop, vector add, halt)
;;;;                   for both eval and C99 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defconstant +cevax-org+ 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cevax-prog-forms*
    '(start
      (s.mov #x1B modg)
      (s.mov #x00020003 a0)
      (s.mov #x00040005 a1)
      (s.mov 2 a2)
      (sq.mov a2 lci0)
      (s.mov 0 a3)
      (sq.bkrep lci0 loop_end)
      (m0.mac a0l a1l a3)
      loop_end
      (sc.mov #x8000 r0)
      (ls0.st a3 (r0))
      (halt))))

(defun cevax-show-u32 (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(defvar *cevax-cpu* (make-cevax))
(declaim (type cevax *cevax-cpu*))

(defmacro cevax-store-prog ()
  `(progn ,@(loop for b in (cevax-assemble *cevax-prog-forms* +cevax-org+)
                  for a from +cevax-org+
                  collect `(mem-write 8 ,a ,b :little))))

(define-entry main "main" ()
  (let ((cpu *cevax-cpu*))
    (cevax-reset cpu +cevax-org+)
    (cevax-store-prog)
    (let ((n (cevax-run cpu 100)))
      (declare (type (unsigned-byte 32) n))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " stop ")
      (host-write-dec (cevax-stop cpu)))
    (host-newline)
    (cevax-show-u32 "a3" (logand (cevax-a-get cpu 3) #xFFFFFFFF))
    (cevax-show-u32 "mem8000" (mem-read 32 #x8000 :little))
    (cevax-show-u32 "r0" (aref (cevax-r cpu) 0))
    (host-newline)))

#-ctil (main)
