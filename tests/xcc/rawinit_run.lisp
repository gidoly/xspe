;;;; rawinit_run.lisp - execute tests/xcc/rawinit.c's check(0..3) in the cbc evaluator
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.cbc)

(defconstant +stack+ #x80000)
(defconstant +stop+ #x8000)

(defvar *cpu* (make-cbc))
(declaim (type cbc *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*) (fail 0))
    (declare (type (unsigned-byte 32) fail))
    (dotimes (i (length *cc-image*))
      (cbc-store 64 (+ +cc-base+ (* 8 i)) (aref *cc-image* i)))
    (cbc-store 64 +stop+ #x3F00000000000000)
    (dotimes (k 4)
      (setf (aref (cbc-r cpu) 0) k
            (aref (cbc-r cpu) 254) +stop+
            (aref (cbc-r cpu) 255) +stack+
            (cbc-exc cpu) 0
            (cbc-pc cpu) +cc-check+)
      (cbc-run cpu 100000)
      (unless (and (= (cbc-pc cpu) +stop+) (= (aref (cbc-r cpu) 255) +stack+) (= (aref (cbc-r cpu) 0) 0))
        (setq fail (+ fail 1))
        (host-write-string "FAIL k=")
        (host-write-dec k)
        (host-write-string " r0=")
        (host-write-hex (aref (cbc-r cpu) 0) 16)
        (host-write-string " exc=")
        (host-write-dec (cbc-exc cpu))
        (host-newline)))
    (when (= fail 0)
      (host-write-string "rawinit-ok")
      (host-newline))))

(main)
