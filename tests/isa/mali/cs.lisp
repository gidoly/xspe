;;;; cs.lisp - command stream instructions (CSF models) or job chains (job-manager models), both ways.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CSF: every CS instruction struct of the architecture is packed with random fields (16 each), decoded at
;;;; run time (MALI-CS-DECODE) and compile time, and read back; the opcodes of "CS Opcode" no struct has
;;;; are listed. Then a short stream as a queue would hold it, written with MALI-CS and decoded.
;;;; Job manager: a chain of three headers in a memory image, followed from the head.

(in-package :isa.mali)

(defvar *seed* #x9E3779B97F4A7C15)
(defun rnd64 ()
  (let ((x *seed*))
    (setq x (logxor x (ash x -12)))
    (setq x (ldb (byte 64 0) (logxor x (ash x 25))))
    (setq x (logxor x (ash x -27)))
    (setq *seed* x)
    (ldb (byte 64 0) (* x #x2545F4914F6CDD1D))))

(defun random-values (s)
  "random raw values of struct S's fields but the opcodes, each in its width (no modifier)"
  (loop for f in (mali-spec-fields (mali-struct-spec s))
        unless (or (member (first f) '("Opcode" "Sub Opcode") :test #'string=) (getf (nthcdr 4 f) :modifier)
                   (mali-enum-p (fourth f) (mali-arch)) (string= (fourth f) "bool"))
          collect (list (first f) (ldb (byte (1+ (- (third f) (second f))) 0) (rnd64)))))

(defun word-of (s vals)
  (let ((w (mali-pack s vals))) (logior (first w) (ash (second w) 32))))

(format t "model ~(~A~): v~D, ~(~A~)~%" (mali-model) (mali-arch) (mali-frontend))
(case (mali-frontend)
  (:csf
   (let ((forms (mali-cs-forms)) (bad 0) (n 0))
     (unless (= (length (core:isa-insn-list 'mali-csf)) (length forms))
       (error "mali-csf definsn count mismatch"))
     (unless (= (mali-cs-decode #xFF00000000000000) -1)
       (error "mali-cs-decode should reject opcode 0xFF"))
     (loop for f in forms for k from 0
           do (dotimes (i 16)
                (let* ((v (random-values (first f))) (w (word-of (first f) v)) (got (mali-cs-decode w)))
                  (incf n)
                  (cond ((/= got k) (incf bad) (format t "BAD ~A: ~16,'0X decodes to ~D~%" (first f) w got))
                        ((not (string= (first (mali-cs-read w)) (first f))) (incf bad)
                         (format t "BAD ~A: compile time reads ~A~%" (first f) (first (mali-cs-read w))))
                        ((not (every (lambda (x)
                                       ;; an int reads back signed: compare its bits
                                       (let ((got (second (assoc (first x) (cdr (mali-cs-read w)) :test #'string=)))
                                             (f (mali-field-spec (mali-struct-spec (first f)) (first x))))
                                         (and (integerp got)
                                              (= (second x) (ldb (byte (1+ (- (third f) (second f))) 0) got)))))
                                     v))
                         (incf bad) (format t "BAD ~A: ~16,'0X does not read back~%" (first f) w))))))
     (format t "~D instruction structs (~D told from others of their opcode by a field), ~D words, ~D wrong~%" (length forms)
             (count-if (function third) forms) n bad)
     (format t "opcodes no struct has:~{ ~A~}~%"
             (loop for v in (cddr (mali-enum-spec "CS Opcode"))
                   unless (find (second v) forms :key #'second) collect (first v))))
   ;; a queue's stream: r4:r5 = a buffer, r6 = 3, r6 += 5, store r6 at [r4:r5], nop
   (let ((r 6))
     (dolist (w (list (mali-cs "CS MOVE48" ("Destination" 4) ("Immediate" #x8000001000))
                      (mali-cs "CS MOVE32" ("Destination" r) ("Immediate" 3))
                      (mali-cs "CS ADD_IMM32" ("Destination" r) ("Source" r) ("Immediate" 5))
                      (mali-cs "CS STORE_MULTIPLE" ("Address" 4) ("Base Register" r) ("Mask" 1))
                      (mali-cs "CS NOP")))
       (let ((r (mali-cs-read w)))
         (format t "~16,'0X ~A ~S~%" w (first r) (remove-if (lambda (fv) (eql (second fv) 0)) (cdr r))))
       (mali-cs-say (mali-cs-decode w))
       (host-write-string (string #\Newline)))))
  (:jm
   (let ((mem (list (cons #x1000 (mali-jm-header ("Type" "Compute") ("Index" 1) ("Next" #x1080)))
                    (cons #x1080 (mali-jm-header ("Type" "Tiler") ("Index" 2) ("Dependency 1" 1) ("Next" #x1100)))
                    (cons #x1100 (mali-jm-header ("Type" "Fragment") ("Index" 3) ("Dependency 1" 2))))))
     (dolist (j (mali-jm-chain mem #x1000))
       (format t "job at ~X: ~A ~D after ~D ~D~%" (first j) (second j) (third j) (fourth j) (fifth j))))))
