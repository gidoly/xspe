;;;; defbeam.lisp - DEFBEAM macro generating per-model DEFINSN rows from optab.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *beam-defined* nil "Mnemonics registered via DEFBEAM")

  (defun beam-encoding (o)
    "MSB-to-LSB 64-bit encoding: [63:32 imm32] [31:24 rs2] [23:16 rs1] [15:8 rd] [7:0 opcode]."
    (let ((fs (beam-op-fields o)))
      (format nil "~A ~A ~A ~A ~8,'0B"
              (if (member 'imm32 fs) "imm32:32" (make-string 32 :initial-element #\-))
              (if (member 'rs2 fs) "rs2:8" "--------")
              (if (member 'rs1 fs) "rs1:8" "--------")
              (if (member 'rd fs)  "rd:8"  "--------")
              (beam-op-opcode o))))

  (defun beam-entry-models (features)
    (remove-if-not (lambda (m) (every (lambda (f) (beam-model-has m f)) features)) (beam-models)))

  (defun beam-trap-form (traps body)
    (if (null traps)
        body
        (destructuring-bind (test kind &rest args) (first traps)
          `(if ,test (raise ,kind ,@args) ,(beam-trap-form (rest traps) body))))))

(defmacro xreg (idx) `(reg x ,idx))
(defmacro set-xreg (idx val) `(set-reg x ,idx (wrap 64 ,val)))
(defmacro freg (idx) `(reg f (logand ,idx 31)))
(defmacro set-freg (idx val) `(set-reg f (logand ,idx 31) (wrap 64 ,val)))
(defmacro yslot (idx) `(aref (beam-stack cpu) (logand (+ (reg e) 1 ,idx) 4095)))
(defmacro set-yslot (idx val) `(setf (aref (beam-stack cpu) (logand (+ (reg e) 1 ,idx) 4095)) (wrap 64 ,val)))

(defmacro defbeam (mnemonic &rest options-and-body)
  (let ((traps nil) (features nil) (body options-and-body) (forms nil))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (let ((opt (pop body)))
               (ecase (car opt)
                 (:trap (setq traps (append traps (cdr opt))))
                 (:feature (setq features (append features (cdr opt)))))))
    (let ((o (beam-op mnemonic)))
      (dolist (m (beam-entry-models features))
        (push `(definsn ,(beam-model-isa m) ,(beam-op-mnemonic o) ,(beam-encoding o)
                 (:asm ,(string-downcase (symbol-name (beam-op-mnemonic o)))
                       ,@(beam-op-fields o))
                 (:doc ,(beam-op-doc o))
                 ,(beam-trap-form traps `(progn ,@body)))
              forms)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (pushnew ',(beam-op-mnemonic (beam-op mnemonic)) *beam-defined*))
       ,@(nreverse forms)
       ',mnemonic)))
