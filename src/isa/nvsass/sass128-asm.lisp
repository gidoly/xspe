;;;; sass128-asm.lisp - Unified 128-bit NVSASS assembler, program layout, and disassembler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sass128-asm-defaults*
    '((:pred . 7) (:p . 7) (:q . 7) (:pred-d . 7) (:pred-dn . 7)
      (:pred-s . 7) (:pred-lo . 7) (:pred-a . 7) (:pred-b . 7) (:pred-c . 7)
      (:carry-0 . 7) (:carry-0-not . 1) (:carry-1 . 7) (:carry-1-not . 1)
      (:pred-s-all . 15) (:pred-x . 7) (:pred-x-not . 1) (:lanes . 15)
      (:pp . 7) (:pu . 7) (:scale . 4) (:rd2 . 255))
    "Default field values omitted by assembler callers."))

(defmacro define-sass128-asm (isa)
  "Define <ISA>-ASSEMBLE, <ISA>-PROGRAM, <ISA>-DISASSEMBLE, and field helpers for ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (defaults-var (%sass128-gvar isa-sym "-ASM-DEFAULTS"))
         (keys-fn (%sass128-sym isa-sym "-FIELD-KEYS"))
         (unk-fn (%sass128-sym isa-sym "-UNKNOWN-FIELDS"))
         (asm-fn (%sass128-sym isa-sym "-ASSEMBLE"))
         (prog-fn (%sass128-sym isa-sym "-PROGRAM"))
         (dis-fn (%sass128-sym isa-sym "-DISASSEMBLE"))
         (ualu-var (%sass128-gvar isa-sym "-UALU"))
         (field-fn (%sass128-sym isa-sym "-ENC-FIELD-P"))
         (err-unk (concatenate 'string (string-downcase (symbol-name isa-sym)) "-assemble: ~(~A~) has no field ~S"))
         (err-lbl (concatenate 'string (string-downcase (symbol-name isa-sym)) "-program: no label ~S")))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (defparameter ,defaults-var
         (append *sass128-asm-defaults*
                 ,(if (eq isa-sym 'sm86) ''((:cond . 7)) nil))
         "Model-specific default field values omitted by assembler callers.")

       (defun ,keys-fn (name)
         (mapcar (lambda (x) (intern (symbol-name (first x)) :keyword))
                 (insn-fields (find-insn ',isa-sym name))))

       (defun ,unk-fn (name fields)
         (let ((have (,keys-fn name)))
           (loop for (k) on fields by #'cddr
                 unless (or (member k have)
                            (member k '(:stall :yield :wr-bar :rd-bar :wait-mask :reuse)))
                   collect k)))

       (defun ,asm-fn (name &rest fields)
         (let ((f nil) (have (,keys-fn name))
               (stall 0) (yield 0) (wr-bar 7) (rd-bar 7) (wait-mask 0) (reuse 0) (has-ctrl nil))
           (when (,unk-fn name fields)
             (error ,err-unk name (first (,unk-fn name fields))))
           (loop for (k v) on fields by #'cddr do
             (case k
               (:stall (setq stall v has-ctrl t))
               (:yield (setq yield v has-ctrl t))
               (:wr-bar (setq wr-bar v has-ctrl t))
               (:rd-bar (setq rd-bar v has-ctrl t))
               (:wait-mask (setq wait-mask v has-ctrl t))
               (:reuse (setq reuse v has-ctrl t))
               (t (setq f (append f (list k v))))))
           (dolist (d ,defaults-var)
             (when (and (member (car d) have) (eq (getf f (car d) :none) :none))
               (setf (getf f (car d)) (cdr d))))
           (logior (apply #'isa-encode ',isa-sym name f)
                   (if (or (and (member name ,ualu-var) (not (member name '(umov-ir umov-ur))))
                           (,field-fn name 'ub) (,field-fn name 'uc))
                       (ash 1 91)
                       0)
                   (if has-ctrl (sass128-ctrl-pack stall yield wr-bar rd-bar wait-mask reuse) 0))))

       (defun ,prog-fn (items &key (code 0))
         (let ((labels nil) (insns nil) (n 0))
           (dolist (it items)
             (if (symbolp it)
                 (push (cons it (+ code (* 16 n))) labels)
                 (progn (push it insns) (incf n))))
           (let ((words (make-array n :initial-element 0)) (k 0))
             (dolist (it (nreverse insns))
               (let ((fields (copy-list (cdr it)))
                     (pc (+ code (* 16 k))))
                 (loop for (key v) on fields by #'cddr
                       when (and (consp v) (eq (car v) :to))
                         do (let ((at (or (cdr (assoc (second v) labels))
                                          (error ,err-lbl (second v)))))
                              (setf (getf fields key)
                                    ,(if (eq isa-sym 'sm86)
                                         `(if (eq key :target)
                                              (ldb (byte 48 0) (ash (- at (+ pc 16)) -2))
                                              at)
                                         'at))))
                 (setf (aref words k) (apply #',asm-fn (car it) fields))
                 (incf k)))
             (values words (reverse labels)))))

       (defun ,dis-fn (word)
         (isa-listing ',isa-sym word)))))

(defmacro define-sass128-asm-for-model ()
  `(define-sass128-asm ,(%sass128-sym (nvsass-model))))

(define-sass128-asm-for-model)
