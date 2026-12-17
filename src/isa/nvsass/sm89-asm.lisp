;;;; asm.lisp - assembling SM89 words and programs from named fields, and listing a word.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *sm89-asm-defaults*
    '((:pred . 7) (:p . 7) (:q . 7) (:pred-d . 7) (:pred-dn . 7)
      (:pred-s . 7) (:pred-lo . 7) (:pred-a . 7) (:pred-b . 7) (:pred-c . 7)
      (:carry-0 . 7) (:carry-0-not . 1) (:carry-1 . 7) (:carry-1-not . 1)
      (:pred-s-all . 15) (:pred-x . 7) (:pred-x-not . 1) (:lanes . 15)
      (:pp . 7) (:pu . 7) (:scale . 4) (:rd2 . 255))
    "default field values when omitted by the caller")

  (defun sm89-field-keys (name)
    (mapcar (lambda (x) (intern (symbol-name (first x)) :keyword)) (insn-fields (find-insn 'sm89 name))))

  (defun sm89-unknown-fields (name fields)
    (let ((have (sm89-field-keys name)))
      (loop for (k) on fields by #'cddr
            unless (or (member k have) (member k '(:stall :yield :wr-bar :rd-bar :wait-mask :reuse)))
              collect k)))

  (defun sm89-assemble (name &rest fields)
    "Assemble SM89 instruction NAME with FIELDS (and optional scheduling control keywords
     :stall :yield :wr-bar :rd-bar :wait-mask :reuse)."
    (let ((f nil) (have (sm89-field-keys name))
          (stall 0) (yield 0) (wr-bar 7) (rd-bar 7) (wait-mask 0) (reuse 0) (has-ctrl nil))
      (when (sm89-unknown-fields name fields)
        (error "sm89-assemble: ~(~A~) has no field ~S" name (first (sm89-unknown-fields name fields))))
      (loop for (k v) on fields by #'cddr do
        (case k
          (:stall (setq stall v has-ctrl t))
          (:yield (setq yield v has-ctrl t))
          (:wr-bar (setq wr-bar v has-ctrl t))
          (:rd-bar (setq rd-bar v has-ctrl t))
          (:wait-mask (setq wait-mask v has-ctrl t))
          (:reuse (setq reuse v has-ctrl t))
          (t (setq f (append f (list k v))))))
      (dolist (d *sm89-asm-defaults*)
        (when (and (member (car d) have) (eq (getf f (car d) :none) :none))
          (setf (getf f (car d)) (cdr d))))
      (logior (apply #'isa-encode 'sm89 name f)
              (if (or (and (member name *sm89-ualu*) (not (member name '(umov-ir umov-ur))))
                      (sm89-enc-field-p name 'ub) (sm89-enc-field-p name 'uc))
                  (ash 1 91)
                  0)
              (if has-ctrl (sm89-ctrl-pack stall yield wr-bar rd-bar wait-mask reuse) 0))))

  (defun sm89-program (items &key (code 0))
    (let ((labels nil) (insns nil) (n 0))
      (dolist (it items)
        (if (symbolp it)
            (push (cons it (+ code (* 16 n))) labels)
            (progn (push it insns) (incf n))))
      (let ((words (make-array n :initial-element 0)) (k 0))
        (dolist (it (nreverse insns))
          (let ((fields (copy-list (cdr it))))
            (loop for (key v) on fields by #'cddr
                  when (and (consp v) (eq (car v) :to))
                    do (setf (getf fields key)
                             (or (cdr (assoc (second v) labels)) (error "sm89-program: no label ~S" (second v)))))
            (setf (aref words k) (apply #'sm89-assemble (car it) fields))
            (incf k)))
        (values words (reverse labels)))))

  (defun sm89-disassemble (word)
    (isa-listing 'sm89 word)))
