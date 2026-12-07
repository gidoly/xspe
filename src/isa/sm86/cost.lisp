;;;; cost.lisp - SM86 instruction scheduling cost & pairwise latency queries ([DOCUMENTSASS]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sm86)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *sm86-form-suffixes* '("-RR" "-RI" "-RC" "-IR" "-CR" "-UR" "-RU" "-U" "-IDX"))

  (defun sm86-mnemonic-base (op)
    (let* ((s (string-upcase (if (symbolp op) (symbol-name op) op)))
           (n (length s)))
      (dolist (suf *sm86-form-suffixes*)
        (let ((sl (length suf)))
          (when (and (> n sl) (string= suf (subseq s (- n sl))))
            (setq s (subseq s 0 (- n sl)) n (length s))
            (return))))
      (cond
        ((or (string= s "IMAD-WIDE") (string= s "IMAD-HI")) "IMAD")
        ((or (string= s "UIMAD-WIDE") (string= s "UIMAD-HI")) "UIMAD")
        (t s))))

  (defun sm86-op-sets-of (op &optional (model 'sm86-sass))
    (let* ((m (find-cost-model model))
           (mnem (sm86-mnemonic-base op))
           (op-sets (getf (costm-props m) :op-sets))
           (out nil))
      (dolist (entry op-sets (nreverse out))
        (when (member mnem (cdr entry) :test #'string=)
          (push (car entry) out)))))

  (defun sm86-op-class (op &optional (model 'sm86-sass))
    (let ((m (find-cost-model model)))
      (dolist (cls (sm86-op-sets-of op m))
        (when (and (not (member cls '(:mio-cbu-ops :all-ops :all-ops-without-cbu)))
                   (cost-class-entry m cls))
          (return-from sm86-op-class cls)))
      (dolist (cls (sm86-op-sets-of op m))
        (when (cost-class-entry m cls)
          (return-from sm86-op-class cls)))
      nil))

  (defun sm86-op-pipe (op &optional (model 'sm86-sass))
    (dolist (cls (sm86-op-sets-of op model))
      (let* ((name (symbol-name cls))
             (len (length name)))
        (when (and (> len 5) (string= "-PIPE" (subseq name (- len 5))))
          (return-from sm86-op-pipe cls))))
    nil)

  (defun sm86-insn-cost (op &optional (model 'sm86-sass))
    (let* ((m (find-cost-model model))
           (cls (sm86-op-class op m)))
      (values (and cls (cost-class-entry m cls)) cls)))

  (defun sm86-pair-latency (producer consumer &key (table :true-gpr) (model 'sm86-sass))
    (let* ((m (find-cost-model model))
           (mat (getf (costm-props m) table))
           (p-sets (if (keywordp producer) (list producer) (sm86-op-sets-of producer m)))
           (c-sets (if (keywordp consumer) (list consumer) (sm86-op-sets-of consumer m))))
      (dolist (ps p-sets)
        (let ((row (assoc ps mat)))
          (when row
            (dolist (cs c-sets)
              (let ((cell (assoc cs (cdr row))))
                (when cell
                  (return-from sm86-pair-latency (second cell))))))))
      nil)))
