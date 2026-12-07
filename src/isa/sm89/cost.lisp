;;;; cost.lisp - SM89 (and DocumentSASS) instruction scheduling cost & pairwise latency queries.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps SM89 instruction names (e.g. IADD3-RR, IMAD-WIDE-RR, UIADD3-RI, QMMA)
;;;; onto the scheduling classes and pairwise dependency matrices of a
;;;; DocumentSASS cost model (cost/sm89.lisp, sm89-sass; also works on sm86-sass
;;;; and the other SM models in src/isa/cuda/cost/).

(in-package :isa.sm89)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *sm89-form-suffixes* '("-RR" "-RI" "-RC" "-IR" "-CR" "-UR" "-RU" "-U" "-IDX")
    "Operand-form suffixes stripped to obtain the canonical SASS mnemonic.")

  (defun sm89-mnemonic-base (op)
    "Canonical uppercase SASS mnemonic string for instruction symbol or string OP."
    (let* ((s (string-upcase (if (symbolp op) (symbol-name op) op)))
           (n (length s)))
      (dolist (suf *sm89-form-suffixes*)
        (let ((sl (length suf)))
          (when (and (> n sl) (string= suf (subseq s (- n sl))))
            (setq s (subseq s 0 (- n sl)) n (length s))
            (return))))
      (cond
        ((or (string= s "IMAD-WIDE") (string= s "IMAD-HI")) "IMAD")
        ((or (string= s "UIMAD-WIDE") (string= s "UIMAD-HI")) "UIMAD")
        (t s))))

  (defun sm89-op-sets-of (op &optional (model 'sm89-sass))
    "List of scheduling op-set keywords in MODEL that contain OP's canonical mnemonic."
    (let* ((m (find-cost-model model))
           (mnem (sm89-mnemonic-base op))
           (op-sets (getf (costm-props m) :op-sets))
           (out nil))
      (dolist (entry op-sets (nreverse out))
        (when (member mnem (cdr entry) :test #'string=)
          (push (car entry) out)))))

  (defun sm89-op-class (op &optional (model 'sm89-sass))
    "Primary defcostmodel row class keyword for OP in MODEL (e.g. :fxu-ops, :imad-op, :udp-subset)."
    (let ((m (find-cost-model model)))
      (dolist (cls (sm89-op-sets-of op m))
        (when (and (not (member cls '(:mio-cbu-ops :all-ops :all-ops-without-cbu)))
                   (cost-class-entry m cls))
          (return-from sm89-op-class cls)))
      (dolist (cls (sm89-op-sets-of op m))
        (when (cost-class-entry m cls)
          (return-from sm89-op-class cls)))
      nil))

  (defun sm89-op-pipe (op &optional (model 'sm89-sass))
    "Hardware execution pipe keyword for OP in MODEL (e.g. :int-pipe, :fmalighter-pipe, :udp-pipe)."
    (dolist (cls (sm89-op-sets-of op model))
      (let* ((name (symbol-name cls))
             (len (length name)))
        (when (and (> len 5) (string= "-PIPE" (subseq name (- len 5))))
          (return-from sm89-op-pipe cls))))
    nil)

  (defun sm89-insn-cost (op &optional (model 'sm89-sass))
    "-> (values cost-entry class) for SASS instruction OP under MODEL."
    (let* ((m (find-cost-model model))
           (cls (sm89-op-class op m)))
      (values (and cls (cost-class-entry m cls)) cls)))

  (defun sm89-insn-cost-units (op &optional (model 'sm89-sass))
    "Integer BURS cost units (round(1000*rtp) + round(lat)) for OP under MODEL."
    (cost-units (sm89-insn-cost op model)))

  (defun sm89-pair-latency (producer consumer &key (table :true-gpr) (model 'sm89-sass))
    "Pairwise scheduling latency in SM cycles from PRODUCER to CONSUMER in TABLE
     (:true-gpr, :output-gpr, :anti-gpr, :true-ugpr, :true-pred, :true-upred, ...).
     PRODUCER and CONSUMER may be instruction names/mnemonics or op-set keywords.
     Returns NIL if no pairwise entry exists in TABLE."
    (let* ((m (find-cost-model model))
           (mat (getf (costm-props m) table))
           (p-sets (if (keywordp producer) (list producer) (sm89-op-sets-of producer m)))
           (c-sets (if (keywordp consumer) (list consumer) (sm89-op-sets-of consumer m))))
      (dolist (ps p-sets)
        (let ((row (assoc ps mat)))
          (when row
            (dolist (cs c-sets)
              (let ((cell (assoc cs (cdr row))))
                (when cell
                  (return-from sm89-pair-latency (second cell))))))))
      nil)))
