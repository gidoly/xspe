;;;; cost.lisp - Unified NVIDIA SASS (DocumentSASS) scheduling cost & pairwise latency queries.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps SASS instruction names (e.g. IADD3-RR, IMAD-WIDE-RR, UIADD3-RI, QMMA)
;;;; onto the scheduling classes, execution pipes, pipeline occupancies, and
;;;; pairwise dependency matrices of the active or requested nvsass cost model.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *nvsass-form-suffixes* '("-RR" "-RI" "-RC" "-IR" "-CR" "-UR" "-RU" "-U" "-IDX")
    "Operand-form suffixes stripped to obtain the canonical SASS mnemonic.")

  (defun nvsass-default-cost-model ()
    "Default DocumentSASS cost model symbol for the active nvsass model when loaded, or NIL."
    (let ((cm (model-prop (nvsass-model) :cost-model)))
      (and cm (find-cost-model cm nil) cm)))

  (defun %nvsass-cost-model (model)
    "Resolve MODEL symbol or cost-model struct cleanly, returning NIL if not loaded."
    (and model (find-cost-model model nil)))

  (defun nvsass-mnemonic-base (op)
    "Canonical uppercase SASS mnemonic string for instruction symbol or string OP."
    (let* ((s (string-upcase (if (symbolp op) (symbol-name op) op)))
           (n (length s)))
      (dolist (suf *nvsass-form-suffixes*)
        (let ((sl (length suf)))
          (when (and (> n sl) (string= suf (subseq s (- n sl))))
            (setq s (subseq s 0 (- n sl)) n (length s))
            (return))))
      (cond
        ((or (string= s "IMAD-WIDE") (string= s "IMAD-HI")) "IMAD")
        ((or (string= s "UIMAD-WIDE") (string= s "UIMAD-HI")) "UIMAD")
        (t s))))

  (defun nvsass-op-sets-of (op &optional (model (nvsass-default-cost-model)))
    "List of scheduling op-set keywords in MODEL that contain OP's canonical mnemonic."
    (let ((m (%nvsass-cost-model model)))
      (when m
        (let ((mnem (nvsass-mnemonic-base op))
              (op-sets (getf (costm-props m) :op-sets))
              (out nil))
          (dolist (entry op-sets (nreverse out))
            (when (member mnem (cdr entry) :test #'string=)
              (push (car entry) out)))))))

  (defun nvsass-op-class (op &optional (model (nvsass-default-cost-model)))
    "Primary defcostmodel row class keyword for OP in MODEL (e.g. :fxu-ops, :imad-op, :udp-subset)."
    (let ((m (%nvsass-cost-model model)))
      (when m
        (dolist (cls (nvsass-op-sets-of op m))
          (when (and (not (member cls '(:mio-cbu-ops :all-ops :all-ops-without-cbu)))
                     (cost-class-entry m cls))
            (return-from nvsass-op-class cls)))
        (dolist (cls (nvsass-op-sets-of op m))
          (when (cost-class-entry m cls)
            (return-from nvsass-op-class cls)))
        nil)))

  (defun nvsass-op-pipe (op &optional (model (nvsass-default-cost-model)))
    "Hardware execution pipe keyword for OP in MODEL (e.g. :int-pipe, :fmalighter-pipe, :udp-pipe)."
    (let ((m (%nvsass-cost-model model)))
      (when m
        (dolist (cls (nvsass-op-sets-of op m))
          (let* ((name (symbol-name cls))
                 (len (length name)))
            (when (and (> len 5) (string= "-PIPE" (subseq name (- len 5))))
              (return-from nvsass-op-pipe cls))))
        nil)))

  (defun nvsass-insn-cost (op &optional (model (nvsass-default-cost-model)))
    "-> (values cost-entry class) for SASS instruction OP under MODEL."
    (let ((m (%nvsass-cost-model model)))
      (when m
        (let ((cls (nvsass-op-class op m)))
          (values (and cls (cost-class-entry m cls)) cls)))))

  (defun nvsass-insn-cost-units (op &optional (model (nvsass-default-cost-model)))
    "Integer BURS cost units (round(1000*rtp) + round(lat)) for OP under MODEL, or NIL."
    (let ((entry (nvsass-insn-cost op model)))
      (and entry (cost-units entry))))

  (defun nvsass-pair-latency (producer consumer &key (table :true-gpr) (model (nvsass-default-cost-model)))
    "Pairwise scheduling latency in SM cycles from PRODUCER to CONSUMER in TABLE
     (:true-gpr, :output-gpr, :anti-gpr, :true-ugpr, :true-pred, :true-upred, ...).
     PRODUCER and CONSUMER may be instruction names/mnemonics or op-set keywords.
     Returns NIL if MODEL is NIL or no pairwise entry exists in TABLE."
    (let ((m (%nvsass-cost-model model)))
      (when m
        (let* ((mat (getf (costm-props m) table))
               (p-sets (if (keywordp producer) (list producer) (nvsass-op-sets-of producer m)))
               (c-sets (if (keywordp consumer) (list consumer) (nvsass-op-sets-of consumer m))))
          (dolist (ps p-sets)
            (let ((row (assoc ps mat)))
              (when row
                (dolist (cs c-sets)
                  (let ((cell (assoc cs (cdr row))))
                    (when cell
                      (return-from nvsass-pair-latency (second cell))))))))
          nil))))

  (defun nvsass-pipeline-occupancy (op &optional (model (nvsass-default-cost-model)))
    "-> (values resource-keyword cycles) from MODEL's :pipeline-occupancy table for OP, or NIL."
    (let ((m (%nvsass-cost-model model)))
      (when m
        (let* ((occ (getf (costm-props m) :pipeline-occupancy))
               (sets (nvsass-op-sets-of op m))
               (primary (nvsass-op-class op m)))
          (when primary
            (let ((hit (assoc primary occ)))
              (when hit
                (return-from nvsass-pipeline-occupancy (values (second hit) (third hit))))))
          (dolist (cls sets)
            (unless (member cls '(:all-ops :all-ops-without-bar :all-ops-without-cbu :mio-cbu-ops))
              (let ((hit (assoc cls occ)))
                (when hit
                  (return-from nvsass-pipeline-occupancy (values (second hit) (third hit)))))))
          (dolist (cls sets)
            (let ((hit (assoc cls occ)))
              (when hit
                (return-from nvsass-pipeline-occupancy (values (second hit) (third hit))))))
          nil)))))
