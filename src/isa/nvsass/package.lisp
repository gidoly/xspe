;;;; package.lisp - Unified NVIDIA SASS shader ISA (nvsass), consolidating sm53, sm86, and sm89+
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.nvsass
  (:use :cl :core :lib)
  (:export
   ;; Model selection helpers
   #:nvsass-model
   #:nvsass-model-case
   #:nvsass-model-has
   #:nvsass-model-value
   ;; DocumentSASS scheduling cost & latency query API
   #:nvsass-default-cost-model
   #:nvsass-mnemonic-base
   #:nvsass-op-sets-of
   #:nvsass-op-class
   #:nvsass-op-pipe
   #:nvsass-insn-cost
   #:nvsass-insn-cost-units
   #:nvsass-pair-latency
   #:nvsass-pipeline-occupancy
   ;; Cost model names
   #:nvsass-sm86
   #:nvsass-sm89))

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nvsass-model ()
    "the active NVIDIA SASS shader model name"
    (isa-model 'nvsass))

  (defun nvsass-key-is-model (k m)
    "whether clause key K matches model name M"
    (or (eq k t)
        (and (keywordp k) (string= (symbol-name k) (symbol-name m)))
        (and (consp k) (some (lambda (x) (string= (symbol-name x) (symbol-name m))) k)))))

(defmacro nvsass-model-case (&rest clauses)
  "expand to the clause matching the active nvsass model at macroexpansion time"
  (let* ((m (nvsass-model))
         (c (find-if (lambda (c) (nvsass-key-is-model (car c) m)) clauses)))
    (and c `(progn ,@(cdr c)))))

(defmacro nvsass-model-has (feature)
  "whether the active nvsass model provides FEATURE, as a compile-time constant"
  (and (model-has-all (nvsass-model) (list feature)) t))

(defmacro nvsass-model-value (key)
  "property KEY of the active nvsass model, as a compile-time constant"
  (let ((v (model-prop (nvsass-model) key)))
    (if (or (consp v) (and (symbolp v) (not (keywordp v)) v (not (eq v t)))) `',v v)))
