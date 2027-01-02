;;;; package.lisp - NVIDIA macro unit (nvmme), unifying mme and mme2
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.nvmme
  (:use :cl :core :lib)
  (:export
   ;; Model selection helpers
   #:nvmme-model
   #:nvmme-model-case
   #:nvmme-model-has
   #:nvmme-model-value
   ;; Unified nvmme entry points
   #:nvmme #:make-nvmme #:nvmme-decode #:nvmme-execute
   #:nvmme-start #:nvmme-step #:nvmme-run #:nvmme-pause #:nvmme-resume
   ;; Maxwell 32-bit MME symbols (model mme)
   #:mme #:make-mme #:mme-r #:mme-flags #:mme-maddr #:mme-pc #:mme-npc #:mme-nnpc #:mme-slot #:mme-took
   #:mme-exiting #:mme-running #:mme-exc #:mme-paused #:+mme-exc-none+ #:+mme-exc-illegal+ #:+mme-steps+
   #:*mme-steps* #:*mme-illegal* #:*mme-cut* #:*mme-alu-zero* #:mme-fetch #:mme-param #:mme-send #:mme-read
   #:mme-execute #:mme-exec-index #:mme-decode #:mme-dc-misses #:mme-dc-invalidate #:mme-dc-invalidate-slot
   #:mme-start #:mme-step #:mme-pause #:mme-run #:mme-resume
   ;; Turing+ 96-bit MME2 symbols (model mme2)
   #:mme2 #:make-mme2 #:mme2-r #:mme2-carry #:mme2-load0 #:mme2-load1 #:mme2-res0 #:mme2-res1 #:mme2-method
   #:mme2-incr #:mme2-base #:mme2-ip #:mme2-next #:mme2-ended #:mme2-ending #:mme2-took #:mme2-running #:mme2-paused
   #:mme2-loop-count #:mme2-loop-start #:mme2-loop-end #:mme2-steps
   #:+mme2-steps+ #:*mme2-steps* #:*mme2-cut* #:*mme2-illegal* #:*mme2-extended* #:*mme2-past-dram* #:*mme2-past-params*
   #:+mme2-dram-words+ #:mme2-code #:mme2-code-of #:mme2-word-order
   #:mme2-fetch #:mme2-param #:mme2-send #:mme2-state #:mme2-dread #:mme2-dwrite #:mme2-barrier
   #:mme2-execute #:mme2-decode #:mme2-insn-at #:mme2-start #:mme2-step #:mme2-pause #:mme2-run
   #:mme2-resume #:mme2-counts-reset))

(in-package :isa.nvmme)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nvmme-model ()
    "the active NVIDIA macro unit model name"
    (isa-model 'nvmme))
  (defun nvmme-key-is-model (k m)
    "whether clause key K matches model name M"
    (or (eq k t)
        (and (keywordp k) (string= (symbol-name k) (symbol-name m)))
        (and (consp k) (some (lambda (x) (string= (symbol-name x) (symbol-name m))) k)))))

(defmacro nvmme-model-case (&rest clauses)
  "expand to the clause matching the active nvmme model at macroexpansion time"
  (let* ((m (nvmme-model))
         (c (find-if (lambda (c) (nvmme-key-is-model (car c) m)) clauses)))
    (and c `(progn ,@(cdr c)))))

(defmacro nvmme-model-has (feature)
  "whether the active nvmme model provides FEATURE, as a compile-time constant"
  (and (model-has-all (nvmme-model) (list feature)) t))

(defmacro nvmme-model-value (key)
  "property KEY of the active nvmme model, as a compile-time constant"
  (model-prop (nvmme-model) key))
