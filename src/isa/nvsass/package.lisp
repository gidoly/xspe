;;;; package.lisp - Unified NVIDIA SASS shader ISA (nvsass), consolidating sm53, sm86, and sm89+
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.nvsass
  (:use :cl :core)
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
   #:nvsass-sm89
   ;; SM89 state (sm89-state.lisp)
   #:sm89 #:make-sm89 #:sm89-p #:copy-sm89 #:sm89-r #:sm89-pr #:sm89-local #:sm89-lane #:+warp+
   #:sm89-warp #:make-sm89-warp #:sm89-warp-lanes #:sm89-warp-mask #:sm89-warp-pc #:sm89-warp-exc
   #:sm89-warp-diverged
   #:*sm89-ur* #:*sm89-up* #:*sm89-cb* #:*sm89-shared* #:*sm89-isbe* #:+isbe-words+
   #:sm89-pc #:sm89-npc #:sm89-exc #:sm89-done #:sm89-killed #:sm89-ain #:sm89-aout #:sm89-sv
   #:sm89-gs-emits #:sm89-gs-cuts #:sm89-gs-stream #:sm89-stub-active
   #:+exc-none+ #:+exc-illegal+ #:+exc-refused+ #:+attr-words+
   ;; SM89 scheduling control-code bits 105..125 (sm89-state.lisp)
   #:sm89-ctrl-stall #:sm89-ctrl-yield #:sm89-ctrl-wr-bar #:sm89-ctrl-rd-bar
   #:sm89-ctrl-wait-mask #:sm89-ctrl-reuse #:sm89-ctrl-pack
   ;; SM89 encodings (sm89-defsm.lisp, gen/sm89-enc.lisp)
   #:defsm89enc #:defsm89 #:sm89-encoding #:sm89-encodings #:sm89-alu-encodings
   #:defsm89-alu #:*sm89-uniform-guarded*
   ;; SM89 guest role (sm89-exec.lisp)
   #:sm89-execute #:sm89-decode #:sm89-lane-step #:sm89-warp-step #:sm89-warp-run
   ;; SM89 texture/surface hooks (sm89-tex.lisp)
   #:sm89-tex-sample-grad #:sm89-tex-lod #:sm89-surf-load #:sm89-surf-store #:sm89-surf-atom
   ;; SM89 assembler (sm89-asm.lisp)
   #:sm89-assemble #:sm89-program #:sm89-disassemble
   ;; SM89 host role runtime emitter (sm89-enc.lisp)
   #:sm89-encoder-name #:sm89-set-ctrl #:sm89-with-ctrl #:sm89-emit128 #:sm89-emit128-ctrl
   #:sm89-module #:make-sm89-module #:sm89m-words #:sm89m-count #:sm89m-next-reg #:sm89m-next-pred #:sm89m-overflow
   #:sm89-alloc-reg #:sm89-alloc-pred #:sm89-push-word #:sm89-push-word-ctrl
   #:sm89-module-bytes #:sm89-module-words #:sm89-encode-word))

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
