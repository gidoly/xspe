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
   #:nvsass-grv-kind-costs
   #:nvsass-grv-leaf-cost
   #:nvsass-grv-leaf-key
   ;; Cost model names
   #:nvsass-sm75
   #:nvsass-sm80
   #:nvsass-sm86
   #:nvsass-sm89
   #:nvsass-sm90
   #:nvsass-sm100
   #:nvsass-sm103
   #:nvsass-sm110
   #:nvsass-sm120
   ;; SM53 state (sm53-state.lisp)
   #:sm53 #:make-sm53 #:sm53-p #:copy-sm53 #:sm53-r #:sm53-pr #:sm53-cc #:sm53-local #:sm53-lane
   #:sm53-pc #:sm53-npc #:sm53-exc #:+exc-crs+
   #:sm53-crs-kind #:sm53-crs-target #:sm53-crs-depth #:sm53-done #:sm53-killed #:sm53-code #:sm53-region
   #:sm53-ain #:sm53-aout #:sm53-sv #:sm53-pix
   #:+crs-depth+ #:+crs-sync+ #:+crs-brk+ #:+crs-cont+ #:+crs-exit+ #:+crs-call+
   #:sm53-warp #:make-sm53-warp #:sm53-warp-lanes #:sm53-warp-mask #:sm53-warp-pc #:sm53-warp-exc
   #:*sm53-cb* #:*sm53-shfl-ra* #:*sm53-shfl-lanes*
   ;; SM53 encodings (sm53-defsm.lisp, gen/sm53-enc.lisp)
   #:defsm53enc #:defsm53 #:sm53-encoding #:sm53-encodings
   ;; SM53 guest role (sm53-exec.lisp)
   #:sm53-execute #:sm53-decode #:sm53-lane-step #:sm53-warp-step #:sm53-warp-start #:sm53-warp-run
   #:*sm53-xl-names*
   ;; SM53 assembler (sm53-asm.lisp)
   #:sm53-assemble #:sm53-program #:sm53-disassemble #:+sm53-sched-word+
   ;; SM86 state (sm86-state.lisp)
   #:sm86 #:make-sm86 #:sm86-p #:copy-sm86 #:sm86-r #:sm86-pr #:sm86-local #:sm86-lane
   #:sm86-warp #:make-sm86-warp #:sm86-warp-lanes #:sm86-warp-mask #:sm86-warp-pc #:sm86-warp-exc
   #:*sm86-ur* #:*sm86-up* #:*sm86-cb* #:*sm86-isbe*
   #:sm86-pc #:sm86-npc #:sm86-done #:sm86-killed #:sm86-exc #:sm86-ain #:sm86-aout #:sm86-sv
   #:sm86-gs-emits #:sm86-gs-cuts #:sm86-gs-stream #:sm86-stub-active
   ;; SM86 encodings (sm86-defsm.lisp, gen/sm86-enc.lisp)
   #:defsm86enc #:defsm86 #:sm86-encoding #:sm86-encodings #:defsm86-alu #:*sm86-uniform-guarded*
   ;; SM86 guest role (sm86-exec.lisp)
   #:sm86-execute #:sm86-decode #:sm86-guard #:sm86-uniform-guard-p
   #:sm86-lane-step #:sm86-warp-start #:sm86-warp-step #:sm86-warp-run
   ;; SM86 assembler (sm86-asm.lisp)
   #:sm86-assemble #:sm86-program #:sm86-disassemble
   ;; SM86 host interface, modifier sets, handle tracking and SPH v4 (sass128-host.lisp)
   #:*sm86-modifier-sets* #:*sm86-xl-names*
   #:sm86-btag-make #:sm86-btag-mode #:sm86-btag-op #:sm86-btag-bank1 #:sm86-btag-off1
   #:sm86-btag-bank2 #:sm86-btag-off2 #:sm86-btag-imm #:sm86-track-handle
   #:+sph4-words+ #:+sph-type-vtg+ #:+sph-type-ps+
   #:+sph4-refused-output+ #:+sph4-refused-input+ #:+sph4-refused-interp+
   #:+sph4-refused-type+ #:+sph4-refused-room+ #:*sm86-sph4-refused*
   #:sm86-sph4-input #:sm86-sph4-output #:sm86-sph4-dual #:sm86-sph4-iface #:sm86-sph4-mesh-iface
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
   ;; SM89 host role runtime emitter (sm89-enc.lisp, sm89-enc64.lisp)
   #:sm89-encoder-name #:sm89-set-ctrl #:sm89-set-ctrl-hi #:sm89-with-ctrl #:sm89-emit128 #:sm89-emit128-ctrl
   #:sm89-module #:make-sm89-module #:sm89m-words #:sm89m-count #:sm89m-next-reg #:sm89m-next-pred #:sm89m-overflow
   #:sm89-alloc-reg #:sm89-alloc-pred #:sm89-push-word #:sm89-push-word-ctrl
   #:sm89-module-bytes #:sm89-module-words #:sm89-encode-word
   ;; DocumentSASS SIDL instruction tables (sidl.lisp, gen/sidl-sm*.lisp)
   #:nvsass-sidl-entry #:sidl-arch #:sidl-class-name #:sidl-mnemonic #:sidl-opcode
   #:sidl-mask-lo #:sidl-mask-hi #:sidl-val-lo #:sidl-val-hi #:sidl-fields
   #:defnvsass-sidl #:register-nvsass-sidl #:nvsass-sidl-arch
   #:nvsass-sidl-entries #:nvsass-sidl-count #:nvsass-sidl-by-class #:nvsass-sidl-by-mnemonic
   #:nvsass-sidl-match-p #:nvsass-sidl-decode-all #:nvsass-sidl-decode
   #:nvsass-sidl-field #:nvsass-sidl-extract
   ;; Unified 128-bit state, encoding bridge, warp executor, assembler & host helpers (sass128-*.lisp)
   #:sass128-ctrl-stall #:sass128-ctrl-yield #:sass128-ctrl-wr-bar #:sass128-ctrl-rd-bar
   #:sass128-ctrl-wait-mask #:sass128-ctrl-reuse #:sass128-ctrl-pack
   #:*sass128-modifier-sets* #:*sass128-sph4-refused*
   #:sass128-btag-make #:sass128-btag-mode #:sass128-btag-op #:sass128-btag-bank1 #:sass128-btag-off1
   #:sass128-btag-bank2 #:sass128-btag-off2 #:sass128-btag-imm #:sass128-combine-tags
   #:sass128-sph4-input #:sass128-sph4-output #:sass128-sph4-dual #:sass128-sph4-iface #:sass128-sph4-mesh-iface
   ;; Unified 64/128-bit SIDL definsn, control-word, encode & disasm bridge (sidl-isa.lisp)
   #:+nvsass-ctrl-mask+ #:+nvsass-ctrl-clear-mask+
   #:nvsass-ctrl21-pack #:nvsass-ctrl21-unpack #:nvsass-ctrl64-pack #:nvsass-ctrl64-slot #:nvsass-insn-bits
   #:nvsass-ctrl-pack #:nvsass-set-ctrl #:nvsass-ctrl-unpack
   #:nvsass-sidl-bitstring #:nvsass-sidl-insn-symbol #:define-nvsass-sidl-isa #:nvsass-sidl
   #:nvsass-encode #:nvsass-disassemble))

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
