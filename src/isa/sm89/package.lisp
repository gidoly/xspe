;;;; package.lisp - the ISA.SM89 package: NVIDIA Ada Lovelace (SM89) shader instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.sm89
  (:use :cl :core)
  (:export
    ;; the state (state.lisp)
    #:sm89 #:make-sm89 #:sm89-p #:copy-sm89 #:sm89-r #:sm89-pr #:sm89-local #:sm89-lane #:+warp+
    #:sm89-warp #:make-sm89-warp #:sm89-warp-lanes #:sm89-warp-mask #:sm89-warp-pc #:sm89-warp-exc
    #:sm89-warp-diverged
    #:*sm89-ur* #:*sm89-up* #:*sm89-cb* #:*sm89-shared*
    #:sm89-pc #:sm89-npc #:sm89-exc #:sm89-done #:sm89-killed #:sm89-ain #:sm89-aout #:sm89-sv
    #:+exc-none+ #:+exc-illegal+ #:+exc-refused+ #:+attr-words+
    ;; scheduling control-code bits 105..125 (state.lisp)
    #:sm89-ctrl-stall #:sm89-ctrl-yield #:sm89-ctrl-wr-bar #:sm89-ctrl-rd-bar
    #:sm89-ctrl-wait-mask #:sm89-ctrl-reuse #:sm89-ctrl-pack
    ;; the encodings (defsm.lisp, gen/enc.lisp)
    #:defsm89enc #:defsm89 #:sm89-encoding #:sm89-encodings #:sm89-alu-encodings
    #:defsm89-alu #:*sm89-uniform-guarded*
    ;; the guest role (exec.lisp)
    #:sm89-execute #:sm89-decode #:sm89-lane-step #:sm89-warp-step #:sm89-warp-run
    ;; the assembler (asm.lisp)
    #:sm89-assemble #:sm89-program #:sm89-disassemble
    ;; the host role runtime emitter (enc.lisp)
    #:sm89-encoder-name #:sm89-set-ctrl #:sm89-with-ctrl #:sm89-emit128 #:sm89-emit128-ctrl
    #:sm89-module #:make-sm89-module #:sm89m-words #:sm89m-count #:sm89m-next-reg #:sm89m-next-pred #:sm89m-overflow
    #:sm89-alloc-reg #:sm89-alloc-pred #:sm89-push-word #:sm89-push-word-ctrl
    #:sm89-module-bytes #:sm89-module-words #:sm89-encode-word
    ;; scheduling cost model (cost/sm89.lisp, cost.lisp)
    #:sm89-sass #:sm89-mnemonic-base #:sm89-op-class #:sm89-op-pipe
    #:sm89-insn-cost #:sm89-insn-cost-units #:sm89-pair-latency
    ;; NVIDIA Windows WDDM D3DKMT interface (kmd.lisp)
    #:*d3dkmt-nv-structs* #:*d3dkmt-nv-constants* #:d3dkmt-nv-const #:d3dkmt-nv-const-value
    #:d3dkmt-nv-sizeof #:d3dkmt-nv-off #:d3dkmt-nv-put #:d3dkmt-nv-get
    #:*d3dkmt-nv-ref-mode*
    #:d3dkmt-nv #:make-d3dkmt-nv #:d3dnv-hadapter #:d3dnv-hdevice #:d3dnv-vendor #:d3dnv-device
    #:d3dnv-rev #:d3dnv-luid-lo #:d3dnv-luid-hi #:d3dnv-drv-ver #:d3dnv-total-vram-kb #:d3dnv-free-vram-kb
    #:d3dnv-temp-c #:d3dnv-power-mw #:d3dnv-rm-client
    #:d3dkmt-nv-open #:d3dkmt-nv-close #:d3dkmt-nv-esc-init #:d3dkmt-nv-escape
    #:d3dkmt-nv-query-umdriverprivate #:d3dkmt-nv-query-adapter-info-kmd
    #:d3dkmt-nv-query-vram #:d3dkmt-nv-query-telemetry
    #:d3dkmt-nv-rm-alloc-root #:d3dkmt-nv-rm-control-inline #:d3dkmt-nv-rm-free
    #:host-d3dkmt-nv-arg-clear #:host-d3dkmt-nv-arg-set8 #:host-d3dkmt-nv-arg-set16
    #:host-d3dkmt-nv-arg-set32 #:host-d3dkmt-nv-arg-set64
    #:host-d3dkmt-nv-arg-get8 #:host-d3dkmt-nv-arg-get16
    #:host-d3dkmt-nv-arg-get32 #:host-d3dkmt-nv-arg-get64
    #:host-d3dkmt-nv-arg-addr #:host-d3dkmt-nv-arg-is #:host-d3dkmt-nv-say-arg
    #:host-d3dkmt-nv-open #:host-d3dkmt-nv-close
    #:host-d3dkmt-nv-adapter-luid-lo #:host-d3dkmt-nv-adapter-luid-hi
    #:host-d3dkmt-nv-adapter-vendor #:host-d3dkmt-nv-adapter-device
    #:host-d3dkmt-nv-adapter-subsys #:host-d3dkmt-nv-adapter-rev #:host-d3dkmt-nv-adapter-bustype
    #:host-d3dkmt-nv-query-adapter-info #:host-d3dkmt-nv-create-device #:host-d3dkmt-nv-destroy-device
    #:host-d3dkmt-nv-escape #:host-d3dkmt-nv-admin-open #:host-d3dkmt-nv-admin-close
    #:host-d3dkmt-nv-admin-ioctl #:host-d3dkmt-nv-last-status #:host-d3dkmt-nv-last-error
    #:host-d3dkmt-nv-last-bytes #:host-d3dkmt-nv-now-ns))
