;;;; package.lisp - the ISA.SM53 package: NVIDIA Maxwell/Ampere GPU (GM20B, GA10F) host, engines, GMMU, and SM53 shaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.sm53
  (:use :cl :core :lib)
  (:export
    ;; the SM53 shader state (state.lisp)
    #:sm53 #:make-sm53 #:sm53-p #:copy-sm53 #:sm53-r #:sm53-pr #:sm53-cc #:sm53-local #:sm53-lane
    #:sm53-pc #:sm53-npc #:sm53-exc #:+exc-none+ #:+exc-illegal+ #:+exc-crs+ #:+exc-refused+ #:+warp+
    #:sm53-crs-kind #:sm53-crs-target #:sm53-crs-depth #:sm53-done #:sm53-killed #:sm53-code #:sm53-region
    #:sm53-ain #:sm53-aout #:sm53-sv #:sm53-pix #:+attr-words+
    #:+crs-depth+ #:+crs-sync+ #:+crs-brk+ #:+crs-cont+ #:+crs-exit+ #:+crs-call+
    #:sm53-warp #:make-sm53-warp #:sm53-warp-lanes #:sm53-warp-mask #:sm53-warp-pc #:sm53-warp-exc
    #:*sm53-cb* #:*sm53-shared*
    ;; the SM53 encodings (defsm.lisp, gen/enc.lisp)
    #:defsm53enc #:defsm53 #:sm53-encoding #:sm53-encodings
    ;; the SM53 guest role (exec.lisp)
    #:sm53-execute #:sm53-decode #:sm53-lane-step #:sm53-warp-step #:sm53-warp-start #:sm53-warp-run
    ;; the SM53 assembler (asm.lisp)
    #:sm53-assemble #:sm53-program #:sm53-disassemble #:+sm53-sched-word+))
