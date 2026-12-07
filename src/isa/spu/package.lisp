;;;; package.lisp - the ISA.SPU package: the SPU and its MFC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.spu
  (:use :cl :core)
  (:export
    #:spu #:make-spu #:spu-p #:copy-spu #:spu-gpr #:spu-ls #:spu-pc #:spu-npc #:spu-fpscr #:spu-srr0 #:spu-ie
    #:spu-status #:spu-stop-code #:spu-wait-ch #:spu-insn-count #:spu-event-stat #:spu-event-mask
    #:spu-sig1 #:spu-sig1-count #:spu-sig2 #:spu-sig2-count #:spu-dec #:spu-dec-tb #:spu-dec-frozen #:spu-in-mbox
    #:spu-in-mbox-count #:spu-out-mbox #:spu-out-mbox-count #:spu-out-intr-mbox
    #:spu-out-intr-mbox-count #:spu-mfc-lsa #:spu-mfc-eah #:spu-mfc-eal #:spu-mfc-size #:spu-mfc-tag
    #:spu-mfc-tag-mask #:spu-mfc-tag-update #:spu-mfc-tag-req #:spu-mfc-tag-busy
    #:spu-mfc-stall-stat #:spu-mfc-atomic-stat #:spu-mfc-atomic-count #:spu-mfc-error #:mfc-error-say #:spu-mfc-qcmd
    #:spu-mfc-qtag #:spu-mfc-qsize #:spu-mfc-qlsa #:spu-mfc-qea #:spu-mfc-qcount #:spu-llr-ea
    #:spu-llr-valid #:spu-llr-data #:spu-code-pages #:spu-written-pages #:spu-wanted-pages #:spu-execute #:spu-decode #:spu-step #:spu-start #:spu-run
    #:spu-assemble #:spu-load-program #:spu-load-words #:spu-ls-load #:spu-ls-store
    ;; what a system running SPUs looks at (the PS3's HLE, src/sys/ps3/lv2/spu.lisp)
    #:+spu-running+ #:+spu-stopped+ #:+spu-halted+ #:+spu-waiting+ #:+spu-invalid+ #:+spu-event-lr+
    #:spu-write-signal #:spu-or-signal #:spu-write-in-mbox
    #:spu-chan-read #:spu-chan-write #:spu-chan-count
    #:spu-timebase #:spu-events #:spu-interrupt-pending #:spu-take-interrupt #:spu-resume #:+spu-event-tm+))
