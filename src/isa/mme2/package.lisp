;;;; package.lisp - the ISA.MME2 package: the macro unit of the Turing, Ampere and Ada 3D engine (MME2), as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.mme2
  (:use :cl :core :lib)
  (:export
    ;; the encoding (defmme2.lisp, gen/enc.lisp)
    #:mme2-code #:+mme2-dram-words+ #:mme2-word-order
    ;; the state (state.lisp)
    #:mme2 #:make-mme2 #:mme2-r #:mme2-carry #:mme2-load0 #:mme2-load1 #:mme2-res0 #:mme2-res1 #:mme2-method
    #:mme2-incr #:mme2-base #:mme2-ip #:mme2-next #:mme2-ending #:mme2-running #:mme2-paused #:mme2-loop-count
    #:mme2-loop-start #:mme2-loop-end #:+mme2-steps+
    ;; what a macro reaches outside its unit: the engine defines them again
    #:mme2-fetch #:mme2-param #:mme2-send #:mme2-state #:mme2-dread #:mme2-dwrite #:mme2-barrier
    ;; the guest role (exec.lisp)
    #:mme2-execute #:mme2-decode #:mme2-insn-at #:mme2-start #:mme2-step #:mme2-run #:mme2-pause #:mme2-resume
    #:mme2-counts-reset
    #:*mme2-illegal* #:*mme2-cut* #:*mme2-steps* #:*mme2-past-params* #:*mme2-past-dram* #:*mme2-extended*))
