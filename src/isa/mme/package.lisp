;;;; package.lisp - the ISA.MME package: the Maxwell 3D engine's macro unit (MME), as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.mme
  (:use :cl :core :lib)
  (:export
    ;; the state (state.lisp)
    #:mme #:make-mme #:mme-r #:mme-flags #:mme-maddr #:mme-pc #:mme-npc #:mme-nnpc #:mme-slot #:mme-took
    #:mme-exiting #:mme-running #:mme-paused #:mme-exc #:+mme-steps+
    ;; what a macro reaches outside its unit: the engine defines them again
    #:mme-fetch #:mme-param #:mme-send #:mme-read
    ;; the guest role (exec.lisp)
    #:mme-execute #:mme-decode #:mme-start #:mme-step #:mme-run #:mme-pause #:mme-resume
    #:*mme-illegal* #:*mme-cut* #:*mme-steps* #:*mme-alu-zero*))
