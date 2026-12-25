;;;; package.lisp - the ISA.U1100 package: the UNIVAC 1100 series, 36-bit one's complement (the 1107 and the 1108).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.u1100
  (:use :cl :core)
  ;; one's complement as this machine's adder does it, not core's of the same name (core/non2c.lisp)
  (:shadow #:oc-add #:oc-neg)
  (:export
    ;; models (model.lisp, model/*.lisp)
    #:u1100-models #:u1100-model-isa #:u1100-sym #:u1100-model-prop #:u1107 #:u1108
    ;; the state (state.lisp)
    #:u1100 #:make-u1100 #:u1100-cr #:u1100-pc #:u1100-npc #:u1100-psr #:u1100-exc #:u1100-bad
    #:+exc-none+ #:+exc-illegal+ #:+exc-halt+ #:+exc-divide+ #:+exc-er+ #:+exc-ts+ #:+exc-guard+
    #:+exc-io+ #:+exc-float+ #:+exc-refused+
    #:u1100-word #:u1100-set-word #:u1100-a #:u1100-x #:u1100-r
    ;; the guest role (exec.lisp), per model M: M-decode, M-step, M-run; the host role (enc.lisp): M-enc/NAME
    #:u1100-encoder-name #:u1100-encode))
