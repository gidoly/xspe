;;;; package.lisp - package ISA.BEAM: Erlang/OTP BEAM virtual machine guest/host ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.beam
  (:use :cl :core)
  (:export
    #:beam #:make-beam #:beam-state-p
    #:beam-x #:beam-f #:beam-stack #:beam-e #:beam-cp
    #:beam-pc #:beam-npc #:beam-htop #:beam-hlim
    #:beam-exc #:beam-xarg #:beam-halt #:beam-steps
    #:+halt-run+ #:+halt-return+ #:+halt-error+ #:+halt-wait+
    #:+exc-none+ #:+exc-illegal+ #:+exc-badarith+ #:+exc-badmatch+
    #:+exc-if-clause+ #:+exc-case-clause+ #:+exc-badarg+ #:+exc-oob+ #:+exc-refused+
    #:+tag-mask+ #:+tag-header+ #:+tag-list+ #:+tag-boxed+ #:+tag-immed+
    #:+tag-atom+ #:+tag-small+ #:+term-nil+ #:+hdr-tuple+ #:+hdr-float+
    #:tag-small #:untag-small #:small-p #:tag-atom #:atom-p
    #:tag-list #:untag-list #:list-p #:tag-boxed #:untag-boxed #:boxed-p
    #:beam-models #:beam-model-isa #:beam-model-prop #:beam-model-has #:with-beam-model
    #:beam-optab #:beam-op #:beam-op-opcode #:beam-op-mnemonic #:beam-op-arity
    #:beam-op-fields #:beam-reset #:beam-step #:beam-run
    #:beam-assemble #:beam-seed-code))
