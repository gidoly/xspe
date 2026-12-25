;;;; package.lisp - the ISA.U1219 package: the UNIVAC 1219, an 18-bit one's complement computer with a 36-bit accumulator.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.u1219
  (:use :cl :core)
  ;; one's complement as this machine's adder does it, not core's of the same name (core/non2c.lisp)
  (:shadow #:oc-add #:oc-neg #:oc-sign #:oc-sub)
  (:export
    ;; models (model.lisp, model/*.lisp)
    #:u1219-models #:u1219-model-isa #:u1219-sym #:u1219-model-prop #:with-u1219
    ;; the state (state.lisp); the ISA of the one model is U1219 too
    #:u1219 #:make-u1219 #:copy-u1219
    #:u1219-al #:u1219-au #:u1219-pc #:u1219-npc #:u1219-icr #:u1219-sr #:u1219-des
    #:u1219-stopkeys #:u1219-skipkeys #:u1219-stop #:u1219-stopped #:u1219-us
    #:u1219-exc #:u1219-refused #:u1219-bad
    #:u1219-wait #:u1219-intp #:u1219-eip #:u1219-omp #:u1219-imp #:u1219-rtcen #:u1219-rtcn #:u1219-ictd
    #:u1219-inam #:u1219-outam #:u1219-efam #:u1219-resume #:u1219-oreg #:u1219-ofull #:u1219-oefm
    #:u1219-autorec #:u1219-rtcdisc #:u1219-syncdisc #:u1219-icmask #:u1219-icbit #:u1219-mbase
    #:u1219-ttym #:u1219-inq #:u1219-inhd #:u1219-intl #:u1219-tape #:u1219-tphd #:u1219-tptl
    #:+stop-run+ #:+stop-key+ #:+exc-none+ #:+exc-refused+ #:+refused-channel+ #:+refused-function+
    #:+int-fault+ #:+int-ictime+ #:+int-rtcmon+ #:+int-rtcovf+ #:+int-sync+
    #:+des-cmp+ #:+des-eq+ #:+des-lt+ #:+des-ov+ #:+des-bo+ #:+des-il+ #:+des-xl+
    #:u1219-word #:u1219-set-word
    ;; the table (ops.lisp)
    #:u1219-encodings #:u1219-encoding #:u1219-time-of
    ;; the I/O section (io.lisp): a device's requests, the hooks of the devices, the intercomputer link, the
    ;; clock, the teletype, the console
    #:+io-none+ #:u1219-out-request #:u1219-ef-request #:u1219-input #:u1219-ext-interrupt #:u1219-sync
    #:u1219-devices #:u1219-dev-forced #:u1219-io-service
    #:u1219-ic-word #:u1219-ic-resume #:u1219-ic-link
    #:u1219-bcw #:u1219-cdm-addr #:u1219-ei-entry #:u1219-om-entry #:u1219-im-entry #:u1219-group
    #:u1219-tty-out #:u1219-tty-type #:u1219-tty-poll #:u1219-tape-feed #:u1219-set-console
    ;; the guest role (exec.lisp): u1219-execute, u1219-decode, u1219-insn-us, u1219-step, u1219-run,
    ;; u1219-start, u1219-set-keys
    #:u1219-execute #:u1219-decode #:u1219-insn-us #:u1219-step #:u1219-run #:u1219-start #:u1219-set-keys
    ;; the assembler and the loader (asm.lisp)
    #:u1219-assemble #:u1219-load #:u1219-load-image
    ;; the host role (enc.lisp, cost.lisp): u1219-enc/NAME
    #:u1219-encoder-name #:u1219-emit #:+enc-refused+ #:u1219-insn-cost-units))
