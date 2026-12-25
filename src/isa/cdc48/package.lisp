;;;; package.lisp - the ISA.CDC48 package: the CDC 1604's line, 48-bit words of two 24-bit instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cdc48
  (:use :cl :core)
  ;; one's complement as this machine's adder does it, not core's of the same name (core/non2c.lisp)
  (:shadow #:oc-add #:oc-sub)
  (:export
    #:cdc48-models #:cdc48-model-isa #:with-cdc48-model #:cdc48-model-prop #:cdc48-sym #:cdc1604 #:cdc3600 #:cdc3300
    #:cdc48 #:make-cdc48 #:copy-cdc48 #:cdc48-a #:cdc48-q #:cdc48-b #:cdc48-pc #:cdc48-npc
    #:cdc48-ob #:cdc48-ib #:cdc48-protect #:cdc48-bounds-lo #:cdc48-bounds-hi
    #:cdc48-reloc #:cdc48-pif #:cdc48-translate24 #:cdc48-pif-check
    #:cdc48-fault #:cdc48-keys #:cdc48-stop #:cdc48-exc #:cdc48-refused #:cdc48-clock #:cdc48-init-cpu
    #:+stop-run+ #:+stop-fault+ #:+stop-sls+ #:+fault-overflow+ #:+fault-divide+ #:+fault-shift+
    #:+fault-exponent+ #:+fault-bounds+ #:+refused-float+ #:+refused-io+
    #:cdc48-encodings #:cdc48-encoding #:cdc48-cycles
    #:cdc48-exf-select #:cdc48-exf-sense #:cdc48-transfer
    #:cdc48-assemble #:cdc48-encoder-name #:cdc48-emit #:+enc-refused+ #:cdc48-insn-cost-units))
