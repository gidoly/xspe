;;;; src/isa/i4004/package.lisp - Package definition for Intel 4004 (MCS-4).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.i4004
  (:use :cl :core)
  (:export
    #:i4004
    #:make-i4004
    #:i4004-p
    #:i4004-a
    #:i4004-cy
    #:i4004-r
    #:i4004-pc
    #:i4004-npc
    #:i4004-stack
    #:i4004-sp
    #:i4004-ram-main
    #:i4004-ram-stat
    #:i4004-ram-out
    #:i4004-rom-port
    #:i4004-src
    #:i4004-bank
    #:i4004-test-pin
    #:i4004-wpm-hi
    #:i4004-wpm-latch
    #:i4004-cycles
    #:i4004-exc
    #:i4004-stop
    #:+exc-none+
    #:+exc-illegal+
    #:a
    #:cy
    #:c
    #:gpr
    #:i4004-decode
    #:i4004-execute
    #:i4004-step
    #:i4004-run
    #:i4004-reset
    #:i4004-start
    #:+enc-refused+
    #:i4004-encoder-name
    #:i4004-emit
    #:i4004-insn-cost-units
    #:i4004-labels
    #:i4004-assemble))
