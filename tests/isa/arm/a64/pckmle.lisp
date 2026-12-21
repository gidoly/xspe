;;;; pckmle.lisp - the build model, in mle, of a test of the PAC keys an HLE system gives (src/isa/a64/pauth.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As cmake/switch.cmake writes it from XSPE_A64_PAC_KEYS and
;;;; XSPE_A64_PAC_ENABLE, in mle. A test loads it right after core, as a
;;;; build loads <build>/gen/build.lisp. The keys are test values, not a
;;;; console's: APIAKey and APGAKey are the w0 and k0 of [QARMA]'s test vector
;;;; (Hi w0, Lo k0: ComputePAC's key0 is the Hi register); the others are
;;;; made up. SCTLR_EL1.EnDB is clear, so APDBKey is not used.
(in-package :core)

(defmodel build :family build :role :build :machine :test :mode :mle
  :a64-pac-keys (#x84BE85CE9804E94B #xEC2802D4E0A488E9    ; APIAKeyHi_EL1, APIAKeyLo_EL1
                 #x0123456789ABCDEF #xFEDCBA9876543210    ; APIBKey
                 #x1111111122222222 #x3333333344444444    ; APDAKey
                 #x5555555566666666 #x7777777788888888    ; APDBKey
                 #x84BE85CE9804E94B #xEC2802D4E0A488E9)   ; APGAKey
  :a64-pac-enable (:ia :ib :da)
  :features ())
