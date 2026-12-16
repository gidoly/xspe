;;;; jvm.lisp - the JVM as an isel host: stack tiles from the DEFJVM semantics, the stack slots named.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/jvm (docs/isa.md, "As a host"). Delegates stack-machine
;;;; normalization, tile extraction, and host table construction to src/isel/host-stack.lisp.

(in-package :isel)

(define-stack-host jvm
  :package :isa.jvm
  :sp "SP"
  :bases (("LP" . "L"))
  :default-width 32)
