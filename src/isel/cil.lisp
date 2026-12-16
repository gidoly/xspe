;;;; cil.lisp - .NET CIL as an isel host: 64-bit stack tiles from DEFCIL semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Delegates stack-machine normalization, tile extraction, and host table construction
;;;; to the shared stack host module (src/isel/host-stack.lisp).

(in-package :isel)

(define-stack-host cil
  :package :isa.cil
  :sp "SP"
  :bases (("LP" . "L") ("AP" . "A"))
  :default-width 64)
