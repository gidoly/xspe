;;;; net8.lisp - .NET 8 CLR CIL model (default host/guest model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defcilmodel net8
  :doc ".NET 8 CLR Common Intermediate Language (ECMA-335 + .NET 8)"
  :features (:ovf :unaligned :tail :switches :net8)
  :ecma-edition 6)
