;;;; ppca64m.lisp - PowerPC on A64: the host register map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The first half of the PowerPC -> A64 pair (the glue is ppc.lisp): the register map must be known before
;;;; emit.lisp loads. Derived from (isa :a64), AAPCS64 and isa.ppc::ppu via define-derived-regmap: X21-X28
;;;; are the eight GPR aliases, X8-X15 and X1-X7 the scratch temporaries, and X0, X16-X18, X29-X30 and SP
;;;; stay excluded. :context (X19) and :membase (X20) are pinned to match the A64 emitter bring-up
;;;; (emita64.lisp, tests/rec/a64emit.lisp). No 128-bit GPR register is held in GPRs.

(in-package :rec)

(define-derived-regmap :ppu :state isa.ppc::ppu :host :a64
  :pins ((:membase (x20) "the A64 emitter bring-up keeps guest memory's base in X20 (emita64.lisp, tests/rec/a64emit.lisp)")
         (:context (x19) "the A64 emitter bring-up keeps the state context in X19 (emita64.lisp, tests/rec/a64emit.lisp)")))
