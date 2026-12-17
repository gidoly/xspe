;;;; spua64m.lisp - the SPU on A64: the host register map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The first half of the SPU -> A64 pair (the glue is spu.lisp): the register map must be known before
;;;; emit.lisp loads. The shared roles (:membase, :context, :scratch) match ppca64m.lisp so PPU and SPU
;;;; share a single PS3 A64 build; SPU GPRs are 128-bit, so it takes no GPR aliases (its hot 128-bit GPRs
;;;; live in caller-saved NEON V registers managed by veca64.lisp).

(in-package :rec)

(define-regmap :spu
    ((:membase x20)
     (:context x19)
     (:scratch x9 x10 x11 x12 x13 x14 x15 x1 x2 x3 x4 x5 x6 x7 x8)
     (:host :a64))
  :state isa.spu::spu)
