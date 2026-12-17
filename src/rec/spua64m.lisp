;;;; spua64m.lisp - the SPU on A64: the host register map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The first half of the SPU -> A64 pair (the glue is spua64.lisp): the register map must be known before
;;;; emit.lisp loads. Derived from (isa :a64), AAPCS64 and isa.spu::spu via define-derived-regmap: the shared
;;;; roles (*rec-shared-roles*: :membase, :context, :scratch, :vec-scratch) match ppca64m.lisp so PPU and SPU
;;;; share a single PS3 A64 build; SPU GPRs are 128-bit, so it derives no GPR aliases (its hot 128-bit GPRs
;;;; live in caller-saved NEON V registers managed by veca64.lisp).

(in-package :rec)

(define-derived-regmap :spu :state isa.spu::spu :host :a64
  :pins ((:membase (x20) "the A64 emitter bring-up keeps guest memory's base in X20 (emita64.lisp, tests/rec/a64emit.lisp)")
         (:context (x19) "the A64 emitter bring-up keeps the state context in X19 (emita64.lisp, tests/rec/a64emit.lisp)")))
