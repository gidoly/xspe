;;;; spux86m.lisp - the SPU on x86-64: the host register map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The first half of the SPU -> x86-64 pair (the glue is spux86.lisp): the
;;;; register map must be known before emit.lisp loads. The roles a block's
;;;; trampolines use are the PPU's (a build's guests share them); the SPU's
;;;; registers are 128 bits wide, so no GPR holds one: it has no GPR
;;;; aliases. All sixteen XMM registers are the shared vector scratch (its
;;;; float plans take up to fifteen at once); no vector alias yet.

(in-package :rec)

(macrolet ((define-spu-regmap ()
             `(define-regmap :spu
                  ((:membase r9)
                   (:context r10)
                   (:vec-scratch xmm0 xmm1 xmm2 xmm3 xmm4 xmm5 xmm6 xmm7 xmm8 xmm9 xmm10 xmm11 xmm12 xmm13 xmm14 xmm15)
                   (:vec-alias ,@(when (isa.x86:model-has-all 'isa.x86::host '(:avx512f :avx512vl))
                                   '(xmm16 xmm17 xmm18 xmm19 xmm20 xmm21 xmm22 xmm23
                                     xmm24 xmm25 xmm26 xmm27 xmm28 xmm29 xmm30 xmm31)))
                   (:scratch rax rcx rdx rsi rdi r8 rbx rbp))
                :state isa.spu::spu)))
  (define-spu-regmap))
