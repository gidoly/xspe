;; the register map of rec_spuvec's SPU blocks (spuvec.lisp): the build's
;; shared roles, every XMM register a temporary (no guest register is kept
;; in one across instructions yet, so :vec-alias has none)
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
