;;;; package.lisp - the ISA.X86 package: the x86-64 host description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.x86
  (:use :cl :core)
  (:export
    ;; the state
    #:x86 #:make-x86 #:x86-gprs #:x86-xmm #:x86-ymmh #:x86-k #:x86-rflags #:x86-cf #:x86-pf #:x86-af #:x86-zf #:x86-sf #:x86-of
    #:x86-flag #:x86-set-flag
    #:x86-mxcsr #:x86-fcw #:x86-fsw #:x86-ftw #:x86-st #:x86-fault #:x86-mval #:x86-reg #:x86-set-reg #:x86-vreg #:x86-set-vreg
    #:x86-vreg512 #:x86-set-vreg512
    #:x86-uif #:x86-rng #:x86-mmreg #:x86-set-mmreg
    ;; the forms
    #:defx86 #:x86-form #:find-x86-form #:x86-form-list #:x86f-name #:x86f-opcode #:x86f-operands
    #:x86f-asm #:x86f-page #:x86f-opsize #:x86f-vlen #:x86f-cpuid #:x86f-undefined #:x86f-flags-unread
    #:x86f-unread #:x86f-float #:x86f-fn #:x86f-index #:x86f-enc #:x86f-body #:*x86-unread*
    ;; the machinery's modes (defx86.lisp): IA-32's description (src/isa/i386) is the mode :i386
    #:defx86-in #:x86-mode #:define-x86-mode #:x86-mode-sym #:x86-form-p #:x86-explicit-p #:x86-mem-operand
    #:x86-enc-field #:x86f-absent #:register-x86-form #:x86-fn-name #:x86-mem-fn-name #:mxcsr #:fpx
    ;; the build CPU (hostcpu.lisp)
    #:defhostcpu #:x86-host-features #:x86-host-has-p #:x86-form-host-p
    ;; spellings (core candidates)
    #:x86-borrow-out #:x86-sub-overflow #:x86-even-parity #:x86-lane #:x86-vmap256 #:x86-raise
    ;; floating point under MXCSR (fp.lisp)
    #:x86-fp #:x86-rc #:*x86-fp-forms* #:x86-fp-fma #:x86-fp-min #:x86-fp-max #:x86-fp-cvt #:x86-fp-from-int
    #:x86-fp-to-int #:x86-fp-cmp #:x86-fp-compare #:x86-fp-round #:x86-fp-rcp #:x86-fp-rsqrt #:x86-fp-end
    #:x86-fp32-to-bf16 #:x86-dpbf16ps #:x86-fp-rndscale #:x86-fp-reduce #:x86-fp-getexp #:x86-fp-getmant
    #:x86-fp-scalef #:x86-fp-fixupimm
    #:+x86-indefinite-f32+ #:+x86-indefinite-f64+ #:x86-fp-indefinite #:x86-cmp-truth-table
    #:x86-fp-cmp-reset-form #:x86-fp-to-int-reset-form #:x86-fp-invalid-form
    #:x86-fp-exact-form #:x86-fp-sqrt-exact-form #:x86-fp-fma-exact-form #:x86-fp-cvt-exact-form
    ;; crypto & CRC helpers (aes.lisp)
    #:x86-gf2p8-mul #:x86-gf2p8-inv #:x86-gf2p8-affine #:x86-gf2p8-affine-inv #:x86-sm4-sbox #:x86-crc32
    ;; the x87's rules on its values (x87.lisp)
    #:x87-val #:x87-flags #:x87-pack #:x87-rm #:x87-tag #:x87-class #:x87-unsupported-p #:x87-denormal-p
    #:x87-nan-p #:x87-snan-p #:x87-quiet #:x87-nan2 #:x87-arith #:x87-round-int #:x87-from-f32 #:x87-from-f64
    #:x87-from-int #:x87-to-f32 #:x87-to-f64 #:x87-to-int #:x87-compare #:x87-scale #:x87-xtract #:x87-rem
    #:x87-lead-exp #:x87-from-bcd #:x87-to-bcd #:+x87-bcd-indefinite+ #:x87-scale-exact #:+x87-bias-adjust+ #:+x87-ie+ #:+x87-de+ #:+x87-ze+ #:+x87-oe+ #:+x87-ue+ #:+x87-pe+ #:+x87-sf+ #:+x87-es+
    #:+x87-c0+ #:+x87-c1+ #:+x87-c2+ #:+x87-c3+ #:+x87-b+ #:+x87-indefinite+ #:+x87-indefinite64+
    #:+x87-indefinite32+
    ;; the transcendental instructions on their values (x87.lisp)
    #:x87-trig #:x87-atan #:x87-exp2m1 #:x87-log2 #:x87-log2p1 #:x87-from-parts #:x87-from-wide #:x87-wide
    #:x87-reduce #:x87-trig-value #:+x87-pi66+
    ;; the x87's register stack and forms, defined in an x86 mode's package (x87stack.lisp, x87forms.lisp)
    #:define-x87-stack #:define-x87-forms
    ;; the emitter and decoder
    #:x86-form-index #:x86-form-named #:x86-emit #:x86-emit-mem #:x86-decode #:x86-insn #:make-x86-insn
    #:x86i-form #:x86i-reg #:x86i-rm #:x86i-vvvv #:x86i-mem #:x86i-base #:x86i-index #:x86i-scale
    #:x86i-disp #:x86i-imm #:x86i-len
    ;; the guest role (state.lisp, guest.lisp)
    #:x86-rip #:x86-nrip #:x86-fsbase #:x86-gsbase #:x86-tsc #:x86-tsc-aux #:x86-rdrand #:x86-rdseed #:x86-rtm-active
    #:x86-cpuid #:x86-xcr #:x86-sreg #:x86-set-sreg #:x86-load #:x86-store
    #:x86-step #:x86-say-form #:x86-fetch #:x86-cache-flush #:x86-decode-at #:*x86-last-form* #:*xc-len*
    #:+x86-ok+ #:+x86-fault+ #:+x86-undecoded+ #:+x86-unread+ #:+x86-hireg+))
