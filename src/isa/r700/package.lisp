;;;; package.lisp - the ISA.R700 package: the shader ISA of AMD's R700 family (TeraScale), the Wii U's GPU's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.r700
  (:use :cl :core)
  (:export
    ;; the formats and their enumerations (defr700.lisp, gen/enc.lisp)
    #:defr7format #:defr7enum #:r700-formats #:r700-enums #:find-r700-format #:r700-field #:r700-opcodes
    #:r7f-name #:r7f-fields #:r7e-format #:r7e-fields #:r7e-value #:r7e-name #:r7e-desc
    #:r7o-name #:r7o-format #:r7o-field #:r7o-value #:r7o-index
    ;; the decoders (decode.lisp)
    #:r700-cf-kind #:r700-cf-op #:r700-alu-op #:r700-alu-op3-p #:r700-fetch-op #:r700-say-op
    #:r700-cf-decode #:r700-alu-decode #:r700-tex-decode #:r700-vtx-decode
    ;; execution state & accessors (state.lisp)
    #:r700 #:make-r700 #:r700-reset #:r700-refuse #:r700-fault
    #:+r700-status-running+ #:+r700-status-ended+ #:+r700-status-refused+
    #:+r700-status-limit+ #:+r700-status-fault+
    #:+r700-active+ #:+r700-inactive-branch+ #:+r700-inactive-continue+ #:+r700-inactive-break+
    #:+r700-stage-vs+ #:+r700-stage-ps+ #:+r700-stage-gs+
    #:+r700-src-gpr-base+ #:+r700-src-kc0-base+ #:+r700-src-kc1-base+
    #:+r700-src-0+ #:+r700-src-1+ #:+r700-src-1-int+ #:+r700-src-m-1-int+
    #:+r700-src-0-5+ #:+r700-src-literal+ #:+r700-src-pv+ #:+r700-src-ps+ #:+r700-src-cfile-base+
    #:r700-gpr #:r700-pv #:r700-ps #:r700-ar #:r700-cfile #:r700-kcache
    #:r700-pc #:r700-valid #:r700-active #:r700-pred #:r700-al #:r700-sp
    #:r700-stage #:r700-gpr-count #:r700-temp-count #:r700-fs-addr
    #:r700-exp-pos #:r700-exp-pos-mask #:r700-exp-param #:r700-exp-param-mask
    #:r700-exp-pix #:r700-exp-pix-mask #:r700-exp-z #:r700-exp-z-written
    #:r700-emit-count #:r700-cut-count #:r700-prog #:r700-prog-len
    #:r700-mem #:r700-scratch #:r700-lds #:r700-sem-gpr #:r700-tex-out
    #:r700-status #:r700-steps #:r700-bad-op #:r700-bad-w0 #:r700-bad-w1
    #:r700-gpr-get #:r700-gpr-set #:r700-gpr-set4
    #:r700-cfile-get #:r700-cfile-set #:r700-cfile-set4
    #:r700-kcache-get #:r700-kcache-set #:r700-kcache-set4
    #:r700-set-bool-const #:r700-set-loop-const
    #:r700-prog-put #:r700-prog-put64 #:r700-prog-put128
    #:r700-mem-read32 #:r700-mem-write32 #:r700-mem-read8 #:r700-mem-read16
    #:r700-vbuf-set #:r700-tex-set #:r700-tex-samples-set
    #:r700-exp-pos-get #:r700-exp-param-get #:r700-exp-pix-get
    ;; encoders (asm.lisp)
    #:r700-enum-val #:r700-word
    #:r700-enc-cf #:r700-enc-cf-alu #:r700-enc-export #:r700-enc-mem-export
    #:r700-enc-alu-op2 #:r700-enc-alu-op3
    #:r700-put-cf #:r700-put-cf-alu #:r700-put-export #:r700-put-mem-export
    #:r700-put-alu-op2 #:r700-put-alu-op3 #:r700-put-vtx-fetch #:r700-put-tex
    ;; ALU, fetch, CF, and executor (alu.lisp, fetch.lisp, cf.lisp)
    #:r700-exec-alu-group #:r700-exec-alu-clause
    #:r700-mem-read #:r700-mem-write #:r700-tex-sample
    #:r700-exec-vtx-clause #:r700-exec-tex-clause
    #:r700-step #:r700-run))
