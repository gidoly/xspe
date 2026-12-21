;;;; lse.lisp - A64's atomics (FEAT_LSE): CAS, CASP, LDADD .. LDUMIN, SWP and their ordered forms, from the stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The execute functions of a64.sail ([SCARLETNX], from [SAILARM]):
;;;; execute_aarch64_instrs_memory_atomicops_ld, _swp, _cas_single and
;;;; _cas_pair. Each reads its operands (Xs, and Xt for a compare-and-swap),
;;;; then the address (Xn, or the SP for Rn 31), does MemAtomic on the word
;;;; there, and writes the word it held: LD<op> and SWP to Xt (none for Rt
;;;; 31: ST<op> is LD<op> with Rt XZR), CAS and CASP to Xs (and Xs+1),
;;;; zero-extended to the register size. nx.sail's MemAtomic is one host
;;;; atomic of the access size, sequentially consistent whatever the
;;;; acquire and release bits ask (A, R, L, o0: the ordered forms LDADDA,
;;;; LDADDL, LDADDAL, CASA, CASL, CASAL ... share one body); LDCLR is an
;;;; AND with the operand inverted. Core's RMW-MEM is that primitive: with
;;;; the a64-cas switch (XSPE_THREADS_HOST, guest threads on host threads)
;;;; a host atomic in the stripe of the address's 128-byte line, as the
;;;; store-exclusives are (ldst.lisp), else the plain read and write. As
;;;; ldst.lisp: no alignment fault, little-endian data.
;;;;
;;;; CASP: a pair of words is one 64-bit word, Xs (and Xt) the low word; a
;;;; pair of doublewords one of 128 bits. An odd Rs or Rt is UNDEFINED
;;;; (decode_casp_..._cas_pair). Rs or Rt 30 makes the pair's second
;;;; register XZR: it reads 0 and its write is lost, as the Sail's X_read
;;;; and X_set of 31 do.
;;;;
;;;; An instruction of the model feature :lse (ARMv8.1's FEAT_LSE): the
;;;; a78c model has it, the el0 and a57 models not (ARMv8.0), so there they
;;;; stay undefined.

(in-package :isa.a64)

;; the operation on the word at Xn or the SP, -> the word it held
(defmacro lse-rmw (n op v &optional (cmp 0))
  (let ((a (gensym "A")))
    (if (build-has :a64-cas)
        `(let ((,a (xreg-sp rn 64))) (line-locked ,a (rmw-mem ,n ,a ,op ,v :cmp ,cmp)))
        `(rmw-mem ,n (xreg-sp rn 64) ,op ,v :cmp ,cmp :atomic nil))))

;; LD<op> and SWP: Xs the operand, the old word to Xt
(defmacro lse-ld (regsize datasize op)
  (let ((old (gensym "OLD")))
    `(let ((,old ,(if (eq op :clr)
                      `(lse-rmw ,datasize :and (wrap ,datasize (lognot (xreg rs ,datasize))))
                      `(lse-rmw ,datasize ,op (xreg rs ,datasize)))))
       (set-x rt ,regsize ,old))))

;; (deflse base op): BASE-32, BASE-64 (size<0> at 30), BASEb and BASEh
(defa64x ldadd-32 ldadd ((30 0)) (:doc "ldadd w") (:feature :lse) (lse-ld 32 32 :add))
(defa64x ldadd-64 ldadd ((30 1)) (:doc "ldadd x") (:feature :lse) (lse-ld 64 64 :add))
(defa64 ldaddb (:doc "ldaddb") (:feature :lse) (lse-ld 32 8 :add))
(defa64 ldaddh (:doc "ldaddh") (:feature :lse) (lse-ld 32 16 :add))
(defa64x ldclr-32 ldclr ((30 0)) (:doc "ldclr w") (:feature :lse) (lse-ld 32 32 :clr))
(defa64x ldclr-64 ldclr ((30 1)) (:doc "ldclr x") (:feature :lse) (lse-ld 64 64 :clr))
(defa64 ldclrb (:doc "ldclrb") (:feature :lse) (lse-ld 32 8 :clr))
(defa64 ldclrh (:doc "ldclrh") (:feature :lse) (lse-ld 32 16 :clr))
(defa64x ldeor-32 ldeor ((30 0)) (:doc "ldeor w") (:feature :lse) (lse-ld 32 32 :xor))
(defa64x ldeor-64 ldeor ((30 1)) (:doc "ldeor x") (:feature :lse) (lse-ld 64 64 :xor))
(defa64 ldeorb (:doc "ldeorb") (:feature :lse) (lse-ld 32 8 :xor))
(defa64 ldeorh (:doc "ldeorh") (:feature :lse) (lse-ld 32 16 :xor))
(defa64x ldset-32 ldset ((30 0)) (:doc "ldset w") (:feature :lse) (lse-ld 32 32 :or))
(defa64x ldset-64 ldset ((30 1)) (:doc "ldset x") (:feature :lse) (lse-ld 64 64 :or))
(defa64 ldsetb (:doc "ldsetb") (:feature :lse) (lse-ld 32 8 :or))
(defa64 ldseth (:doc "ldseth") (:feature :lse) (lse-ld 32 16 :or))
(defa64x ldsmax-32 ldsmax ((30 0)) (:doc "ldsmax w") (:feature :lse) (lse-ld 32 32 :smax))
(defa64x ldsmax-64 ldsmax ((30 1)) (:doc "ldsmax x") (:feature :lse) (lse-ld 64 64 :smax))
(defa64 ldsmaxb (:doc "ldsmaxb") (:feature :lse) (lse-ld 32 8 :smax))
(defa64 ldsmaxh (:doc "ldsmaxh") (:feature :lse) (lse-ld 32 16 :smax))
(defa64x ldsmin-32 ldsmin ((30 0)) (:doc "ldsmin w") (:feature :lse) (lse-ld 32 32 :smin))
(defa64x ldsmin-64 ldsmin ((30 1)) (:doc "ldsmin x") (:feature :lse) (lse-ld 64 64 :smin))
(defa64 ldsminb (:doc "ldsminb") (:feature :lse) (lse-ld 32 8 :smin))
(defa64 ldsminh (:doc "ldsminh") (:feature :lse) (lse-ld 32 16 :smin))
(defa64x ldumax-32 ldumax ((30 0)) (:doc "ldumax w") (:feature :lse) (lse-ld 32 32 :umax))
(defa64x ldumax-64 ldumax ((30 1)) (:doc "ldumax x") (:feature :lse) (lse-ld 64 64 :umax))
(defa64 ldumaxb (:doc "ldumaxb") (:feature :lse) (lse-ld 32 8 :umax))
(defa64 ldumaxh (:doc "ldumaxh") (:feature :lse) (lse-ld 32 16 :umax))
(defa64x ldumin-32 ldumin ((30 0)) (:doc "ldumin w") (:feature :lse) (lse-ld 32 32 :umin))
(defa64x ldumin-64 ldumin ((30 1)) (:doc "ldumin x") (:feature :lse) (lse-ld 64 64 :umin))
(defa64 lduminb (:doc "lduminb") (:feature :lse) (lse-ld 32 8 :umin))
(defa64 lduminh (:doc "lduminh") (:feature :lse) (lse-ld 32 16 :umin))
(defa64x swp-32 swp ((30 0)) (:doc "swp w") (:feature :lse) (lse-ld 32 32 :swap))
(defa64x swp-64 swp ((30 1)) (:doc "swp x") (:feature :lse) (lse-ld 64 64 :swap))
(defa64 swpb (:doc "swpb") (:feature :lse) (lse-ld 32 8 :swap))
(defa64 swph (:doc "swph") (:feature :lse) (lse-ld 32 16 :swap))

;; CAS: Xs the compare value, Xt the new; the old word to Xs
(defmacro lse-cas (regsize datasize)
  (let ((old (gensym "OLD")))
    `(let ((,old (lse-rmw ,datasize :cas (xreg rt ,datasize) (xreg rs ,datasize))))
       (set-x rs ,regsize ,old))))

(defa64x cas-32 cas ((30 0)) (:doc "cas w") (:feature :lse) (lse-cas 32 32))
(defa64x cas-64 cas ((30 1)) (:doc "cas x") (:feature :lse) (lse-cas 64 64))
(defa64 casb (:doc "casb") (:feature :lse) (lse-cas 32 8))
(defa64 cash (:doc "cash") (:feature :lse) (lse-cas 32 16))

;; CASP: Xs:Xs+1 the compare value, Xt:Xt+1 the new, the first register the low half; the old pair to Xs:Xs+1
(defmacro lse-casp (datasize)
  (let ((old (gensym "OLD")) (w (* 2 datasize)))
    `(if (or (= (bit-at rs 0) 1) (= (bit-at rt 0) 1))
         (raise :illegal)
         (let ((,old (lse-rmw ,w :cas
                              (logior (xreg rt ,datasize) (ash (xreg (+ rt 1) ,datasize) ,datasize))
                              (logior (xreg rs ,datasize) (ash (xreg (+ rs 1) ,datasize) ,datasize)))))
           (set-x rs ,datasize (wrap ,datasize ,old))
           (set-x (+ rs 1) ,datasize (ash ,old ,(- datasize)))))))

(defa64x casp-32 casp ((30 0)) (:doc "casp w") (:feature :lse) (lse-casp 32))
(defa64x casp-64 casp ((30 1)) (:doc "casp x") (:feature :lse) (lse-casp 64))
