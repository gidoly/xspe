;;;; pred.lisp - SM53 predicate and condition code moves: PSET, PSETP, CSET, CSETP, P2R, R2P.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written by hand from the stubs (ScarletNX's sm53_int.sail), as
;;;; int.lisp is, after flow.lisp, whose condition code's test (FLOW-TEST)
;;;; CSET and CSETP read. Each body is one lane's (state.lisp). The fields
;;;; are gen/enc.lisp's (tools/sailscaf/sm53.names). Eden's translator
;;;; ([EDEN] predicate_set_predicate.cpp, condition_code_set.cpp,
;;;; move_predicate_to_register.cpp, move_register_to_predicate.cpp) reads
;;;; the same fields and gives the same results, but that it refuses P2R's
;;;; register and constant forms and the flags of CSET.

(in-package :isa.nvsass)

;;; ---- PSET, PSETP ([sm53_int.sail] execute_PSET, execute_PSETP) -------------
;; the predicates A and B combined by bop-ab, the result combined with C by
;; bop (COMBINE, int.lisp). PSET writes 1.0 (bf) or all ones where that
;; holds, else 0, and cc the logic flags; PSETP writes it to pred-d, and to
;; pred-dn the same with A negated (the Sail and Eden: (not A) bop-ab B,
;; not the negation of A bop-ab B)
(defsm53 pset (:doc "PSET")
  (let* ((ab (combine bop-ab (pred-neg pred-a pred-a-not) (pred-neg pred-b pred-b-not)))
         (test (combine bop ab (pred-neg pred-c pred-c-not)))
         (v (if (= test 1) (if (= bf 1) #x3F800000 #xFFFFFFFF) 0)))
    (when (= cc 1) (cc-logic v 0))
    (set-reg gpr rd v)))

(defsm53 psetp (:doc "PSETP")
  (let ((a (pred-neg pred-a pred-a-not))
        (b (pred-neg pred-b pred-b-not))
        (c (pred-neg pred-c pred-c-not)))
    (set-pred pred-d (combine bop (combine bop-ab a b) c))
    (set-pred pred-dn (combine bop (combine bop-ab (- 1 a) b) c))))

;;; ---- CSET, CSETP ([sm53_int.sail] execute_CSETP) ----------------------------
;; the condition code's test cc-test (FLOW-TEST, flow.lisp) combined by bop
;; with the predicate pred-s; CSET writes 1.0 (bf) or all ones where it
;; holds, else 0, and cc the logic flags; CSETP writes it to pred-d and the
;; negated test's to pred-dn. A test that is not lane state (24-29) is
;; refused, as the flow's are
(defsm53 cset (:doc "CSET")
  (if (not (flow-test-known cc-test))
      (raise :not-described)
      (let* ((test (combine bop (flow-test cc-test) (pred-neg pred-s pred-s-not)))
             (v (if (= test 1) (if (= bf 1) #x3F800000 #xFFFFFFFF) 0)))
        (when (= cc 1) (cc-logic v 0))
        (set-reg gpr rd v))))

(defsm53 csetp (:doc "CSETP")
  (if (not (flow-test-known cc-test))
      (raise :not-described)
      (let ((test (flow-test cc-test))
            (p (pred-neg pred-s pred-s-not)))
        (set-pred pred-d (combine bop test p))
        (set-pred pred-dn (combine bop (- 1 test) p)))))

;;; ---- P2R, R2P ([sm53_int.sail] execute_P2R, execute_R2P) --------------------
;; P0-P6 (PR's bits 0-6), or with flags the condition code (CC's bits: Z S C
;; O, state.lisp), as the bits of a word. P2R: Ra with the bits of the
;; mask, at the byte byte-sel, those bits; the register and constant forms'
;; mask is the operand's low byte, the immediate form's the 19-bit
;; immediate (the Sail). R2P: each of those bits that the mask has set,
;; from Ra's byte byte-sel; PT (bit 7) is never written
(defmacro p2r-body (mask-form)
  `(let* ((at (* 8 byte-sel))
          (m (wrap 32 (ash ,mask-form at)))
          (bits (if (= flags 1) (reg cc) (logand (reg pr) #x7F))))
     (set-reg gpr rd (logior (logand (reg gpr ra) (not32 m)) (logand (wrap 32 (ash bits at)) m)))))

(defsm53 p2r-r (:doc "P2R_R") (p2r-body (logand (b-reg) #xFF)))
(defsm53 p2r-c (:doc "P2R_C") (p2r-body (logand (b-cbuf) #xFF)))
(defsm53 p2r-i (:doc "P2R_I") (p2r-body imm))

(defmacro r2p-body (mask-form)
  `(let ((src (ash (reg gpr ra) (- (* 8 byte-sel))))
         (mask ,mask-form))
     (if (= flags 1)
         (let ((m (logand mask #xF)))
           (set-reg cc (logior (logand (reg cc) (- #xF m)) (logand src m))))
         (let ((m (logand mask #x7F)))
           (set-reg pr (logior (logand (reg pr) (- #xFF m)) (logand src m)))))))

(defsm53 r2p-r (:doc "R2P_R") (r2p-body (b-reg)))
(defsm53 r2p-c (:doc "R2P_C") (r2p-body (b-cbuf)))
(defsm53 r2p-i (:doc "R2P_I") (r2p-body (b-imm)))
