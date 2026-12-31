;;;; int.lisp - SM53 integer, logic, shift, bit field and move instructions, written by hand from the stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body is written from the Sail in gen/stubs.lisp (ScarletNX's
;;;; sm53_int.sail) and the translator functions it calls (emit_int.c,
;;;; registers.c), in the core vocabulary (docs/lisp.md), as the PowerPC's
;;;; alu.lisp is. The forms of an instruction share a body macro and differ
;;;; in the second operand (B-REG, B-CBUF, B-IMM, state.lisp). Every body is
;;;; one lane's (state.lisp); the guard predicate is the step's (exec.lisp).
;;;; The forms are docs/norm.md's: REG and SET-REG, CC's fields, BITREV.
;;;; The field names are gen/enc.lisp's (tools/sailscaf/sm53.names).
;;;;
;;;; Where the Sail and Eden's translator ([EDEN], the same reading of the
;;;; fields) differ, or where a form is in neither, a body says which it
;;;; follows; a form that no source describes is refused (:not-described).
;;;; The predicate and condition code moves (PSET, PSETP, CSET, CSETP, P2R,
;;;; R2P) are in pred.lisp, after the condition code's test (flow.lisp).

(in-package :isa.nvsass)

;;; ---- helpers of this file -------------------------------------------------------

;; candidates (README.md): the 32-bit complement, the smaller of two integers
(defmacro not32 (x) `(wrap 32 (lognot ,x)))
(defmacro umin (a b) `(if (< ,a ,b) ,a ,b))

;; Sail's BitsS is (wrap 32 (sext width (bit-field x offset width))), BitsU (bit-field x offset width) and
;; BitsInsert (wrap 32 (dpb insert (byte width offset) base)): the core takes their run-time widths.

;; a + b as IADD makes it (emit_int.c shader_integer_add): avg 1 negates b, 2
;; a, 3 adds one; x adds CC.C; cc writes CC. A negation is the NOT of the
;; operand and a carry in of 1, so that CC.C is the carry of that sum. With x
;; the carry in is CC.C alone: the 1 went into the low word's sum, and CC.C is
;; its carry, so IADD.CC and IADD.X with the same negation subtract 64 bits
;; ([NAK] ir.rs OpIAdd2 and OpIAdd2X: INeg is !src + 1, .X takes the NOT and the
;; carry, compared with a card by hw_tests.rs test_op_iadd2x; codegen's
;; split64BitOpPostRA writes a 64-bit subtraction as that pair). The Sail and
;; Ryujinx add both.
;; HYPOTHESIS: avg 3 with x adds 1 and CC.C, as the Sail does: no other source
;; has it. The carry in can then be 2, the carry out is the carry of either of
;; the two additions, and O the signed overflow of the whole sum (ADD-OVERFLOW).
(defmacro int-add (a-form b-form avg x cc)
  (let ((a (gensym "A")) (b (gensym "B")) (cin (gensym "CIN")) (s0 (gensym "S0")) (s (gensym "S")) (xc (gensym "XC")))
    `(let* ((,a (if (= ,avg 2) (not32 ,a-form) ,a-form))
            (,b (if (= ,avg 1) (not32 ,b-form) ,b-form))
            ;; the carry in as a choice on avg, so that each path's carry in
            ;; is a constant where x is 0 (a search splits on an IF's test)
            (,xc (if (= ,x 1) (reg-field cc cf) 0))
            (,cin (cond ((= ,avg 0) ,xc) ((= ,avg 3) (+ 1 ,xc)) ((= ,x 1) ,xc) (t 1)))
            (,s0 (wrap 32 (+ ,a ,b)))
            (,s (wrap 32 (+ ,s0 ,cin))))
       (when (= ,cc 1)
         (set-reg-fields cc
           zf (if (= ,x 1) (logand (b2i (= ,s 0)) (reg-field cc zf)) (b2i (= ,s 0)))
           sf (bit-at ,s 31)
           cf (logior (carry-out 32 ,a ,b) (carry-out 32 ,s0 ,cin))
           of (add-overflow 32 ,a ,b ,cin)))
       ,s)))

;; Z and S of a logic result, with C and O cleared (registers.c shader_flags_logic)
;; UNVERIFIED: derived from ScarletNX registers.c (shader_flags_logic clears cc_c/cc_o for FlagsLogic callers)
(defmacro cc-logic (v x)
  (let ((r (gensym "V")))
    `(let ((,r ,v))
       (set-reg-fields cc zf (if (= ,x 1) (logand (b2i (= ,r 0)) (reg-field cc zf)) (b2i (= ,r 0)))
                          sf (bit-at ,r 31)
                          cf 0
                          of 0))))

;; Z and S of a logic result, with x (.X) the old Z ANDed in; C and O keep
;; their values (registers.c shader_flags_logic_extended, for LOP/LOP32I/LOP3)
;; UNVERIFIED: derived from ScarletNX registers.c (shader_flags_logic_extended)
(defmacro cc-logic-ext (v x)
  (let ((r (gensym "V")))
    `(let ((,r ,v))
       (set-reg-fields cc zf (if (= ,x 1) (logand (b2i (= ,r 0)) (reg-field cc zf)) (b2i (= ,r 0)))
                          sf (bit-at ,r 31)))))

;; a comparison's 2-bit combination with a predicate (Sail Combine53): 0 and, 1 or, 2 xor, 3 the first alone
(defmacro combine (bop l r)
  `(case ,bop (0 (logand ,l ,r)) (1 (logior ,l ,r)) (2 (logxor ,l ,r)) (t ,l)))

;; the comparison cmp of a and b (emit_int.c shader_integer_compare): 1 lt,
;; 2 eq, 3 le, 4 gt, 5 ne, 6 ge, 0 false, 7 true; signed with SIGNED. With x
;; (a .X compare of the high words of a wider value) equality defers to the
;; flags of the low words' compare: lt and ge to C, eq to Z.
(defmacro int-compare (a-form b-form)
  (let ((a (gensym "A")) (b (gensym "B")) (lt (gensym "LT")) (gt (gensym "GT")) (eq (gensym "EQ")))
    `(let* ((,a ,a-form) (,b ,b-form)
            (,lt (if (= signed 1) (b2i (< (sext 32 ,a) (sext 32 ,b))) (b2i (< ,a ,b))))
            (,gt (if (= signed 1) (b2i (> (sext 32 ,a) (sext 32 ,b))) (b2i (> ,a ,b))))
            (,eq (b2i (= ,a ,b))))
       (if (= x 0)
           (case cmp (1 ,lt) (2 ,eq) (3 (logior ,lt ,eq)) (4 ,gt) (5 (- 1 ,eq)) (6 (logior ,gt ,eq)) (0 0) (t 1))
           (case cmp
             (1 (logior ,lt (logand ,eq (- 1 (reg-field cc cf)))))
             (2 (logand ,eq (reg-field cc zf)))
             (3 (logior ,lt (logand ,eq (logior (reg-field cc zf) (- 1 (reg-field cc cf))))))
             (4 (logior ,gt (logand ,eq (- 1 (reg-field cc zf)) (reg-field cc cf))))
             (5 (logior (- 1 ,eq) (- 1 (reg-field cc zf))))
             (6 (logior ,gt (logand ,eq (reg-field cc cf))))
             (0 0) (t 1))))))

;;; ---- IADD, IADD32I ([sm53_int.sail] execute_IADD, execute_IADD32I) -----------
(defsm53 iadd-r (:doc "IADD_R") (set-reg gpr rd (int-add (reg gpr ra) (b-reg) avg x cc)))
(defsm53 iadd-c (:doc "IADD_C") (set-reg gpr rd (int-add (reg gpr ra) (b-cbuf) avg x cc)))
(defsm53 iadd-i (:doc "IADD_I") (set-reg gpr rd (int-add (reg gpr ra) (b-imm) avg x cc)))
(defsm53 iadd32i (:doc "IADD32I") (set-reg gpr rd (int-add (reg gpr ra) imm32 avg x cc)))

;;; ---- IADD3 ([sm53_int.sail] execute_IADD3, HalfOf3) -------------------------
;; a + b + c, each negated with neg-a, neg-b, neg-c; the register form's
;; halves (1 the low, 2 the high) and the shift of the first sum (1 right by
;; 16 with its carry as bit 16, 2 left by 16); x the carry in; cc writes Z, S
;; and C (O keeps its value). As with IADD.X ([NAK] OpIAdd2X), when x = 1 a
;; negation is the one's complement (not32) so CC.C is the sole carry in and
;; IADD3.CC + IADD3.X subtract 64 bits; when x = 0 a negation is ~v + 1 (low
;; word (- v), and a negated 0 sets carry out into k0 for a/b when unshifted
;; and into k1 for c).
(defmacro half3 (v half) `(case ,half (1 (logand ,v #xFFFF)) (2 (ash ,v -16)) (t ,v)))

(defmacro iadd3-body (a0 b0 c0 shift-form)
  `(let* ((sh ,shift-form)
          (a1 (if (= neg-a 1) (if (= x 1) (not32 ,a0) (wrap 32 (- ,a0))) ,a0))
          (b1 (if (= neg-b 1) (if (= x 1) (not32 ,b0) (wrap 32 (- ,b0))) ,b0))
          (c1 (if (= neg-c 1) (if (= x 1) (not32 ,c0) (wrap 32 (- ,c0))) ,c0))
          (s0 (wrap 32 (+ a1 b1)))
          (k0 (carry-out 32 a1 b1))
          (s1 (case sh (1 (logior (ash s0 -16) (ash k0 16))) (2 (wrap 32 (ash s0 16))) (t s0)))
          (s2 (wrap 32 (+ s1 c1)))
          (k1 (carry-out 32 s1 c1))
          (cin (if (= x 1) (reg-field cc cf) 0))
          (s3 (wrap 32 (+ s2 cin)))
          (k2 (carry-out 32 s2 cin)))
     (when (= cc 1)
       (let ((k0z (if (= x 0)
                      (logior (if (= neg-a 1) (b2i (= a1 0)) 0)
                              (if (= neg-b 1) (b2i (= b1 0)) 0))
                      0))
             (k1z (if (and (= x 0) (= neg-c 1)) (b2i (= c1 0)) 0)))
         (set-reg-fields cc
           zf (if (= x 1) (logand (b2i (= s3 0)) (reg-field cc zf)) (b2i (= s3 0)))
           sf (bit-at s3 31)
           cf (logior (logior k1 k1z) k2 (if (or (= sh 1) (= sh 2)) 0 (logior k0 k0z))))))
     (set-reg gpr rd s3)))

(defsm53 iadd3-r (:doc "IADD3_R")
  (iadd3-body (half3 (reg gpr ra) half-a) (half3 (b-reg) half-b) (half3 (reg gpr rc) half-c) shift))
(defsm53 iadd3-c (:doc "IADD3_C") (iadd3-body (reg gpr ra) (b-cbuf) (reg gpr rc) 0))
(defsm53 iadd3-i (:doc "IADD3_I") (iadd3-body (reg gpr ra) (b-imm) (reg gpr rc) 0))

;;; ---- LOP, LOP32I ([sm53_int.sail] execute_LOP, execute_LOP32I, Logic) -------
;; inv-a and inv-b invert the operands; op: 0 and, 1 or, 2 xor, 3 b; cc
;; writes Z and S (with x, Z is also the old Z); LOP's predicate pred-d
;; (unless PT) is pred-mode's: 0 false, 1 true, 2 the result zero, 3 not zero
(defmacro lop-value (b-form)
  `(let ((a (if (= inv-a 1) (not32 (reg gpr ra)) (reg gpr ra)))
         (b (if (= inv-b 1) (not32 ,b-form) ,b-form)))
     (case op (0 (logand a b)) (1 (logior a b)) (2 (logxor a b)) (t b))))

(defmacro lop-predicate (v)
  `(set-pred pred-d (case pred-mode (0 0) (1 1) (2 (b2i (= ,v 0))) (t (b2i (/= ,v 0))))))

(defmacro lop-body (b-form)
  `(let ((v (lop-value ,b-form)))
     (set-reg gpr rd v)
     (when (= cc 1) (cc-logic-ext v x))
     (lop-predicate v)))

(defsm53 lop-r (:doc "LOP_R") (lop-body (b-reg)))
(defsm53 lop-c (:doc "LOP_C") (lop-body (b-cbuf)))
(defsm53 lop-i (:doc "LOP_I") (lop-body (b-imm)))
(defsm53 lop32i (:doc "LOP32I")
  (let ((v (lop-value imm32)))
    (set-reg gpr rd v)
    (when (= cc 1) (cc-logic-ext v x))))

;;; ---- LOP3 ([sm53_int.sail] execute_LOP3; lut3.sail) --------------------------
;; core's lut3-bits: bit i of the result is bit (4 a_i + 2 b_i + c_i) of lut, the
;; truth table of a, b and c (branchless so arbitrary lut solves in one plan).
;; cc with x as LOP's; the register form's predicate as LOP's
(defsm53 lop3-r (:doc "LOP3_R")
  (let ((v (lut3-bits 32 lut (reg gpr ra) (b-reg) (reg gpr rc))))
    (set-reg gpr rd v)
    (when (= cc 1) (cc-logic-ext v x))
    (lop-predicate v)))
(defsm53 lop3-c (:doc "LOP3_C")
  (let ((v (lut3-bits 32 lut (reg gpr ra) (b-cbuf) (reg gpr rc))))
    (set-reg gpr rd v)
    (when (= cc 1) (cc-logic-ext v x))))
(defsm53 lop3-i (:doc "LOP3_I")
  (let ((v (lut3-bits 32 lut (reg gpr ra) (b-imm) (reg gpr rc))))
    (set-reg gpr rd v)
    (when (= cc 1) (cc-logic-ext v x))))

;;; ---- MOV, MOV32I, SEL ([sm53_int.sail] execute_MOV, execute_MOV32I, execute_SEL) ---
;; MOV writes only with the mask 1 or 15 (the translator's reading: a mask of
;; part of a vector is left out)
(defsm53 mov-r (:doc "MOV_R") (when (or (= mask 1) (= mask 15)) (set-reg gpr rd (b-reg))))
(defsm53 mov-c (:doc "MOV_C") (when (or (= mask 1) (= mask 15)) (set-reg gpr rd (b-cbuf))))
(defsm53 mov-i (:doc "MOV_I") (when (or (= mask 1) (= mask 15)) (set-reg gpr rd (b-imm))))
(defsm53 mov32i (:doc "MOV32I") (set-reg gpr rd imm32))

(defsm53 sel-r (:doc "SEL_R") (set-reg gpr rd (if (= (pred-neg pred-s pred-s-not) 1) (reg gpr ra) (b-reg))))
(defsm53 sel-c (:doc "SEL_C") (set-reg gpr rd (if (= (pred-neg pred-s pred-s-not) 1) (reg gpr ra) (b-cbuf))))
(defsm53 sel-i (:doc "SEL_I") (set-reg gpr rd (if (= (pred-neg pred-s pred-s-not) 1) (reg gpr ra) (b-imm))))

;;; ---- ISETP, ISET ([sm53_int.sail] execute_ISETP, execute_ISET) ---------------
;; the comparison combined (bop) with the predicate pred-s: ISETP writes the
;; result to pred-d and that of the negated comparison to pred-dn; ISET writes
;; 1.0 (bf) or all ones where it holds, else 0, and cc the logic flags
(defmacro isetp-body (b-form)
  `(let ((test (int-compare (reg gpr ra) ,b-form))
         (p (pred-neg pred-s pred-s-not)))
     (set-pred pred-d (combine bop test p))
     (set-pred pred-dn (combine bop (- 1 test) p))))

(defmacro iset-body (b-form)
  `(let* ((test (combine bop (int-compare (reg gpr ra) ,b-form) (pred-neg pred-s pred-s-not)))
          (v (if (= test 1) (if (= bf 1) #x3F800000 #xFFFFFFFF) 0)))
     (when (= cc 1) (cc-logic v 0))
     (set-reg gpr rd v)))

(defsm53 isetp-r (:doc "ISETP_R") (isetp-body (b-reg)))
(defsm53 isetp-c (:doc "ISETP_C") (isetp-body (b-cbuf)))
(defsm53 isetp-i (:doc "ISETP_I") (isetp-body (b-imm)))
(defsm53 iset-r (:doc "ISET_R") (iset-body (b-reg)))
(defsm53 iset-c (:doc "ISET_C") (iset-body (b-cbuf)))
(defsm53 iset-i (:doc "ISET_I") (iset-body (b-imm)))

;;; ---- IMNMX ([sm53_int.sail] execute_IMNMX) -----------------------------------
;; the minimum of a and b where pred-s holds, else the maximum, signed with signed
(defmacro imnmx-body (b-form)
  `(let* ((a (reg gpr ra)) (b ,b-form)
          (less (if (= signed 1) (b2i (< (sext 32 a) (sext 32 b))) (b2i (< a b))))
          (v (if (= (pred-neg pred-s pred-s-not) 1)
                 (if (= less 1) a b)
                 (if (= less 1) b a))))
     (when (= cc 1) (cc-logic v 0))
     (set-reg gpr rd v)))

(defsm53 imnmx-r (:doc "IMNMX_R") (imnmx-body (b-reg)))
(defsm53 imnmx-c (:doc "IMNMX_C") (imnmx-body (b-cbuf)))
(defsm53 imnmx-i (:doc "IMNMX_I") (imnmx-body (b-imm)))

;;; ---- SHL, SHR ([sm53_int.sail] execute_SHL, execute_SHR) ---------------------
;; SHL: a << b, the count wrapped to 5 bits with w, else 0 from 32 on
(defmacro shl-body (b-form)
  `(let ((n ,b-form))
     (set-reg gpr rd (if (= w 1)
                     (wrap 32 (ash (reg gpr ra) (wrap 5 n)))
                     (if (< n 32) (wrap 32 (ash (reg gpr ra) n)) 0)))))

;; SHR: a (bit-reversed first with rev) >> b; arithmetic with signed, the
;; count clamped to 31 unless wrapped (w); logical else, 0 from 32 on unless
;; wrapped
(defmacro shr-body (b-form)
  `(let ((n ,b-form)
         (s (if (= rev 1) (bitrev 32 (reg gpr ra)) (reg gpr ra))))
     (set-reg gpr rd (if (= signed 1)
                     (wrap 32 (ash (sext 32 s) (- (if (= w 1) (wrap 5 n) (umin n 31)))))
                     (if (and (= w 0) (>= n 32)) 0 (ash s (- (wrap 5 n))))))))

(defsm53 shl-r (:doc "SHL_R") (shl-body (b-reg)))
(defsm53 shl-c (:doc "SHL_C") (shl-body (b-cbuf)))
(defsm53 shl-i (:doc "SHL_I") (shl-body (b-imm)))
(defsm53 shr-r (:doc "SHR_R") (shr-body (b-reg)))
(defsm53 shr-c (:doc "SHR_C") (shr-body (b-cbuf)))
(defsm53 shr-i (:doc "SHR_I") (shr-body (b-imm)))

;;; ---- BFE, BFI ([sm53_int.sail] execute_BFE, execute_BFI) --------------------
;; BFE: the field of a (bit-reversed with rev) at the packed operand's offset
;; (its low byte, clamped to 31) and width (its second byte, cut at the
;; word's end), signed with signed; an empty field, or unsigned at an offset
;; of 32 or more, is 0; cc the logic flags
(defmacro bfe-body (b-form)
  `(let* ((packed ,b-form)
          (src (if (= rev 1) (bitrev 32 (reg gpr ra)) (reg gpr ra)))
          (raw-offset (bit-field packed 0 8))
          (offset (umin raw-offset 31))
          (width (umin (bit-field packed 8 8) (- 32 offset)))
          (v (cond ((or (= width 0) (and (= signed 0) (>= raw-offset 32))) 0)
                   ((= signed 1) (wrap 32 (sext width (bit-field src offset width))))
                   (t (bit-field src offset width)))))
     (when (= cc 1) (cc-logic v 0))
     (set-reg gpr rd v)))

(defsm53 bfe-r (:doc "BFE_R") (bfe-body (b-reg)))
(defsm53 bfe-c (:doc "BFE_C") (bfe-body (b-cbuf)))
(defsm53 bfe-i (:doc "BFE_I") (bfe-body (b-imm)))

;; BFI: a's low bits into the base at the packed operand's offset (its low
;; byte) and width (its second), an offset past 31 leaving the base, a width
;; cut at the word's end; cc the logic flags. The forms: R base Rc, packed
;; Rb; RC base the constant, packed Rc; CR base Rc, packed the constant; I
;; base Rc, packed the immediate
(defmacro bfi-body (base-form packed-form)
  `(let* ((base ,base-form)
          (packed ,packed-form)
          (raw (bit-field packed 0 8))
          (offset (logand raw 31))
          (keep (b2i (= (ash raw -5) 0)))       ; raw < 32: insert; raw >= 32: keep base
          (width (umin (bit-field packed 8 8) (- 32 offset)))
          (low (wrap 32 (- (wrap 32 (ash 1 (logand width 31))) 1)))
          (full (logand (ash width -5) 1))      ; width 32: all ones, which (1 << (w & 31)) - 1 misses
          (mask (logand (wrap 32 (- 0 keep)) (logior low (wrap 32 (- 0 full)))))
          (v (wrap 32 (logxor base (logand (logxor base (wrap 32 (ash (reg gpr ra) offset)))
                                           (wrap 32 (ash mask offset)))))))
     ;; Branchless: a conditional that picks a VALUE has no GPU plan, and the packed operand is a
     ;; field, so WIDTH and OFFSET are symbolic here.
     (when (= cc 1) (cc-logic v 0))
     (set-reg gpr rd v)))

(defsm53 bfi-r (:doc "BFI_R") (bfi-body (reg gpr rc) (b-reg)))
(defsm53 bfi-rc (:doc "BFI_RC") (bfi-body (b-cbuf) (reg gpr rc)))
(defsm53 bfi-cr (:doc "BFI_CR") (bfi-body (reg gpr rc) (b-cbuf)))
(defsm53 bfi-i (:doc "BFI_I") (bfi-body (reg gpr rc) (b-imm)))

;;; ---- ISCADD, ISCADD32I ([sm53_int.sail] execute_ISCADD) ----------------------
;; (a << shift) + b, IADD's negation (avg) and flags (cc), no .X; ISCADD32I
;; adds a 32-bit immediate and has no negation
(defsm53 iscadd-r (:doc "ISCADD_R") (set-reg gpr rd (int-add (wrap 32 (ash (reg gpr ra) shift)) (b-reg) avg 0 cc)))
(defsm53 iscadd-c (:doc "ISCADD_C") (set-reg gpr rd (int-add (wrap 32 (ash (reg gpr ra) shift)) (b-cbuf) avg 0 cc)))
(defsm53 iscadd-i (:doc "ISCADD_I") (set-reg gpr rd (int-add (wrap 32 (ash (reg gpr ra) shift)) (b-imm) avg 0 cc)))
(defsm53 iscadd32i (:doc "ISCADD32I") (set-reg gpr rd (int-add (wrap 32 (ash (reg gpr ra) shift)) imm32 0 0 cc)))

;;; ---- POPC, FLO ([sm53_int.sail] execute_POPC, execute_FLO) -------------------
(defsm53 popc-r (:doc "POPC_R") (set-reg gpr rd (popcnt 32 (if (= inv 1) (not32 (b-reg)) (b-reg)))))
(defsm53 popc-c (:doc "POPC_C") (set-reg gpr rd (popcnt 32 (if (= inv 1) (not32 (b-cbuf)) (b-cbuf)))))
(defsm53 popc-i (:doc "POPC_I") (set-reg gpr rd (popcnt 32 (if (= inv 1) (not32 (b-imm)) (b-imm)))))

;; FLO: the place of the highest bit set of b (inverted with inv; a negative
;; value's inverse when signed), #xFFFFFFFF where none is; with sh its
;; distance from 31 instead
(defmacro flo-body (b-form)
  `(let* ((v0 (if (= inv 1) (not32 ,b-form) ,b-form))
          (v (if (and (= signed 1) (= (bit-at v0 31) 1)) (not32 v0) v0))
          (index (wrap 32 (- 31 (clz 32 v)))))
     (set-reg gpr rd (if (and (= sh 1) (/= v 0)) (wrap 32 (- 31 index)) index))))

(defsm53 flo-r (:doc "FLO_R") (flo-body (b-reg)))
(defsm53 flo-c (:doc "FLO_C") (flo-body (b-cbuf)))
(defsm53 flo-i (:doc "FLO_I") (flo-body (b-imm)))

;;; ---- IMUL, IMUL32I, IMAD, IMAD32I ([sm53_int.sail] execute_IMUL) ------------
;; the low word of a * b, or with hi the high word of the product of a and b,
;; each signed with a-signed and b-signed (emit_int.c shader_integer_mul_high)
(defmacro mul-word (a-form b-form)
  `(let ((a ,a-form) (b ,b-form))
     (cond ((= hi 0) (wrap 32 (* a b)))
           ((and (= a-signed 1) (= b-signed 1)) (bit-field (* (sext 32 a) (sext 32 b)) 32 32))
           ((= a-signed 1) (bit-field (* (sext 32 a) b) 32 32))
           ((= b-signed 1) (bit-field (* a (sext 32 b)) 32 32))
           (t (bit-field (* a b) 32 32)))))

(defsm53 imul-r (:doc "IMUL_R") (set-reg gpr rd (mul-word (reg gpr ra) (b-reg))))
(defsm53 imul-c (:doc "IMUL_C") (set-reg gpr rd (mul-word (reg gpr ra) (b-cbuf))))
(defsm53 imul-i (:doc "IMUL_I") (set-reg gpr rd (mul-word (reg gpr ra) (b-imm))))
(defsm53 imul32i (:doc "IMUL32I") (set-reg gpr rd (mul-word (reg gpr ra) imm32)))

;; IMAD: a * b + c, the product as IMUL's; mode 2 negates b, 1 c, 3 adds one
;; to c; x (.X) adds CC.C to c. No form writes CC. IMAD32I's c is Rd and it
;; has no .X.
;; HYPOTHESIS: the mode and .X as the Sail gives them; Eden does not
;; translate IMAD, and no other source here describes the mode.
(defmacro imad-body (b-form c-form x-form)
  `(let* ((b0 ,b-form)
          (c0 ,c-form)
          (b (if (= mode 2) (wrap 32 (- b0)) b0))
          (c1 (case mode (1 (wrap 32 (- c0))) (3 (wrap 32 (+ c0 1))) (t c0)))
          (c (if (= ,x-form 1) (wrap 32 (+ c1 (reg-field cc cf))) c1)))
     (set-reg gpr rd (wrap 32 (+ (mul-word (reg gpr ra) b) c)))))

(defsm53 imad-r (:doc "IMAD_R") (imad-body (b-reg) (reg gpr rc) x))
(defsm53 imad-rc (:doc "IMAD_RC") (imad-body (reg gpr rc) (b-cbuf) x))
(defsm53 imad-cr (:doc "IMAD_CR") (imad-body (b-cbuf) (reg gpr rc) x))
(defsm53 imad-i (:doc "IMAD_I") (imad-body (b-imm) (reg gpr rc) x))
(defsm53 imad32i (:doc "IMAD32I") (imad-body imm32 (reg gpr rd) 0))

;;; ---- XMAD ([sm53_int.sail] execute_XMAD; [EDEN] integer_short_multiply_add.cpp) --
;; the product of a half of A (half-a: 1 the high one; signed with a-signed)
;; and a half of B (half-b, b-signed), shifted up 16 with psl; plus C, or by
;; sel: 1 C's low half, 2 C's high half, 4 (CBCC) C + (B << 16); with mrg
;; B's low half is the result's high half. x adds CC.C and cc writes CC, as
;; IADD's do (int-add).
;; HYPOTHESIS: x and cc as the Sail gives them; Eden refuses both. sel 3
;; (CSFU) and 5-7 are in no source: refused.
(defmacro xmad-half (v high signed)
  (let ((h (gensym "H")))
    `(let ((,h (bit-field ,v (* 16 ,high) 16)))
       (if (= ,signed 1) (wrap 32 (sext 16 ,h)) ,h))))

(defmacro xmad-body (b-form c-form half-b-form psl-form mrg-form)
  `(if (or (= sel 3) (> sel 4))
       (raise :not-described)
       (let* ((b ,b-form)
              (c ,c-form)
              (p0 (wrap 32 (* (xmad-half (reg gpr ra) half-a a-signed) (xmad-half b ,half-b-form b-signed))))
              (p (if (= ,psl-form 1) (wrap 32 (ash p0 16)) p0))
              (addend (case sel
                        (1 (bit-field c 0 16))
                        (2 (bit-field c 16 16))
                        (4 (wrap 32 (+ (wrap 32 (ash b 16)) c)))
                        (t c)))
              (s (int-add p addend 0 x cc)))
         (set-reg gpr rd (if (= ,mrg-form 1)
                             (logior (logand s #xFFFF) (wrap 32 (ash (logand b #xFFFF) 16)))
                             s)))))

;; the forms: R B Rb, C Rc; RC B Rc, C the constant (no PSL, no MRG); CR B
;; the constant, C Rc; I B the 16-bit immediate (its low half), C Rc
(defsm53 xmad-r (:doc "XMAD_R") (xmad-body (b-reg) (reg gpr rc) half-b psl mrg))
(defsm53 xmad-rc (:doc "XMAD_RC") (xmad-body (reg gpr rc) (b-cbuf) half-b 0 0))
(defsm53 xmad-cr (:doc "XMAD_CR") (xmad-body (b-cbuf) (reg gpr rc) half-b psl mrg))
(defsm53 xmad-i (:doc "XMAD_I") (xmad-body imm16 (reg gpr rc) 0 psl mrg))

;;; ---- LEA ([sm53_int.sail] execute_LEA; [EDEN] load_effective_address.cpp) ---
;; the low forms: (a << shift) + b, a negated first with neg; the high forms:
;; the high word of the 64-bit (c:a) << shift, negated as a 64-bit value
;; with neg, + b. x adds CC.C and cc writes CC (int-add); pred-d is the
;; carry out of the add (LEA.LO ... P0 then LEA.HI.X forms a 64-bit
;; address).
;; HYPOTHESIS: x, cc and pred-d as the Sail gives them; Eden refuses them.
(defmacro lea-body (v-form b-form)
  `(let* ((v ,v-form)
          (b ,b-form)
          (cin (if (= x 1) (reg-field cc cf) 0))
          (s (int-add v b 0 x cc)))
     (set-reg gpr rd s)
     (set-pred pred-d (logior (b2i (< s v)) (logand cin (b2i (= s v)))))))

(defmacro lea-lo () `(wrap 32 (ash (if (= neg 1) (wrap 32 (- (reg gpr ra))) (reg gpr ra)) shift)))

;; the high word of (c:a) << shift; its 64-bit negation is the high word's
;; complement plus the carry of the low word's (1 when the low word is 0)
(defmacro lea-hi ()
  `(let* ((lo (reg gpr ra))
          (hi (reg gpr rc))
          (v (if (= shift 0) hi (wrap 32 (logior (ash hi shift) (ash lo (- (- 32 shift))))))))
     (if (= neg 1) (wrap 32 (+ (not32 v) (b2i (= (wrap 32 (ash lo shift)) 0)))) v)))

(defsm53 lea-lr (:doc "LEA_LR") (lea-body (lea-lo) (b-reg)))
(defsm53 lea-lc (:doc "LEA_LC") (lea-body (lea-lo) (b-cbuf)))
(defsm53 lea-li (:doc "LEA_LI") (lea-body (lea-lo) (b-imm)))
(defsm53 lea-hr (:doc "LEA_HR") (lea-body (lea-hi) (b-reg)))
(defsm53 lea-hc (:doc "LEA_HC") (lea-body (lea-hi) (b-cbuf)))

;;; ---- SHF ([sm53_int.sail] execute_SHF; [EDEN] integer_funnel_shift.cpp) -----
;; the funnel shift of the 64-bit (c:a), left (its high word) or right (its
;; low word), by the count: wrapped with w to 5 bits (6 for a 64-bit
;; max-shift), else clamped to 32 (63 for a 64-bit one); max-shift 0 is 32
;; bits, 2 and 3 64 bits, 3 signed (a right shift past 32 fills with c's
;; sign). The immediate forms' count is the 19-bit immediate, and its bits
;; 17-18 (the word's 37-38) are max-shift, as the Sail and Eden read it.
;; .HI (bit 48, xmode's bit 0; [MESAGM107] emitSHF, NV50_IR_SUBOP_SHIFT_HIGH)
;; on a right shift of 64 bits: the high word of the shifted (c:a), c shifted
;; alone (with its sign for max-shift 3). Mesa sets it only there, on the high
;; half of a 64-bit SHR (nv50_ir_lowering_nvc0.cpp), so that is the form
;; described (Maty's answer 5 to PR 9b). Refused: max-shift 1 (Eden:
;; undefined), .CC (bit 47), .HI elsewhere, and .X (bit 49: Mesa's emitX
;; sets it for a flags source, and Mesa gives SHF none).
(defmacro shf-body (count-form max-form left)
  `(let ((ms ,max-form))
     (if (or (= ms 1) (>= xmode 2) (= cc 1) (and (= xmode 1) ,(if left t '(< ms 2))))
         (raise :not-described)
         (let* ((n ,count-form)
                (long (>= ms 2))
                (safe (if (= w 1) (logand n (if long 63 31)) (umin n (if long 63 32))))
                (lo (reg gpr ra))
                (hi (reg gpr rc)))
           (set-reg gpr rd
                    (cond ,@(if left nil '(((= xmode 1) (wrap 32 (ash (if (= ms 3) (sext 32 hi) hi) (- safe))))))
                          ((= safe 0) ,(if left 'hi 'lo))
                          ((< safe 32)
                           ,(if left
                                '(logior (wrap 32 (ash hi (logand safe 31)))
                                         (ash lo (- (logand (- 32 safe) 31))))
                                '(logior (ash lo (- (logand safe 31)))
                                         (wrap 32 (ash hi (logand (- 32 safe) 31))))))
                          (t ,(if left
                                  '(wrap 32 (ash lo (logand (- safe 32) 31)))
                                  '(if (= ms 3)
                                       (wrap 32 (ash (sext 32 hi) (- (logand (- safe 32) 31))))
                                       (ash hi (- (logand (- safe 32) 31))))))))))))

(defsm53 shf-lr (:doc "SHF_LR") (shf-body (b-reg) max-shift t))
(defsm53 shf-li (:doc "SHF_LI") (shf-body imm (bit-field imm 17 2) t))
(defsm53 shf-rr (:doc "SHF_RR") (shf-body (b-reg) max-shift nil))
(defsm53 shf-ri (:doc "SHF_RI") (shf-body imm (bit-field imm 17 2) nil))

;;; ---- PRMT ([sm53_int.sail] execute_PRMT, shader_prmt_byte) -----------------
;; each byte k of the result is one of the eight bytes of Ra (0-3) and the
;; high operand (4-7), picked by the selector: in mode 0 by its nibble k,
;; whose bit 3 replicates the byte's sign; in the others by s, the
;; selector's low two bits, as PTX's prmt modes: 1 F4E (s + k), 2 B4E (s - k,
;; mod 8), 3 RC8 (s), 4 ECL (the larger of s and k), 5 ECR (the smaller), 6
;; RC16 (2 s[0] + k mod 2). Mode 7 is in no source: refused.
(defmacro prmt-byte (lo hi idx)
  `(bit-field (if (= (bit-at ,idx 2) 1) ,hi ,lo) (* 8 (bit-field ,idx 0 2)) 8))

(defmacro prmt-k (k)
  `(let* ((nib (bit-field selector ,(* 4 k) 4))
          (idx (case mode
                 (0 nib)
                 (1 (+ s ,k))
                 (2 (wrap 3 (- s ,k)))
                 (3 s)
                 (4 (if (< s ,k) ,k s))
                 (5 (if (< s ,k) s ,k))
                 (t (+ (* 2 (bit-at s 0)) ,(mod k 2)))))
          (b0 (prmt-byte lo hi idx)))
     (if (and (= mode 0) (= (bit-at nib 3) 1)) (if (= (bit-at b0 7) 1) #xFF 0) b0)))

;; the four bytes written out (no loop, so that the front reads one expression)
(defmacro prmt-body (selector-form hi-form)
  `(if (= mode 7)
       (raise :not-described)
       (let* ((lo (reg gpr ra))
              (selector ,selector-form)
              (hi ,hi-form)
              (s (bit-field selector 0 2)))
         (set-reg gpr rd (logior (prmt-k 0) (ash (prmt-k 1) 8) (ash (prmt-k 2) 16) (ash (prmt-k 3) 24))))))

;; the forms: R selector Rb, high Rc; RC selector Rc, high the constant; CR
;; selector the constant, high Rc; I selector the immediate, high Rc
(defsm53 prmt-r (:doc "PRMT_R") (prmt-body (b-reg) (reg gpr rc)))
(defsm53 prmt-rc (:doc "PRMT_RC") (prmt-body (reg gpr rc) (b-cbuf)))
(defsm53 prmt-cr (:doc "PRMT_CR") (prmt-body (b-cbuf) (reg gpr rc)))
(defsm53 prmt-i (:doc "PRMT_I") (prmt-body (b-imm) (reg gpr rc)))

;;; ---- ICMP ([sm53_int.sail] execute_ICMP) ------------------------------------
;; Ra where c compares with 0 by cmp (int-compare, signed with signed; ICMP
;; has no .X), else b. The forms: R b Rb, c Rc; RC b Rc, c the constant; CR b
;; the constant, c Rc; I b the immediate, c Rc
(defmacro icmp-body (b-form c-form)
  `(set-reg gpr rd (if (= (let ((x 0)) (int-compare ,c-form 0)) 1) (reg gpr ra) ,b-form)))

(defsm53 icmp-r (:doc "ICMP_R") (icmp-body (b-reg) (reg gpr rc)))
(defsm53 icmp-rc (:doc "ICMP_RC") (icmp-body (reg gpr rc) (b-cbuf)))
(defsm53 icmp-cr (:doc "ICMP_CR") (icmp-body (b-cbuf) (reg gpr rc)))
(defsm53 icmp-i (:doc "ICMP_I") (icmp-body (b-imm) (reg gpr rc)))

;;; ---- I2I ([sm53_int.sail] execute_I2I; [EDEN] integer_to_integer_conversion.cpp) --
;; the source's byte (src-size 0) or halfword (1) that sel picks, sign
;; extended with src-signed, or its word (2); its absolute value with abs-b,
;; then negated with neg-b; with sat clamped to the destination's range
;; (dst-size, dst-signed), a 32-bit one only across a change of
;; signedness; then cut to the destination's size; cc the logic flags.
;; Refused, as Eden refuses them: size 3, a halfword at an odd sel, a word
;; at a sel other than 0, a byte past the word.
;; HYPOTHESIS: a narrow result is zero extended, also a signed one (the
;; Sail; Eden keeps the sign after .SAT and cuts it without); cc writes Z
;; and S and keeps C and O (the Sail; Eden clears C and O).
(defmacro i2i-sat (v-form)
  (let ((v (gensym "V")))
    `(let ((,v ,v-form))
       (cond ((= sat 0) ,v)
             ((< dst-size 2)
              (let* ((top (ash (if (= dst-signed 1) #x7FFFFFFF #xFFFFFFFF) (- (if (= dst-size 0) 24 16))))
                     (v1 (cond ((= src-signed 0) ,v)
                               ((= dst-signed 1) (if (< (sext 32 ,v) (sext 32 (not32 top))) (not32 top) ,v))
                               ((= (bit-at ,v 31) 1) 0)
                               (t ,v))))
                (if (if (and (= src-signed 1) (= dst-signed 1)) (> (sext 32 v1) (sext 32 top)) (> v1 top)) top v1)))
             ((= src-signed dst-signed) ,v)
             ((= src-signed 1) (if (= (bit-at ,v 31) 1) 0 ,v))
             (t (if (> ,v #x7FFFFFFF) #x7FFFFFFF ,v))))))

(defmacro i2i-body (b-form)
  `(if (or (= src-size 3) (= dst-size 3) (> sel 3)
           (and (= src-size 1) (= (bit-at sel 0) 1))
           (and (= src-size 2) (/= sel 0)))
       (raise :not-described)
       (let* ((b ,b-form)
              (width (case src-size (0 8) (1 16) (t 32)))
              (v0 (if (= src-size 2)
                      b
                      (let ((f (bit-field b (* 8 sel) width)))
                        (if (= src-signed 1) (wrap 32 (sext width f)) f))))
              (v1 (if (and (= abs-b 1) (= (bit-at v0 31) 1)) (wrap 32 (- v0)) v0))
              (v2 (if (= neg-b 1) (wrap 32 (- v1)) v1))
              (v3 (i2i-sat v2))
              (v (case dst-size (0 (bit-field v3 0 8)) (1 (bit-field v3 0 16)) (t v3))))
         (when (= cc 1) (cc-logic v 0))
         (set-reg gpr rd v))))

(defsm53 i2i-r (:doc "I2I_R") (i2i-body (b-reg)))
(defsm53 i2i-c (:doc "I2I_C") (i2i-body (b-cbuf)))
(defsm53 i2i-i (:doc "I2I_I") (i2i-body (b-imm)))

;;; ---- Video group and IDE ([sm53_int.sail] execute_VIDEO, execute_VSETP, execute_VMAD, execute_VMNMX; emit_int.c)
;; the 16-bit immediate spans rb (20..27), f28w3 (28..30) and f31w5 (31..35)
(defmacro video-imm16 () `(logior rb (ash f28w3 8) (ash f31w5 11)))

;; a video operand's byte (0..3), halfword (4..5) or full word (6..7), sign extended with sel's bit 3 (emit_int.c shader_vm_select)
(defmacro vm-select (val sel)
  (let ((v (gensym "V")) (s (gensym "S")) (lane (gensym "L")) (f (gensym "F")))
    `(let* ((,v ,val)
            (,s ,sel)
            (,lane (logand ,s 7)))
       (if (>= ,lane 6)
           ,v
           (let* ((,f (if (< ,lane 4)
                          (bit-field ,v (* ,lane 8) 8)
                          (bit-field ,v (* (- ,lane 4) 16) 16))))
             (if (= (bit-at ,s 3) 1)
                 (wrap 32 (sext (if (< ,lane 4) 8 16) ,f))
                 ,f))))))

;; vm-select widened to a signed 64-bit integer (s33: sign-extended from bit 31 when bit 3 of sel is set)
(defmacro video-operand (val sel)
  (let ((s (gensym "S")) (w (gensym "W")))
    `(let* ((,s ,sel)
            (,w (vm-select ,val ,s)))
       (if (= (bit-at ,s 3) 1) (sext 32 ,w) ,w))))

;; compare two 64-bit video values with 3-bit cmp: 0 F, 1 LT, 2 EQ, 3 LE, 4 GT, 5 NE, 6 GE, 7 T
(defmacro vcompare (cmp left right)
  (let ((c (gensym "C")) (l (gensym "L")) (r (gensym "R")))
    `(let ((,c ,cmp) (,l ,left) (,r ,right))
       (case ,c
         (0 0)
         (1 (b2i (< ,l ,r)))
         (2 (b2i (= ,l ,r)))
         (3 (b2i (<= ,l ,r)))
         (4 (b2i (> ,l ,r)))
         (5 (b2i (/= ,l ,r)))
         (6 (b2i (>= ,l ,r)))
         (t 1)))))

;; the end of VADD, VABSDIFF, VSET, VSHL and VSHR (emit_int.c shader_video_finish): optional saturation to the
;; destination width (16 for mode 0-1, 8 for 2-3, 32 for 4-7) and sign (dsigned), then the secondary operation with
;; third (0/1 merge into high/low half, 2/3 into byte 0/2, 4 add, 5/6 signed/unsigned min/max, 7 pass).
;; HYPOTHESIS: PTX's scalar video finish as ScarletNX's Sail and emit_int.c define it; not checked on hardware.
(defmacro video-finish (res-form third-form mode-form sat-form dsigned-form unonneg-form)
  (let ((r0 (gensym "R")) (third (gensym "C")) (mode (gensym "M")) (sat (gensym "SAT"))
        (ds (gensym "DS")) (un (gensym "UN")) (w (gensym "W")) (lo (gensym "LO"))
        (hi (gensym "HI")) (u (gensym "U")) (r1 (gensym "R1")) (wide (gensym "W3"))
        (r2 (gensym "R2")) (v (gensym "V")))
    `(let* ((,r0 ,res-form)
            (,third ,third-form)
            (,mode ,mode-form)
            (,sat ,sat-form)
            (,ds ,dsigned-form)
            (,un ,unonneg-form)
            (,w (cond ((< ,mode 2) 16) ((< ,mode 4) 8) (t 32)))
            (,lo (if (= ,ds 1) (- (ash 1 (1- ,w))) 0))
            (,hi (if (= ,ds 1) (1- (ash 1 (1- ,w))) (1- (ash 1 ,w))))
            (,r1 (if (= ,sat 1)
                     (if (= ,un 1)
                         (let ((,u (wrap 64 ,r0)))
                           (if (> ,u ,hi) ,hi ,r0))
                         (cond ((< ,r0 ,lo) ,lo) ((> ,r0 ,hi) ,hi) (t ,r0)))
                     ,r0))
            (,wide (if (= ,ds 1) (sext 32 ,third) ,third))
            (,r2 (case ,mode
                   (4 (sext 64 (wrap 64 (+ ,r1 ,wide))))
                   (5 (if (> ,r1 ,wide) ,wide ,r1))
                   (6 (if (> ,r1 ,wide) ,r1 ,wide))
                   (t ,r1)))
            (,v (wrap 32 ,r2)))
       (if (< ,mode 4)
           (wrap 32 (dpb ,v (byte (if (< ,mode 2) 16 8) (if (or (= ,mode 0) (= ,mode 3)) 16 0)) ,third))
           ,v))))

;; shared operand fetch and finish for VADD, VABSDIFF, VSET, VSHL, VSHR (sm53_int.sail execute_VIDEO)
(defmacro video-exec (shift-p sat-form dsigned-form unonneg-form &body body)
  `(let* ((left (video-operand (reg gpr ra) (+ f36w3 (* 8 b48))))
          (bsel (+ f28w3 ,(if shift-p 0 '(* 8 b49))))
          (right (if (= b50 1)
                     (video-operand (reg gpr rb) bsel)
                     (video-operand (video-imm16) (+ 4 ,(if shift-p 0 '(* 8 b49)))))))
     (set-reg gpr rd
              (video-finish (progn ,@body) (reg gpr f39w8) f51w3 ,sat-form ,dsigned-form ,unonneg-form))))

(defsm53 vadd (:doc "VADD")
  (video-exec nil b55 b54 0
    (let ((r (case f56w2 (1 (- left right)) (2 (- right left)) (t (+ left right)))))
      (if (= f56w2 3) (+ r 1) r))))

(defsm53 vabsdiff (:doc "VABSDIFF")
  (video-exec nil b55 b54 0
    (let ((d (- left right)))
      (if (< d 0) (- d) d))))

(defsm53 vset (:doc "VSET")
  (video-exec nil 0 0 0
    (vcompare f54w3 left right)))

(defsm53 vshl (:doc "VSHL")
  (video-exec t b55 b54 (if (= b48 0) 1 0)
    (let ((count (if (= b49 1) (logand right 31) (umin right 32))))
      (sext 64 (wrap 64 (ash left count))))))

(defsm53 vshr (:doc "VSHR")
  (video-exec t b55 b54 0
    (let ((count (if (= b49 1) (logand right 31) (umin right 32))))
      (ash left (- count)))))

;; VSETP: compare independently sign/zero-extended video selects and combine with pred-s
;; HYPOTHESIS: as ScarletNX's sm53_int.sail defines execute_VSETP; not checked on hardware.
(defsm53 vsetp (:doc "VSETP")
  (let* ((left (video-operand (reg gpr ra) (+ f36w3 (* 8 b48))))
         (right (if (= b50 1)
                    (video-operand (reg gpr rb) (+ f28w3 (* 8 b49)))
                    (video-operand (video-imm16) (+ 4 (* 8 b49)))))
         (test (vcompare (+ f43w2 (* 4 b47)) left right))
         (p (pred-neg f39w3 b42)))
    (set-pred f3w3 (combine f45w2 test p))
    (set-pred f0w3 (combine f45w2 (- 1 test) p))))

;; VMAD: vm-select(a) * vm-select(b) + c (32-bit wrap)
;; HYPOTHESIS: bits 55-51 and 47 (.PO, .SAT, .CC) are ignored by ScarletNX's Sail and translator and are left out here.
(defsm53 vmad (:doc "VMAD")
  (let* ((left (vm-select (reg gpr ra) (+ f36w3 (* 8 b48))))
         (right (if (= b50 1)
                    (vm-select (reg gpr rb) (+ f28w3 (* 8 b49)))
                    (vm-select (video-imm16) (+ 4 (* 8 b49))))))
    (set-reg gpr rd (wrap 32 (+ (wrap 32 (* left right)) (reg gpr f39w8))))))

;; VMNMX: min/max (imm-sign 1 = max) of vm-select(a) and vm-select(b) (or sign/zero-extended imm16), optional
;; saturation across signedness mismatch, then merge/add/min/max with c (f51w3)
;; HYPOTHESIS: as ScarletNX's sm53_int.sail defines execute_VMNMX; not checked on hardware.
(defsm53 vmnmx (:doc "VMNMX")
  (let* ((va (vm-select (reg gpr ra) (+ f36w3 (* 8 b48))))
         (vb (if (= b50 1)
                 (vm-select (reg gpr rb) (+ f28w3 (* 8 b49)))
                 (let ((imm (video-imm16)))
                   (if (= b49 1) (wrap 32 (sext 16 imm)) imm))))
         (a-cmp (if (= b48 1) (sext 32 va) va))
         (b-cmp (if (= b49 1) (sext 32 vb) vb))
         (less (< a-cmp b-cmp))
         (picked (if (= imm-sign 1) (if less vb va) (if less va vb)))
         (res-signed (if (= b48 b49) b48 (- 1 imm-sign)))
         (sat (cond ((and (= b55 1) (= b54 1) (= res-signed 0)) (umin picked #x7FFFFFFF))
                    ((and (= b55 1) (= b54 0) (= res-signed 1) (= (bit-at picked 31) 1)) 0)
                    (t picked)))
         (third (reg gpr f39w8))
         (v (cond ((< f51w3 4)
                   (wrap 32 (dpb sat (byte (if (< f51w3 2) 16 8) (if (or (= f51w3 0) (= f51w3 3)) 16 0)) third)))
                  ((= f51w3 4) (wrap 32 (+ sat third)))
                  ((or (= f51w3 5) (= f51w3 6))
                   (let ((cmp (if (= b54 1) (> (sext 32 sat) (sext 32 third)) (< third sat))))
                     (if (= f51w3 5) (if cmp third sat) (if cmp sat third))))
                  (t sat))))
    (set-reg gpr rd v)))

;; IDE: a reconvergence hint with no effect in the shader ([SCARLETNX] sm53_flow.sail execute_HINT)
;; HYPOTHESIS: ignored on lane state as ScarletNX's Sail and translator do.
(defsm53 ide (:doc "IDE: a hint with no result") nil)
