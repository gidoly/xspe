;;;; int.lisp - SM86 integer instructions and their uniform forms, for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body is the Sail's ([SCARLETNX] sm86.sail, execute_<NAME>; the
;;;; manual's page scarletnx.github.io/manual/sm86/<NAME>.html renders it),
;;;; written once for all the forms of the instruction and of its uniform
;;;; instruction (DEFSM86-ALU, defsm.lisp). The fields that the Sail reads
;;;; are named in tools/sailscaf/sm86.names, from [NAK] sm70_encode.rs.
;;;;
;;;; The carries ([NAK] hw_tests.rs checks its folds on hardware, and the
;;;; Sail agrees):
;;;;
;;;;   IADD3  the sum of three 33-bit terms: a term is its operand, or with
;;;;          its negation ~x + 1. p is the sum >= 2^32 and q the sum >=
;;;;          2^33. With .X the negation is ~x alone (the low word's sum gave
;;;;          the + 1 as a carry), and the two carries in (87 and 77) join
;;;;          the sum
;;;;   IMAD   .X adds the carry in at 87, and a negated c is then ~c
;;;;   LEA    the shifted value (negated with bit 72) plus b; p the carry
;;;;          out of the 32-bit sum, .X the carry in at 87
;;;;   IMAD.WIDE, IMAD.HI  p the carry out of the 64-bit sum
;;;;
;;;; FLO of 0 (or of -1, signed) gives 0xFFFFFFFF, also with .SHIFTAMT
;;;; ([SCARLETNX] sm86.sail FLO: "No 1 gives 0xffffffff, as FindUMsb's -1",
;;;; and .SHIFTAMT keeps it). [NAK]'s constant fold gives 32 there,
;;;; and its hardware test gives FLO no input of 0: the two differ only in
;;;; that case.
;;;;
;;;; LEA with its negation (bit 72): the Sail negates the shifted value in
;;;; 32 bits (0 - s), so a shifted value of 0 adds 0 and gives no carry.
;;;; [NAK]'s fold takes ~s + 1 in 33 bits, which carries for s = 0.
;;;; HYPOTHESIS: the Sail's carry; the two differ only where s is 0.
;;;;
;;;; Refused (:not-described), each by the Sail's own refusal (or the
;;;; translator's, for a bindless constant buffer operand: DEFSM86-ALU
;;;; refuses it in every form): LOP3 with a
;;;; predicate operand (pand, or the predicate at 87-90 not !PT); PRMT
;;;; modes 1-7 (the Sail gives the index mode alone); P2R and
;;;; R2P with a register mask; IMAD.WIDE with c an immediate; the fields
;;;; that NAK writes and the Sail does not read, at another value than
;;;; NAK's (tools/sailscaf/sm86.names, "+": IMAD's p, IMNMX's x, pred-x, p
;;;; and q, MOV's lanes); PSETP (how it
;;;; combines its predicates is in no source: the Sail writes false, a
;;;; translator's choice, not the hardware's); CS2R of a register other
;;;; than SRZ. The -ri and -ir forms that ScarletNX's decode gives no
;;;; immediate (defsm.lisp's header).

(in-package :isa.nvsass)

;;; an operand with its negation (the Sail's SrcInt): 0 - v
(defmacro int-neg (v n) `(if (= ,n 1) (wrap 32 (- 0 ,v)) ,v))
;;; Two's complement of v (neg = 1, x = 0): (wrap 32 (- 0 v)) + 2^32 * (b2i (= v 0));
;;; one's complement when x = 1: (logxor v #xFFFFFFFF), zero carry.
(defmacro term33-lo (v n x)
  `(if (= ,n 1) (if (= ,x 1) (logxor ,v #xFFFFFFFF) (wrap 32 (- 0 ,v))) ,v))
(defmacro term33-hi (v n x)
  `(if (= ,n 1) (if (= ,x 1) 0 (b2i (= ,v 0))) 0))

;;; ---- IADD3 ----------------------------------------------------------------------
(defsm86-alu iadd3 (:doc "IADD3: a + b + c, the carries out in p and q, two carries in with .X")
  (let* ((a0 (term33-lo op-a neg-a x))
         (b0 (term33-lo op-b neg-b x))
         (c0 (term33-lo op-c neg-c x))
         (s0 (wrap 32 (+ a0 b0)))
         (k0 (carry-out 32 a0 b0))
         (s1 (wrap 32 (+ s0 c0)))
         (k1 (carry-out 32 s0 c0))
         (cin0 (if (= x 1) (pred-at uni carry-1 carry-1-not) 0))
         (cin1 (if (= x 1) (pred-at uni carry-0 carry-0-not) 0))
         (s2 (if (= x 1) (wrap 32 (+ s1 cin0)) s1))
         (k2 (if (= x 1) (carry-out 32 s1 cin0) 0))
         (s3 (if (= x 1) (wrap 32 (+ s2 cin1)) s2))
         (k3 (if (= x 1) (carry-out 32 s2 cin1) 0))
         (hi (+ (term33-hi op-a neg-a x) (term33-hi op-b neg-b x) (term33-hi op-c neg-c x)))
         (csum (+ (+ k0 k1) (+ k2 k3) hi)))
    (set-dst uni s3)
    (set-pred-at uni p (b2i (/= csum 0)))
    (set-pred-at uni q (b2i (>= csum 2)))))

;;; ---- IMAD, IMAD.WIDE, IMAD.HI ---------------------------------------------------
(defsm86-alu imad (:doc "IMAD: a * b + c, the carry in at 87 with .X")
  (if (/= p 7)
      (raise :not-described)
      (let* ((prod (wrap 32 (* (int-neg op-a neg-a) (int-neg op-b neg-b))))
             (c0 (if (= x 1)
                     (if (= neg-c 1) (logxor op-c #xFFFFFFFF) op-c)
                     (int-neg op-c neg-c)))
             (s0 (wrap 32 (+ prod c0))))
        (set-dst uni (if (= x 1) (wrap 32 (+ s0 (pred-at uni carry-1 carry-1-not))) s0)))))

;; 64-bit product split into 32-bit limbs (SPIR-V has no 64-bit integer path in spvxl)
(defmacro product32 (a na b nb)
  `(let* ((x (int-neg ,a ,na)) (y (int-neg ,b ,nb))
          (lo (wrap 32 (* x y)))
          (hi (if (= signed 1)
                  (bit-field (* (sext 32 x) (sext 32 y)) 32 32)
                  (bit-field (* x y) 32 32))))
     (values lo hi)))

(defsm86-alu imad-wide (:doc "IMAD.WIDE: a * b + the pair at c into a pair, the carry out in p"
                        :refused (imad-wide-ri uimad-wide-ri))
  (multiple-value-bind (mlo mhi) (product32 op-a neg-a op-b neg-b)
    (let* ((cin (if (= x 1) (pred-at uni carry-1 carry-1-not) 0))
           (s0 (wrap 32 (+ mlo op-c)))
           (k0 (carry-out 32 mlo op-c))
           (slo (if (= x 1) (wrap 32 (+ s0 cin)) s0))
           (k1 (if (= x 1) (carry-out 32 s0 cin) 0))
           (cmid (logior k0 k1))
           (h0 (wrap 32 (+ mhi op-c-next)))
           (hk0 (carry-out 32 mhi op-c-next))
           (shi (wrap 32 (+ h0 cmid)))
           (hk1 (carry-out 32 h0 cmid)))
      (set-pred-at uni p (logior hk0 hk1))
      (set-dst uni slo)
      (set-dst-next uni shi))))

(defsm86-alu imad-hi (:doc "IMAD.HI: the high word of a * b + c (c in the 64-bit sum), the carry out in p")
  (multiple-value-bind (mlo mhi) (product32 op-a neg-a op-b neg-b)
    (let* ((c0 (int-neg op-c neg-c))
           (chi (if (and (= signed 1) (= (bit-at c0 31) 1)) #xFFFFFFFF 0))
           (cin (if (= x 1) (pred-at uni carry-1 carry-1-not) 0))
           (s0 (wrap 32 (+ mlo c0)))
           (k0 (carry-out 32 mlo c0))
           (k1 (if (= x 1) (carry-out 32 s0 cin) 0))
           (cmid (logior k0 k1))
           (h0 (wrap 32 (+ mhi chi)))
           (hk0 (carry-out 32 mhi chi))
           (shi (wrap 32 (+ h0 cmid)))
           (hk1 (carry-out 32 h0 cmid)))
      (set-pred-at uni p (logior hk0 hk1))
      (set-dst uni shi))))

;;; ---- IMNMX, SEL -----------------------------------------------------------------
(defsm86-alu imnmx (:doc "IMNMX: the minimum of a and b where the predicate at 87 holds, else the maximum")
  (if (or (/= x 0) (/= pred-x 7) (/= p 7) (/= q 7))
      (raise :not-described)
      (let* ((a op-a) (b op-b)
             (less (if (= signed 1) (b2i (< (sext 32 a) (sext 32 b))) (b2i (< a b)))))
        (set-dst uni (if (= (pred-at uni pred-s pred-s-not) 1)
                         (if (= less 1) a b)
                         (if (= less 1) b a))))))

(defsm86-alu sel (:doc "SEL: a where the predicate at 87 holds, else b")
  (set-dst uni (if (= (pred-at uni pred-s pred-s-not) 1) op-a op-b)))

;;; ---- FLO, POPC, BREV, IABS, SGXT --------------------------------------------------
;; the highest bit set of b (inverted first with inv), signed: the highest
;; bit that differs from the sign; .SHIFTAMT (sh) gives 31 less it
(defsm86-alu flo (:doc "FLO: the highest bit set, or that differs from the sign")
  (let* ((v0 (if (= inv 1) (wrap 32 (lognot op-b)) op-b))
         (v (if (and (= signed 1) (= (bit-at v0 31) 1)) (wrap 32 (lognot v0)) v0))
         (index (wrap 32 (- 31 (clz 32 v)))))
    (set-dst uni (if (and (= sh 1) (/= v 0)) (wrap 32 (- 31 index)) index))))

(defsm86-alu popc (:doc "POPC: the bits set of b, inverted first with inv")
  (set-dst uni (popcnt 32 (if (= inv 1) (wrap 32 (lognot op-b)) op-b))))

(defsm86-alu brev (:doc "BREV: b's bits reversed")
  (set-dst uni (bitrev 32 op-b)))

(defsm86-alu iabs (:doc "IABS: the absolute value of b (of -2^31: itself)")
  (set-dst uni (if (= (bit-at op-b 31) 1) (wrap 32 (- 0 op-b)) op-b)))

;; the low b bits (at most 32) of a, sign or zero extended; 0 bits give 0
(defsm86-alu sgxt (:doc "SGXT: the low b bits of a, extended")
  (let* ((n (if (< op-b 32) op-b 32))
         (v (bit-field op-a 0 n)))
    (set-dst uni (if (= signed 1)
                     (if (= n 0) 0 (wrap 32 (sext n v)))
                     v))))

;;; ---- MOV, UMOV ------------------------------------------------------------------
(defsm86-alu mov (:doc "MOV: b")
  (if (/= lanes 15) (raise :not-described) (set-dst uni op-b)))

;;; ---- LEA ------------------------------------------------------------------------
;; (a << shift) + b, or with .HI the high word of (c:a) << shift
(defsm86-alu lea (:doc "LEA: (a << shift) + b, the carry out in p, the carry in at 87 with .X")
  (let* ((a op-a)
         (s0 (if (= hi 1)
                 (if (= shift 0) op-c (wrap 32 (logior (ash op-c shift) (ash a (- shift 32)))))
                 (wrap 32 (ash a shift))))
         (s1 (if (= neg 1) (wrap 32 (- 0 s0)) s0))
         (b0 (int-neg op-b neg-b))
         (sum0 (wrap 32 (+ s1 b0)))
         (k0 (carry-out 32 s1 b0))
         (cin (if (= x 1) (pred-at uni carry-1 carry-1-not) 0))
         (sum1 (if (= x 1) (wrap 32 (+ sum0 cin)) sum0))
         (k1 (if (= x 1) (carry-out 32 sum0 cin) 0)))
    (set-dst uni sum1)
    (set-pred-at uni p (logior k0 k1))))

;;; ---- LOP3 -----------------------------------------------------------------------
;; core's lut3-bits: the truth table at 72 of a, b and c ([SCARLETNX] lut3.sail
;; reads it the same way); the predicate at 81 is 1 where the result is not 0.
(defsm86-alu lop3 (:doc "LOP3: the truth table of a, b and c")
  (if (or (= pand 1) (/= pred-s-all 15))
      (raise :not-described)
      (let ((v (lut3-bits 32 lut op-a op-b op-c)))
        (set-dst uni v)
        (set-pred-at uni pred-d (b2i (/= v 0))))))

;;; ---- SHF ------------------------------------------------------------------------
;; the funnel shift of (c:a) by b: dtype 0 I64, 1 U64, 2 I32, 3 U32; right
;; (arithmetic for the signed types) with RIGHT; the count wraps at the
;; width with W, else is clamped to it; HI gives the high word
(defsm86-alu shf (:doc "SHF: the funnel shift of (c:a) by b")
  (let* ((width (if (< dtype 2) 64 32))
         (n (if (= w 1) (logand op-b (- width 1)) (if (< op-b width) op-b width)))
         (s5 (logand n 31))
         (r5 (logand (wrap 32 (- 32 n)) 31))
         (e5 (logand (wrap 32 (- n 32)) 31))
         (sign (or (= dtype 0) (= dtype 2)))
         (fill (if (and sign (= (bit-at op-c 31) 1)) #xFFFFFFFF 0))
         (lo op-a)
         (hiw op-c))
    (set-dst uni
             (if (= right 0)
                 (if (= hi 1)
                     (cond ((= n 0) hiw)
                           ((< n 32) (wrap 32 (logior (wrap 32 (ash hiw s5)) (ash lo (- r5)))))
                           ((< n 64) (wrap 32 (ash lo e5)))
                           (t 0))
                     (cond ((= n 0) lo)
                           ((< n 32) (wrap 32 (ash lo s5)))
                           (t 0)))
                 (if (= hi 1)
                     (cond ((= n 0) hiw)
                           ((< n 32) (if sign (wrap 32 (ash (sext 32 hiw) (- s5))) (ash hiw (- s5))))
                           (t fill))
                     (cond ((= n 0) lo)
                           ((< n 32) (wrap 32 (logior (ash lo (- s5)) (wrap 32 (ash hiw r5)))))
                           ((< n 64) (if sign (wrap 32 (ash (sext 32 hiw) (- e5))) (ash hiw (- e5))))
                           (t fill)))))))

;;; ---- PRMT -----------------------------------------------------------------------
;; byte k: nibble k of the selector picks a byte of (c:a), and its bit 3
;; spreads that byte's sign. Modes 1-7 are refused (the Sail's)
(defmacro prmt-byte (a c sel k)
  `(let* ((src (if (= (bit-at ,sel ,(+ (* 4 k) 2)) 1) ,c ,a))
          (v (bit-field src (ash (bit-field ,sel ,(* 4 k) 2) 3) 8)))
     (if (= (bit-at ,sel ,(+ (* 4 k) 3)) 1) (if (= (bit-at v 7) 1) #xFF 0) v)))

(defsm86-alu prmt (:doc "PRMT: the bytes of (c:a) that the selector b picks")
  (if (/= mode 0)
      (raise :not-described)
      (let ((a op-a) (sel op-b) (c op-c))
        (set-dst uni (logior (logior (prmt-byte a c sel 0) (ash (prmt-byte a c sel 1) 8))
                             (logior (ash (prmt-byte a c sel 2) 16) (ash (prmt-byte a c sel 3) 24)))))))

;;; ---- P2R, UP2UR, R2P ------------------------------------------------------------
;; P2R: a with the bits of the mask b at byte byte-sel from P0-P6 and PT;
;; UP2UR: uniform equivalent from UP0-UP6 and UPT. Register-mask forms are refused.
(defsm86-alu p2r (:doc "P2R: the predicates under a mask into a byte of a"
                  :refused (p2r-rr p2r-cr p2r-ur))
  (let* ((m (wrap 8 op-b)) (sh (* 8 byte-sel))
         (prs (logand m (logior #x80 (if (= uni 1) (reg upr) (reg pr))))))
    (set-dst uni (wrap 32 (logior (logand op-a (lognot (ash m sh))) (ash prs sh))))))

;; UP2UR uses encoding form 1 of execute_P2R (not prefixed U<BASE>, so declared directly).
(sm86-uniform-guard up2ur-rr up2ur-ri up2ur-ir)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *sm86-ualu* (union '(up2ur-rr up2ur-ri up2ur-ir) *sm86-ualu*)))

(defmacro up2ur-body (mask-expr)
  `(let* ((m (wrap 8 ,mask-expr)) (sh (* 8 byte-sel))
          (prs (logand m (logior #x80 (reg upr)))))
     (set-dst 1 (wrap 32 (logior (logand (reg ugpr (wrap 6 ra)) (lognot (ash m sh))) (ash prs sh))))))

(defsm86 up2ur-rr (:doc "UP2UR: uniform predicates under a uniform register mask into a byte of a")
  (up2ur-body (reg ugpr (wrap 6 rb))))
(defsm86 up2ur-ri (:doc "UP2UR: uniform predicates under a uniform register mask (ri form) into a byte of a")
  (up2ur-body (reg ugpr (wrap 6 rb))))
(defsm86 up2ur-ir (:doc "UP2UR: uniform predicates under an immediate mask into a byte of a")
  (up2ur-body imm))

(defsm86-alu r2p (:doc "R2P: the bits of a byte of a under a mask into P0-P6"
                  :refused (r2p-rr r2p-cr r2p-ur))
  (let ((m (logand op-b #x7F))
        (v (bit-field op-a (* 8 byte-sel) 8)))
    (set-reg pr (logior (logand (reg pr) (- #xFF m)) (logand v m)))))

;;; ---- CS2R, R2UR -----------------------------------------------------------------
(defsm86 cs2r (:doc "CS2R: SRZ, zero, into a register or a pair (wide)")
  (if (/= sr 255)
      (raise :not-described)
      (progn (set-reg gpr rd 0)
             (when (and (= wide 1) (/= rd 255) (/= rd 254)) (set-reg gpr (wrap 8 (+ rd 1)) 0)))))

;; HYPOTHESIS: a program gives R2UR a register that is the same in each
;; active lane (the Sail: "the register is the same in each invocation");
;; where the lanes differ, the warp step leaves the value of its last
;; active lane
(defsm86 r2ur (:doc "R2UR: a register into a uniform register")
  (set-reg ugpr urd (reg gpr ra)))
