;;;; int.lisp - SM89 integer instructions and their uniform forms, for one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ada Lovelace (SM89) shares the Ampere integer ALU and uniform datapath
;;;; instruction semantics ([SCARLETNX] sm86.sail, [NAK] sm70_encode.rs,
;;;; verified against [DOCUMENTSASS] sm_89_instructions.txt).

(in-package :isa.nvsass)

(defmacro int-neg (v n) `(if (= ,n 1) (wrap 32 (- ,v)) ,v))
(defmacro term33 (v n x) `(if (= ,n 1) (+ (logxor ,v #xFFFFFFFF) (- 1 ,x)) ,v))

;;; ---- IADD3 ----------------------------------------------------------------------
(defsm89-alu iadd3 (:doc "IADD3: a + b + c, the carries out in p and q, two carries in with .X")
  (let ((s (+ (term33 op-a neg-a x) (term33 op-b neg-b x) (term33 op-c neg-c x)
              (* x (+ (pred-at uni carry-1 carry-1-not) (pred-at uni carry-0 carry-0-not))))))
    (set-dst uni (wrap 32 s))
    (set-pred-at uni p (b2i (>= s #x100000000)))
    (set-pred-at uni q (b2i (>= s #x200000000)))))

;;; ---- IMAD, IMAD.WIDE, IMAD.HI ---------------------------------------------------
(defsm89-alu imad (:doc "IMAD: a * b + c, the carry in at 87 with .X")
  (if (/= p 7)
      (raise :not-described)
      (set-dst uni (wrap 32 (+ (wrap 32 (* (int-neg op-a neg-a) (int-neg op-b neg-b)))
                               (if (and (= x 1) (= neg-c 1)) (logxor op-c #xFFFFFFFF) (int-neg op-c neg-c))
                               (* x (pred-at uni carry-1 carry-1-not)))))))

(defmacro product64 (a na b nb)
  `(let ((x (int-neg ,a ,na)) (y (int-neg ,b ,nb)))
     (if (= signed 1) (wrap 64 (* (sext 32 x) (sext 32 y))) (* x y))))

(defsm89-alu imad-wide (:doc "IMAD.WIDE: a * b + the pair at c into a pair, the carry out in p"
                        :refused (imad-wide-ri uimad-wide-ri))
  (let* ((m (product64 op-a neg-a op-b neg-b))
         (c (logior (ash op-c-next 32) op-c))
         (cin (* x (pred-at uni carry-1 carry-1-not)))
         (s (wrap 64 (+ m c cin))))
    (set-pred-at uni p (carry-out 64 m c cin))
    (set-dst uni (wrap 32 s))
    (set-dst-next uni (bit-field s 32 32))))

(defsm89-alu imad-hi (:doc "IMAD.HI: the high word of a * b + c (c in the 64-bit sum), the carry out in p")
  (let* ((m (product64 op-a neg-a op-b neg-b))
         (c0 (int-neg op-c neg-c))
         (c (if (= signed 1) (wrap 64 (sext 32 c0)) c0))
         (cin (* x (pred-at uni carry-1 carry-1-not))))
    (set-pred-at uni p (carry-out 64 m c cin))
    (set-dst uni (bit-field (+ m c cin) 32 32))))

;;; ---- IMNMX, SEL -----------------------------------------------------------------
(defsm89-alu imnmx (:doc "IMNMX: the minimum of a and b where the predicate at 87 holds, else the maximum")
  (if (or (/= x 0) (/= pred-x 7) (/= pred-x-not 1) (/= p 7) (/= q 7))
      (raise :not-described)
      (let ((a op-a) (b op-b) (m (pred-at uni pred-s pred-s-not)))
        (set-dst uni (if (= signed 1)
                         (wrap 32 (if (= m 1) (min (sext 32 a) (sext 32 b)) (max (sext 32 a) (sext 32 b))))
                         (if (= m 1) (min a b) (max a b)))))))

(defsm89-alu sel (:doc "SEL: a where the predicate at 87 holds, else b")
  (set-dst uni (if (= (pred-at uni pred-s pred-s-not) 1) op-a op-b)))

;;; ---- FLO, POPC, BREV, IABS, SGXT --------------------------------------------------
(defsm89-alu flo (:doc "FLO: the highest bit set, or that differs from the sign")
  (let* ((v (if (= inv 1) (wrap 32 (lognot op-b)) op-b))
         (z (clz 32 (if (and (= signed 1) (= (bit-at v 31) 1)) (wrap 32 (lognot v)) v))))
    (set-dst uni (cond ((= z 32) #xFFFFFFFF) ((= sh 1) z) (t (- 31 z))))))

(defsm89-alu popc (:doc "POPC: the bits set of b, inverted first with inv")
  (set-dst uni (popcnt 32 (if (= inv 1) (wrap 32 (lognot op-b)) op-b))))

(defsm89-alu brev (:doc "BREV: b's bits reversed")
  (set-dst uni (bitrev 32 op-b)))

(defsm89-alu iabs (:doc "IABS: the absolute value of b (of -2^31: itself)")
  (set-dst uni (if (= (bit-at op-b 31) 1) (wrap 32 (- op-b)) op-b)))

(defsm89-alu sgxt (:doc "SGXT: the low b bits of a, extended")
  (let* ((n (min op-b 32)) (v (wrap n op-a)))
    (set-dst uni (if (and (= signed 1) (> n 0) (= (bit-at v (- n 1)) 1))
                     (wrap 32 (logior v (ash #xFFFFFFFF n)))
                     v))))

;;; ---- MOV, UMOV ------------------------------------------------------------------
(defsm89-alu mov (:doc "MOV: b")
  (if (/= lanes 15) (raise :not-described) (set-dst uni op-b)))

;;; ---- LEA ------------------------------------------------------------------------
(defsm89-alu lea (:doc "LEA: (a << shift) + b, the carry out in p, the carry in at 87 with .X")
  (let* ((a op-a)
         (s0 (if (= hi 1)
                 (if (= shift 0) op-c (wrap 32 (logior (ash op-c shift) (ash a (- shift 32)))))
                 (wrap 32 (ash a shift))))
         (s1 (if (= neg 1) (wrap 32 (- s0)) s0))
         (s (+ s1 (int-neg op-b neg-b) (* x (pred-at uni carry-1 carry-1-not)))))
    (set-dst uni (wrap 32 s))
    (set-pred-at uni p (b2i (>= s #x100000000)))))

;;; ---- LOP3 -----------------------------------------------------------------------
(defsm89-alu lop3 (:doc "LOP3: the truth table of a, b and c")
  (if (or (= pand 1) (/= pred-s-all 15))
      (raise :not-described)
      (let ((v (lut3 32 lut op-a op-b op-c)))
        (set-dst uni v)
        (set-pred-at uni pred-d (b2i (/= v 0))))))

;;; ---- SHF ------------------------------------------------------------------------
(defsm89-alu shf (:doc "SHF: the funnel shift of (c:a) by b")
  (let* ((width (if (< dtype 2) 64 32))
         (n (if (= w 1) (logand op-b (- width 1)) (min op-b width)))
         (v (logior (ash op-c 32) op-a))
         (r (cond ((= n 64) (if (and (= right 1) (= dtype 0) (= (bit-at op-c 31) 1)) #xFFFFFFFFFFFFFFFF 0))
                  ((= right 0) (wrap 64 (ash v n)))
                  ((or (= dtype 0) (= dtype 2)) (wrap 64 (ash (sext 64 v) (- n))))
                  (t (ash v (- n))))))
    (set-dst uni (if (= hi 1) (bit-field r 32 32) (wrap 32 r)))))

;;; ---- PRMT -----------------------------------------------------------------------
(defmacro prmt-byte (a c sel k)
  `(let* ((nib (bit-field ,sel ,(* 4 k) 4))
          (v (bit-field (if (= (bit-at nib 2) 1) ,c ,a) (* 8 (bit-field nib 0 2)) 8)))
     (if (= (bit-at nib 3) 1) (* 255 (bit-at v 7)) v)))

(defsm89-alu prmt (:doc "PRMT: the bytes of (c:a) that the selector b picks")
  (if (/= mode 0)
      (raise :not-described)
      (let ((a op-a) (sel op-b) (c op-c))
        (set-dst uni (logior (prmt-byte a c sel 0) (ash (prmt-byte a c sel 1) 8)
                             (ash (prmt-byte a c sel 2) 16) (ash (prmt-byte a c sel 3) 24))))))

;;; ---- P2R, UP2UR, R2P ------------------------------------------------------------
(defsm89-alu p2r (:doc "P2R: the predicates under a mask into a byte of a"
                  :refused (p2r-rr p2r-cr p2r-ur))
  (let* ((m (wrap 8 op-b)) (sh (* 8 byte-sel))
         (prs (logand m (logior #x80 (if (= uni 1) (reg upr) (reg pr))))))
    (set-dst uni (wrap 32 (logior (logand op-a (lognot (ash m sh))) (ash prs sh))))))

;; UP2UR uses encoding form 1 of execute_P2R (not prefixed U<BASE>, so declared directly).
(sm89-uniform-guard up2ur-rr up2ur-ri up2ur-ir)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *sm89-ualu* (union '(up2ur-rr up2ur-ri up2ur-ir) *sm89-ualu*)))

(defmacro up2ur-body (mask-expr)
  `(let* ((m (wrap 8 ,mask-expr)) (sh (* 8 byte-sel))
          (prs (logand m (logior #x80 (reg upr)))))
     (set-dst 1 (wrap 32 (logior (logand (reg ugpr (wrap 6 ra)) (lognot (ash m sh))) (ash prs sh))))))

(defsm89 up2ur-rr (:doc "UP2UR: uniform predicates under uniform register mask into a byte of a")
  (up2ur-body (reg ugpr (wrap 6 rb))))

(defsm89 up2ur-ri (:doc "UP2UR: uniform predicates under uniform register mask (ri form) into a byte of a")
  (up2ur-body (reg ugpr (wrap 6 rb))))

(defsm89 up2ur-ir (:doc "UP2UR: uniform predicates under an immediate mask into a byte of a")
  (up2ur-body imm))

(defsm89-alu r2p (:doc "R2P: the bits of a byte of a under a mask into P0-P6"
                  :refused (r2p-rr r2p-cr r2p-ur))
  (let ((m op-b) (v (bit-field op-a (* 8 byte-sel) 8)))
    (dotimes (i 7)
      (when (= (bit-at m i) 1) (set-pred i (bit-at v i))))))

;;; ---- CS2R, R2UR -----------------------------------------------------------------
(defsm89 cs2r (:doc "CS2R: SRZ, zero, into a register or a pair (wide)")
  (if (/= sr 255)
      (raise :not-described)
      (progn (set-reg gpr rd 0)
             (when (and (= wide 1) (/= rd 255)) (set-reg gpr (wrap 8 (+ rd 1)) 0)))))

(defsm89 r2ur (:doc "R2UR: a register into a uniform register")
  (set-reg ugpr urd (reg gpr ra)))
