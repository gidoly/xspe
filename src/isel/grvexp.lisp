;;;; grvexp.lisp - grv's expansions: a kind as a graph of other kinds with its exact meaning, for a back end with no form of it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A back end whose host has no exact form of a float kind (gen 9's MATH is not correctly rounded; its cmp
;;;; of ne is unordered) still gives the kind its core meaning: the kind's node is made as an expansion,
;;;; a graph of kinds the host has, equal to the kind's meaning for every operand. Which kinds a back end
;;;; expands is decided when the kit is built (grvrules.lisp's GRV-HOST-KIND-PLANS: a kind with no plan and
;;;; an expansion here) and written in its plans file as GRV-EXPAND-SET, which fills *GRV-KIND-EXPAND*;
;;;; GRV-NODE makes the expansion in place of such a node (after folding: a kind on constants is folded).
;;;;
;;;;   fmad      fadd(fmul a b, c): two roundings (a host's MAD is fused: ffma)
;;;;   fsub      fadd(a, -b): B's sign flipped (IEEE 754's subtraction; a NaN result the kit's quiet NaN either way)
;;;;   fmin2     select(flt b a, b, a); fmax2 select(flt a b, b, a): a compare and a blend, A when a NaN is
;;;;   fne       flt a b or flt b a (ordered, unequal)
;;;;   ffract    a - floor(a), the kind's two roundings
;;;;   fquant16  h2f(f2h(a))
;;;;   fmin fmax minNum and maxNum: flt and feq, NaNs by their bits (a signaling one, or two, the kit's quiet NaN)
;;;;   h2f f2h   binary16 and binary32 in integers: rebiased, subnormals by clz or a shift, to nearest even
;;;;   fdiv      integers: the significands' quotient by four integer divisions (26 bits and a sticky
;;;;             bit), rounded to nearest even, subnormal and overflowing results, the special operands
;;;;             (IEEE 754-2019 7.2 and 7.3; a NaN result the kit's quiet NaN, docs/float.md "NaN results")
;;;;   frcp      fdiv(1, a);  frsq  fdiv(1, fsqrt(a));  funpack-unorm8  fdiv(u2f(a & 255), 255)
;;;;   fpack-unorm8  fsat, * 255, then to the nearest integer, ties to even, from trunc and the fraction
;;;; and the integer kinds a host with no divider or bit counter lacks (the Adreno's ir3), for a host table that
;;;; asks for them (:expand t, src/isel/grvrules.lisp):
;;;;   udiv urem  restoring division, 32 steps: the remainder shifted in a bit at a time, the divisor taken away
;;;;              where it fits (a remainder past 2^31 always fits: its bit 32 is the carry)
;;;;   sdiv srem  the magnitudes' quotient and remainder, the quotient negated where the signs differ, the
;;;;              remainder given the dividend's sign
;;;;   popcnt     the pairs', nibbles' and bytes' counts summed in place
;;;;   clz        a binary search over halves (16 8 4 2 1), 32 for 0
;;;; Each is checked against GRV-FOLD of its kind on IEEE's special operands and random ones (isel_grvexp:
;;;; an expansion of constants folds to a constant), and run on the EU guest and the device
;;;; (tests/isa/i915/grvf*.lisp).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *grv-expansions* nil "(kind ...): the kinds grvexp.lisp expands")
  (defun grv-expansion-kinds () (reverse *grv-expansions*)))

(defmacro defgrv-expand (kind params &body body)
  "the expansion of KIND: BODY makes its nodes of the operands PARAMS (nodes) -> its value's node"
  (let ((fn (intern (format nil "GRV-EXPAND-~:@(~A~)" kind))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (grv-kind-number ,kind)
         (pushnew ,kind *grv-expansions* :test #'string=))
       (defun ,fn ,params
         (declare (type u32 ,@params))
         ,@body))))

(defmacro gx (n) "the constant N" `(grv "const" :imm ,n))

;;; ---- comparisons, rounding, binary16

(defgrv-expand "fmad" (a b c) (grv "fadd" (grv "fmul" a b) c))
(defgrv-expand "fsub" (a b) (grv "fadd" a (grv "xor" b (gx #x80000000))))
(defgrv-expand "fmin2" (a b) (if (= a b) a (grv "select" (grv "flt" b a) b a)))
(defgrv-expand "fmax2" (a b) (if (= a b) a (grv "select" (grv "flt" a b) b a)))

(defun grvx-minmax (a b max)
  "IEEE 754-2008 minNum (MAX 0) or maxNum (1) as the core's: a quiet NaN gives the other operand, a signaling NaN
   or two NaNs the kit's quiet NaN; of two equal values the sign's -0 below +0 (their bits' or, their bits' and)"
  (declare (type u32 a b max))
  (flet ((nan (x) (grv "ult" (gx #x7F800000) (grv "and" x (gx #x7FFFFFFF))))
         (quiet (x) (grv "ne" (grv "and" x (gx #x400000)) (gx 0))))
    (let* ((an (nan a)) (bn (nan b))
           (bad (grv "bor" (grv "band" an bn)
                     (grv "bor" (grv "band" an (grv "bnot" (quiet a))) (grv "band" bn (grv "bnot" (quiet b))))))
           (pick (if (= max 1) (grv "select" (grv "flt" a b) b a) (grv "select" (grv "flt" b a) b a)))
           (same (grv "select" (grv "feq" a b) (if (= max 1) (grv "and" a b) (grv "or" a b)) pick)))
      (declare (type u32 an bn bad pick same))
      (grv "select" bad (gx #x7FC00000) (grv "select" an b (grv "select" bn a same))))))

;; minNum and maxNum, for a host whose min and max differ on NaNs or zeros
(defgrv-expand "fmin" (a b) (grvx-minmax a b 0))
(defgrv-expand "fmax" (a b) (grvx-minmax a b 1))
(defgrv-expand "fne" (a b)
  (if (= a b) (grv-make (grv-kind "const") +grv-bool+ 0 0 0 0 0) (grv "bor" (grv "flt" a b) (grv "flt" b a))))
(defgrv-expand "ffract" (a) (grv "fsub" a (grv "ffloor" a)))
(defgrv-expand "fquant16" (a) (grv "h2f" (grv "f2h" a)))

;;; ---- binary64 expansions
(defgrv-expand "fmad64" (a b c) (grv "fadd64" (grv "fmul64" a b) c))
(defgrv-expand "fsub64" (a b) (grv "fadd64" a (grv "xor64" b (grv-const64 #x8000000000000000))))
(defgrv-expand "fne64" (a b)
  (if (= a b) (grv-make (grv-kind "const") +grv-bool+ 0 0 0 0 0) (grv "bor" (grv "flt64" a b) (grv "flt64" b a))))

(defun grvx-minmax64 (a b max)
  "IEEE 754-2008 binary64 minNum (MAX 0) or maxNum (1): quiet NaN gives the other operand, signaling NaN
   or two NaNs the kit's quiet NaN (#x7FF8000000000000); of -0 and +0, -0 below +0"
  (declare (type u32 a b max))
  (flet ((nan (x) (grv "ult64" (grv-const64 #x7FF0000000000000) (grv "and64" x (grv-const64 #x7FFFFFFFFFFFFFFF))))
         (quiet (x) (grv "ne64" (grv "and64" x (grv-const64 #x0008000000000000)) (grv-const64 0))))
    (let* ((an (nan a)) (bn (nan b))
           (bad (grv "bor" (grv "band" an bn)
                     (grv "bor" (grv "band" an (grv "bnot" (quiet a))) (grv "band" bn (grv "bnot" (quiet b))))))
           (pick (if (= max 1) (grv "select64" (grv "flt64" a b) b a) (grv "select64" (grv "flt64" b a) b a)))
           (same (grv "select64" (grv "feq64" a b) (if (= max 1) (grv "and64" a b) (grv "or64" a b)) pick)))
      (declare (type u32 an bn bad pick same))
      (grv "select64" bad (grv-const64 #x7FF8000000000000) (grv "select64" an b (grv "select64" bn a same))))))

(defgrv-expand "fmin64" (a b) (grvx-minmax64 a b 0))
(defgrv-expand "fmax64" (a b) (grvx-minmax64 a b 1))

;; binary16 to binary32, exact: a normal rebiased (127 - 15), a subnormal m * 2^-24 normalized by its leading bit
;; p = 31 - clz(m) (the exponent p + 103), infinities kept, every NaN the kit's quiet NaN
(defgrv-expand "h2f" (a)
  (let* ((zero (gx 0))
         (x (grv "and" a (gx #xFFFF)))
         (s (grv "shl" (grv "and" x (gx #x8000)) (gx 16)))
         (e (grv "and" (grv "shr" x (gx 10)) (gx 31)))
         (m (grv "and" x (gx #x3FF)))
         (norm (grv "or" (grv "shl" (grv "add" e (gx 112)) (gx 23)) (grv "shl" m (gx 13))))
         (lz (grv "clz" m))
         (sub (grv "or" (grv "shl" (grv "sub" (gx 134) lz) (gx 23))
                   (grv "and" (grv "shl" m (grv "sub" lz (gx 8))) (gx #x7FFFFF))))
         (finite (grv "select" (grv "eq" e zero) (grv "select" (grv "eq" m zero) zero sub) norm))
         (special (grv "select" (grv "eq" m zero) (grv "or" s (gx #x7F800000)) (gx #x7FC00000))))
    (declare (type u32 zero x s e m norm lz sub finite special))
    (grv "select" (grv "eq" e (gx 31)) special (grv "or" s finite))))

;; binary32 to binary16, to nearest, ties to even, in integers (a host that flushes binary32 subnormals gives the
;; same: they all round to a zero): a normal half (biased exponent 113 to 142) keeps 10 of the 23 bits, a subnormal
;; one (102 to 112) the whole significand shifted by 126 - e; a carry out of the significand moves the exponent, past
;; the largest into infinity; 143 up overflows; every NaN the kit's quiet NaN, unsigned
(defgrv-expand "f2h" (a)
  (let* ((zero (gx 0)) (one (gx 1))
         (s (grv "and" (grv "shr" a (gx 16)) (gx #x8000)))
         (e (grv "and" (grv "shr" a (gx 23)) (gx 255)))
         (m (grv "and" a (gx #x7FFFFF)))
         (normal (grv "ule" (gx 113) e))
         (subnormal (grv "band" (grv "ule" (gx 102) e) (grv "ult" e (gx 113))))
         (sh (grv "select" subnormal (grv "sub" (gx 126) e) (gx 14)))
         (mf (grv "or" m (gx #x800000)))
         (n (grv "select" normal (grv "or" (grv "shl" (grv "sub" e (gx 112)) (gx 10)) (grv "shr" m (gx 13)))
                 (grv "shr" mf sh)))
         (rem (grv "select" normal (grv "and" m (gx #x1FFF)) (grv "and" mf (grv "sub" (grv "shl" one sh) one))))
         (half (grv "select" normal (gx #x1000) (grv "shl" one (grv "sub" sh one))))
         (up (grv "bor" (grv "ult" half rem) (grv "band" (grv "eq" rem half) (grv "ne" (grv "and" n one) zero))))
         (r1 (grv "add" n (grv "select" up one zero)))
         (r2 (grv "select" (grv "ule" (gx 102) e) r1 zero))
         (r3 (grv "select" (grv "ule" (gx 143) e) (gx #x7C00) r2)))
    (declare (type u32 zero one s e m normal subnormal sh mf n rem half up r1 r2 r3))
    (grv "select" (grv "band" (grv "eq" e (gx 255)) (grv "ne" m zero)) (gx #x7E00) (grv "or" s r3))))

;;; ---- integers

(defparameter *grvx-q* 0 "GRVX-UDIVREM's quotient")

(defun grvx-udivrem (a b)
  "the quotient (*GRVX-Q*) and the remainder of A / B, unsigned, by restoring division -> the remainder"
  (declare (type u32 a b))
  (let ((r (gx 0)) (q (gx 0)) (one (gx 1)) (zero (gx 0)))
    (declare (type u32 r q one zero))
    (loop for i from 31 downto 0
          do (let* ((top (grv "ne" (grv "shr" r (gx 31)) zero))
                    (r2 (grv "or" (grv "shl" r one) (grv "and" (grv "shr" a (gx i)) one)))
                    (ge (grv "bor" top (grv "ule" b r2))))
               (declare (type u32 top r2 ge))
               (setq r (grv "select" ge (grv "sub" r2 b) r2))
               (setq q (grv "or" q (grv "select" ge (gx (ash 1 i)) zero)))))
    (setq *grvx-q* q)
    r))

(defun grvx-abs (a s)
  "A's magnitude, S its sign's mask (asr a 31)"
  (declare (type u32 a s))
  (grv "sub" (grv "xor" a s) s))

(defun grvx-pow2-shift (b)
  "shift amount 0..31 when node B is a constant power of 2, else +GRV-NONE+"
  (declare (type u32 b))
  (if (grv-const-p b)
      (let ((d (grv-imm-of b)))
        (declare (type u32 d))
        (if (and (/= d 0) (= (logand d (- d 1)) 0))
            (let ((w d))
              (declare (type u64 w))
              (- (integer-length (logand w (- w))) 1))
            +grv-none+))
      +grv-none+))

(defgrv-expand "udiv" (a b)
  (let ((sh (grvx-pow2-shift b)))
    (declare (type u32 sh))
    (cond ((= sh 0) a)
          ((/= sh +grv-none+) (grv "shr" a (gx sh)))
          (t (grvx-udivrem a b) *grvx-q*))))
(defgrv-expand "urem" (a b)
  (let ((sh (grvx-pow2-shift b)))
    (declare (type u32 sh))
    (cond ((= sh 0) (gx 0))
          ((/= sh +grv-none+) (grv "and" a (gx (- (grv-imm-of b) 1))))
          (t (grvx-udivrem a b)))))
(defgrv-expand "sdiv" (a b)
  (let ((sh (grvx-pow2-shift b)))
    (declare (type u32 sh))
    (cond ((= sh 0) a)
          ((and (/= sh +grv-none+) (<= sh 30))
           (let ((bias (grv "shr" (grv "asr" a (gx 31)) (gx (- 32 sh)))))
             (declare (type u32 bias))
             (grv "asr" (grv "add" a bias) (gx sh))))
          (t (let* ((sa (grv "asr" a (gx 31))) (sb (grv "asr" b (gx 31))) (s (grv "xor" sa sb)))
               (declare (type u32 sa sb s))
               (grvx-udivrem (grvx-abs a sa) (grvx-abs b sb))
               (grv "sub" (grv "xor" *grvx-q* s) s))))))
(defgrv-expand "srem" (a b)
  (let ((sh (grvx-pow2-shift b)))
    (declare (type u32 sh))
    (cond ((= sh 0) (gx 0))
          ((and (/= sh +grv-none+) (<= sh 30))
           (grv "sub" a (grv "shl" (grv-expand-sdiv a b) (gx sh))))
          (t (let* ((sa (grv "asr" a (gx 31))) (sb (grv "asr" b (gx 31))))
               (declare (type u32 sa sb))
               (grvx-abs (grvx-udivrem (grvx-abs a sa) (grvx-abs b sb)) sa))))))

(defun grvx-udivrem64 (a b)
  "the quotient (*GRVX-Q*) and the remainder of 64-bit A / B, unsigned, by restoring division -> the remainder"
  (declare (type u32 a b))
  (let ((r (grv-const64 0)) (q (grv-const64 0))
        (one64 (grv-const64 1)) (zero64 (grv-const64 0)) (one32 (gx 1)))
    (declare (type u32 r q one64 zero64 one32))
    (loop for i from 63 downto 0
          do (let* ((top (grv "ne64" (grv "shr64" r (gx 63)) zero64))
                    (bit (if (= i 0) (grv "and64" a one64) (grv "and64" (grv "shr64" a (gx i)) one64)))
                    (r2 (grv "or64" (grv "shl64" r one32) bit))
                    (ge (grv "bor" top (grv "ule64" b r2))))
               (declare (type u32 top bit r2 ge))
               (setq r (grv "select64" ge (grv "sub64" r2 b) r2))
               (setq q (grv "or64" q (grv "select64" ge (grv-const64 (ash 1 i)) zero64)))))
    (setq *grvx-q* q)
    r))

(defun grvx-abs64 (a s)
  "64-bit A's magnitude, S its sign's mask (asr64 a 63)"
  (declare (type u32 a s))
  (grv "sub64" (grv "xor64" a s) s))

(defun grvx-pow2-shift64 (b)
  "shift amount 0..63 when 64-bit node B is a constant power of 2, else +GRV-NONE+"
  (declare (type u32 b))
  (if (grv-const-p b)
      (let ((d (grv-imm64-of b)))
        (declare (type u64 d))
        (if (and (/= d 0) (= (logand d (- d 1)) 0))
            (- (integer-length d) 1)
            +grv-none+))
      +grv-none+))

(defgrv-expand "udiv64" (a b)
  (let ((sh (grvx-pow2-shift64 b)))
    (declare (type u32 sh))
    (cond ((= sh 0) a)
          ((/= sh +grv-none+) (grv "shr64" a (gx sh)))
          (t (grvx-udivrem64 a b) *grvx-q*))))
(defgrv-expand "urem64" (a b)
  (let ((sh (grvx-pow2-shift64 b)))
    (declare (type u32 sh))
    (cond ((= sh 0) (grv-const64 0))
          ((/= sh +grv-none+) (grv "and64" a (grv-const64 (- (grv-imm64-of b) 1))))
          (t (grvx-udivrem64 a b)))))
(defgrv-expand "sdiv64" (a b)
  (let ((sh (grvx-pow2-shift64 b)))
    (declare (type u32 sh))
    (cond ((= sh 0) a)
          ((and (/= sh +grv-none+) (<= sh 62))
           (let ((bias (grv "shr64" (grv "asr64" a (gx 63)) (gx (- 64 sh)))))
             (declare (type u32 bias))
             (grv "asr64" (grv "add64" a bias) (gx sh))))
          (t (let* ((sa (grv "asr64" a (gx 63))) (sb (grv "asr64" b (gx 63))) (s (grv "xor64" sa sb)))
               (declare (type u32 sa sb s))
               (grvx-udivrem64 (grvx-abs64 a sa) (grvx-abs64 b sb))
               (grv "sub64" (grv "xor64" *grvx-q* s) s))))))
(defgrv-expand "srem64" (a b)
  (let ((sh (grvx-pow2-shift64 b)))
    (declare (type u32 sh))
    (cond ((= sh 0) (grv-const64 0))
          ((and (/= sh +grv-none+) (<= sh 62))
           (grv "sub64" a (grv "shl64" (grv-expand-sdiv64 a b) (gx sh))))
          (t (let* ((sa (grv "asr64" a (gx 63))) (sb (grv "asr64" b (gx 63))))
               (declare (type u32 sa sb))
               (grvx-abs64 (grvx-udivrem64 (grvx-abs64 a sa) (grvx-abs64 b sb)) sa))))))
(defgrv-expand "popcnt" (a)
  (let* ((v1 (grv "sub" a (grv "and" (grv "shr" a (gx 1)) (gx #x55555555))))
         (v2 (grv "add" (grv "and" v1 (gx #x33333333)) (grv "and" (grv "shr" v1 (gx 2)) (gx #x33333333))))
         (v3 (grv "and" (grv "add" v2 (grv "shr" v2 (gx 4))) (gx #x0F0F0F0F)))
         (v4 (grv "add" v3 (grv "shr" v3 (gx 8)))))
    (declare (type u32 v1 v2 v3 v4))
    (grv "and" (grv "add" v4 (grv "shr" v4 (gx 16))) (gx 63))))
(defgrv-expand "clz" (a)
  (let ((x a) (n (gx 0)) (zero (gx 0)))
    (declare (type u32 x n zero))
    ;; halves of 16, 8, 4, 2, 1 bits
    (let ((s 16))
      (declare (type u32 s))
      (loop
        (when (= s 0) (return))
        (let ((z (grv "eq" (grv "shr" x (gx (- 32 s))) zero)))
          (declare (type u32 z))
          (setq n (grv "add" n (grv "select" z (gx s) zero)))
          (setq x (grv "select" z (grv "shl" x (gx s)) x)))
        (setq s (ash s -1))))
    (grv "select" (grv "eq" a zero) (gx 32) n)))

;;; ---- division

(defparameter *grvx-e* 0 "GRVX-NORM's exponent")
(defparameter *grvx-r* 0 "GRVX-DIV-STEP's remainder")

(defun grvx-sel (c a b) (declare (type u32 c a b)) (grv "select" c a b))

(defun grvx-norm (x)
  "the significand of the finite nonzero float X normalized to [2^23, 2^24) -> its node; the exponent
   (signed, the significand's unit 2^(e - 150)) in *GRVX-E*"
  (declare (type u32 x))
  (let* ((e (grv "and" (grv "shr" x (gx 23)) (gx 255)))
         (m (grv "and" x (gx #x7FFFFF)))
         (sub (grv "eq" e (gx 0)))
         (mf (grvx-sel sub m (grv "or" m (gx #x800000))))
         ;; a subnormal's leading zeros past the 8 of a normal significand (0 for a normal one)
         (sh (grvx-sel sub (grv "sub" (grv "clz" mf) (gx 8)) (gx 0))))
    (declare (type u32 e m sub mf sh))
    (setq *grvx-e* (grv "sub" (grvx-sel sub (gx 1) e) sh))
    (grv "shl" mf sh)))

(defun grvx-div-step (r mb k)
  "floor(R * 2^K / MB) and the remainder in *GRVX-R* (R < MB < 2^24, K <= 8)"
  (declare (type u32 r mb k))
  (let* ((n (grv "shl" r (gx k))) (q (grv "udiv" n mb)))
    (declare (type u32 n q))
    (setq *grvx-r* (grv "sub" n (grv "mul" q mb)))
    q))

(defun grvx-fdiv (a b)
  "A / B, binary32, rounded to nearest even, of integer kinds"
  (declare (type u32 a b))
  (let* ((s (grv "and" (grv "xor" a b) (gx #x80000000)))
         (aa (grv "and" a (gx #x7FFFFFFF))) (ab (grv "and" b (gx #x7FFFFFFF)))
         (nan-a (grv "ult" (gx #x7F800000) aa)) (nan-b (grv "ult" (gx #x7F800000) ab))
         (inf-a (grv "eq" aa (gx #x7F800000))) (inf-b (grv "eq" ab (gx #x7F800000)))
         (zero-a (grv "eq" aa (gx 0))) (zero-b (grv "eq" ab (gx 0)))
         (nan (grv "bor" (grv "bor" nan-a nan-b) (grv "bor" (grv "band" inf-a inf-b) (grv "band" zero-a zero-b))))
         (inf (grv "bor" inf-a zero-b)) (zero (grv "bor" zero-a inf-b))
         (ma (grvx-norm aa)) (ea *grvx-e*)
         (mb (grvx-norm ab)) (eb *grvx-e*)
         ;; ma * 2^25 / mb in four steps: 9, 8, 8 and 1 bits
         (q1 (grvx-div-step ma mb 8)) (r1 *grvx-r*)
         (q2 (grvx-div-step r1 mb 8)) (r2 *grvx-r*)
         (q3 (grvx-div-step r2 mb 8)) (r3 *grvx-r*)
         (q4 (grvx-div-step r3 mb 1)) (r4 *grvx-r*)
         (q (grv "or" (grv "or" (grv "shl" q1 (gx 17)) (grv "shl" q2 (gx 9))) (grv "or" (grv "shl" q3 (gx 1)) q4)))
         (sticky (grv "ne" r4 (gx 0)))
         ;; [2^25, 2^26): the significand, a guard bit and a round bit; the biased exponent e
         (big (grv "ule" (gx #x2000000) q))
         (m (grvx-sel big q (grv "shl" q (gx 1))))
         (e (grv "add" (grv "sub" ea eb) (grvx-sel big (gx 127) (gx 126))))
         ;; a subnormal result: shifted right 1 - e more (at most 31), the bits shifted out sticky
         (tiny (grv "slt" e (gx 1)))
         (shn (grv "sub" (gx 1) e))
         (sh (grvx-sel tiny (grvx-sel (grv "slt" shn (gx 31)) shn (gx 31)) (gx 0)))
         (lost (grv "and" m (grv "sub" (grv "shl" (gx 1) sh) (gx 1))))
         (st (grv "bor" sticky (grv "ne" lost (gx 0))))
         (m2 (grv "shr" m sh))
         (mant (grv "shr" m2 (gx 2)))
         (rb (grv "ne" (grv "and" m2 (gx 2)) (gx 0)))
         (st2 (grv "bor" st (grv "ne" (grv "and" m2 (gx 1)) (gx 0))))
         (up (grv "band" rb (grv "bor" st2 (grv "ne" (grv "and" mant (gx 1)) (gx 0)))))
         (mr (grv "add" mant (grvx-sel up (gx 1) (gx 0))))
         ;; the exponent field below the significand's unit bit: e - 1, or 0 for a subnormal
         (bits (grv "add" (grv "shl" (grvx-sel tiny (gx 0) (grv "sub" e (gx 1))) (gx 23)) mr))
         (ovf (grv "bor" (grv "band" (grv "bnot" tiny) (grv "slt" (gx 254) e))
                   (grv "ule" (gx #x7F800000) bits)))
         (fin (grv "or" s (grvx-sel ovf (gx #x7F800000) bits))))
    (declare (type u32 s aa ab nan-a nan-b inf-a inf-b zero-a zero-b nan inf zero ma ea mb eb q1 r1 q2 r2 q3 r3
                   q4 r4 q sticky big m e tiny shn sh lost st m2 mant rb st2 up mr bits ovf fin))
    (grvx-sel nan (gx #x7FC00000)
              (grvx-sel inf (grv "or" s (gx #x7F800000))
                        (grvx-sel zero s fin)))))

(defgrv-expand "fdiv" (a b) (grvx-fdiv a b))
(defgrv-expand "frcp" (a) (grvx-fdiv (gx #x3F800000) a))
(defgrv-expand "frsq" (a) (grvx-fdiv (gx #x3F800000) (grv "fsqrt" a)))
(defgrv-expand "funpack-unorm8" (a) (grvx-fdiv (grv "u2f" (grv "and" a (gx 255))) (gx #x437F0000)))

;;; ---- packing

(defgrv-expand "fpack-unorm8" (a)
  ;; fsat: 1 above 1, A above 0, else +0 (a NaN too); then * 255, exact below 2^24: the integer part and
  ;; the fraction, up when the fraction is above a half, or a half and the integer odd
  (let* ((c (grvx-sel (grv "flt" (gx #x3F800000) a) (gx #x3F800000) (grvx-sel (grv "flt" (gx 0) a) a (gx 0))))
         (x (grv "fmul" c (gx #x437F0000)))
         (r (grv "ftrunc" x)) (f (grv "fsub" x r)) (i (grv "f2u" r))
         (up (grv "bor" (grv "flt" (gx #x3F000000) f)
                  (grv "band" (grv "feq" f (gx #x3F000000)) (grv "ne" (grv "and" i (gx 1)) (gx 0))))))
    (declare (type u32 c x r f i up))
    (grv "add" i (grvx-sel up (gx 1) (gx 0)))))

;;; ---- the run time's dispatch

(defmacro grv-expand-case (kind a b c)
  "the expansion of KIND on A B C -> its node"
  `(case ,kind
     ,@(loop for k in (grv-expansion-kinds)
             collect (let ((n (length (grv-kind-prop k :params))))
                       `(,(grv-kind-number k)
                         (,(intern (format nil "GRV-EXPAND-~:@(~A~)" k)) ,@(subseq (list a b c) 0 n)))))
     (t 0)))

(defun grv-expand (kind a b c)
  "the expansion of node kind KIND on A B C (GRV-NODE, *GRV-KIND-EXPAND*)"
  (declare (type u32 kind a b c))
  (grv-expand-case kind a b c))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun grv-build-expand-table (kinds)
    "Build a fresh 256-entry (unsigned-byte 8) expand table with KINDS (names) marked 1."
    (let ((a (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
      (dolist (k kinds a)
        (setf (aref a (grv-kind-number k)) 1)))))

(defmacro grv-make-expand-table (&rest kinds)
  "Build a fresh 256-entry (unsigned-byte 8) expand table with KINDS (names) marked 1."
  `(let ((a (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
     ,@(loop for k in kinds collect `(setf (aref a ,(grv-kind-number k)) 1))
     a))

(defun grv-register-expand (backend kinds)
  "Register KINDS (a list of kind names) as BACKEND's per-backend expand table -> the table."
  (grv-register-expand-table backend (grv-build-expand-table kinds)))

(defmacro grv-define-expand-table (var backend &rest kinds)
  "Define VAR as BACKEND's 256-entry expand table for KINDS and register it under BACKEND."
  `(progn
     (declaim (type (simple-array (unsigned-byte 8) (256)) ,var))
     (defparameter ,var (grv-make-expand-table ,@kinds)
       ,(format nil "256-entry *GRV-KIND-EXPAND* table for ~S." backend))
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (grv-register-expand-table ,backend (grv-build-expand-table ',kinds) ',var))))

(defmacro grv-populate-expand-table (var backend &rest kinds)
  "Populate already-defined 256-entry table VAR for BACKEND with KINDS and register it under BACKEND."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dotimes (i 256) (setf (aref ,var i) 0))
     ,@(loop for k in kinds collect `(setf (aref ,var ,(grv-kind-number k)) 1))
     (grv-register-expand-table ,backend ,var ',var)))

(defmacro grv-expand-set (backend &rest kinds)
  "Register KINDS (names) as BACKEND's per-backend expand table (never mutates :DEFAULT) -> table."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (grv-register-expand-table ,backend (grv-make-expand-table ,@kinds))))
