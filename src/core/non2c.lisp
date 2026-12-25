;;;; non2c.lisp - non-two's-complement arithmetic: ones'-complement, sign-magnitude, biased, and BCD.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architecture-independent representations, static-subset runtime primitives, lowering forms,
;;;; and exact algebraic rewrite rules for non-two's-complement integer encodings:
;;;;   1. Ones'-complement (arbitrary width W >= 2): end-around carry add/sub, bitwise-not
;;;;      negation, -0 canonicalisation, zero/sign/overflow/comparison predicates, multiply,
;;;;      and exact conversion to/from two's-complement.
;;;;   2. Sign-magnitude (arbitrary width W >= 2): sign/magnitude pack/unpack, signed-zero
;;;;      canonicalisation, add/sub/mul/neg/abs/compare, total-order key bijection, and
;;;;      conversion to/from two's-complement.
;;;;   3. Biased / Excess-K (arbitrary width W >= 1 and integer bias K): encode/decode,
;;;;      biased add/sub/neg/rescale, unsigned order equivalence, and two's-complement conversion.
;;;;   4. Packed and unpacked BCD / decimal (arbitrary digit count N >= 1): radix-10 digit
;;;;      validity, binary<->BCD conversion, branchless parallel excess-6 SWAR packed add/sub,
;;;;      unpacked digit-carry add/sub, and byte-level decimal adjust (DAA / DAS).

(in-package :core)

;;; ============================================================================
;;; 0. Compile-time bit-pattern constants for non-2C representations
;;; ============================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun non2c-mask (w)
    "W-bit unsigned mask 2^W - 1"
    (1- (ash 1 w)))

  (defun non2c-sign-bit (w)
    "sign bit mask 2^(W-1) for W-bit signed representations"
    (ash 1 (1- w)))

  (defun non2c-mag-mask (w)
    "magnitude bitmask 2^(W-1) - 1 for W-bit sign-magnitude representations"
    (1- (ash 1 (1- w))))

  (defun bcd-rep-nibble (n digit)
    "N-nibble packed constant with DIGIT (0..15) repeated in every 4-bit nibble"
    (let ((acc 0))
      (dotimes (i n acc)
        (setq acc (logior acc (ash digit (* 4 i)))))))

  (defun bcd-rep1 (n) "N-nibble constant #x11...1 (0 when N <= 0)" (if (> n 0) (bcd-rep-nibble n 1) 0))
  (defun bcd-rep6 (n) "N-nibble constant #x66...6 (0 when N <= 0)" (if (> n 0) (bcd-rep-nibble n 6) 0)))

;;; ============================================================================
;;; 1. Ones'-complement arithmetic (arbitrary width W >= 2, static-subset macros)
;;; ============================================================================

;; Bitwise-not negation: -(+0) = -0 (all ones), -(-0) = +0, -x = ~x mod 2^W
(defmacro oc-neg (w x)
  `(wrap ,w (lognot ,x)))

;; Sign bit: 1 for negative (including -0), 0 for non-negative (including +0)
(defmacro oc-sign (w x)
  `(bit-at ,x ,(1- w)))

;; Negative-zero predicate: true iff low W bits are all ones (2^W - 1)
(defmacro oc-neg-zero-p (w x)
  `(= (wrap ,w ,x) ,(non2c-mask w)))

;; Zero predicate (true for both +0 and -0): (x + 1) mod 2^W <= 1
(defmacro oc-zero-p (w x)
  `(<= (wrap ,w (+ ,x 1)) 1))

;; Canonicalise negative zero (-0 -> +0); every other pattern unchanged
(defmacro oc-canon (w x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,w ,x)))
       (if (= ,v ,(non2c-mask w)) 0 ,v))))

;; Absolute value: maps both +0 and -0 to +0, and -k to +k
(defmacro oc-abs (w x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,w ,x)))
       (if (= (bit-at ,v ,(1- w)) 1) (wrap ,w (lognot ,v)) ,v))))

;; Signed integer value of W-bit ones'-complement X: (sext W X) + sign_bit(X)
(defmacro oc-to-int (w x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,w ,x)))
       (+ (sext ,w ,v) (bit-at ,v ,(1- w))))))

;; Convert W-bit ones'-complement X to W-bit two's-complement bit pattern (-0 -> +0)
(defmacro oc-to-tc (w x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,w ,x)))
       (wrap ,w (+ ,v (bit-at ,v ,(1- w)))))))

;; Convert W-bit two's-complement X (except -2^(W-1)) to W-bit ones'-complement (+0 for 0)
(defmacro tc-to-oc (w x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,w ,x)))
       (wrap ,w (- ,v (bit-at ,v ,(1- w)))))))

;; Convert signed integer V in [-(2^(W-1)-1), 2^(W-1)-1] to W-bit ones'-complement
(defmacro int-to-oc (w v)
  (let ((s (gensym "S")))
    `(let ((,s ,v))
       (if (< ,s 0) (wrap ,w (- ,s 1)) (wrap ,w ,s)))))

;; End-around carry addition: (a + b + carry_out(W, a, b)) mod 2^W
(defmacro oc-add (w a b)
  (let ((va (gensym "A")) (vb (gensym "B")))
    `(let ((,va (wrap ,w ,a)) (,vb (wrap ,w ,b)))
       (wrap ,w (+ (wrap ,w (+ ,va ,vb)) (carry-out ,w ,va ,vb))))))

;; Canonicalised end-around carry addition (normalises -0 result to +0)
(defmacro oc-add-canon (w a b)
  `(oc-canon ,w (oc-add ,w ,a ,b)))

;; End-around carry subtraction: a + (~b)
(defmacro oc-sub (w a b)
  `(oc-add ,w ,a (oc-neg ,w ,b)))

;; Signed overflow of W-bit ones'-complement addition (0 or 1)
(defmacro oc-add-overflow (w a b)
  (let ((va (gensym "A")) (vb (gensym "B")) (sa (gensym "SA")) (sb (gensym "SB")) (sr (gensym "SR")))
    `(let* ((,va (wrap ,w ,a))
            (,vb (wrap ,w ,b))
            (,sa (bit-at ,va ,(1- w)))
            (,sb (bit-at ,vb ,(1- w)))
            (,sr (bit-at (oc-add ,w ,va ,vb) ,(1- w))))
       (b2i (and (= ,sa ,sb) (/= ,sr ,sa))))))

;; Ones'-complement multiplication (truncating magnitude to W-1 bits, sign = sa ^ sb)
(defmacro oc-mul (w a b)
  (let ((va (gensym "A")) (vb (gensym "B")) (neg (gensym "NEG")) (mag (gensym "MAG")))
    `(let* ((,va (wrap ,w ,a))
            (,vb (wrap ,w ,b))
            (,neg (logxor (bit-at ,va ,(1- w)) (bit-at ,vb ,(1- w))))
            (,mag (wrap ,(1- w) (* (oc-abs ,w ,va) (oc-abs ,w ,vb)))))
       (if (= ,neg 1) (wrap ,w (lognot ,mag)) ,mag))))

;; Ones'-complement equality (+0 equals -0)
(defmacro oc-eq (w a b)
  `(= (oc-canon ,w ,a) (oc-canon ,w ,b)))

;; Ones'-complement signed less-than (+0 equals -0)
(defmacro oc-lt (w a b)
  `(< (oc-to-int ,w ,a) (oc-to-int ,w ,b)))

;;; ============================================================================
;;; 2. Sign-magnitude arithmetic (arbitrary width W >= 2, static-subset macros)
;;; ============================================================================

;; Sign bit (0 = positive, 1 = negative)
(defmacro sm-sign (w x)
  `(bit-at ,x ,(1- w)))

;; Unsigned magnitude (low W-1 bits)
(defmacro sm-mag (w x)
  `(wrap ,(1- w) ,x))

;; Pack sign bit and (W-1)-bit magnitude into a W-bit sign-magnitude word
(defmacro sm-pack (w sign mag)
  `(logior (ash (logand ,sign 1) ,(1- w)) (wrap ,(1- w) ,mag)))

;; Negation: flip sign bit (swaps +0 and -0)
(defmacro sm-neg (w x)
  `(logxor (wrap ,w ,x) ,(non2c-sign-bit w)))

;; Absolute value: clear sign bit (maps -0 -> +0)
(defmacro sm-abs (w x)
  `(wrap ,(1- w) ,x))

;; Zero predicate (true for both +0 and -0)
(defmacro sm-zero-p (w x)
  `(= (wrap ,(1- w) ,x) 0))

;; Negative-zero predicate (sign=1, mag=0)
(defmacro sm-neg-zero-p (w x)
  `(= (wrap ,w ,x) ,(non2c-sign-bit w)))

;; Canonicalise negative zero (-0 -> +0)
(defmacro sm-canon (w x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,w ,x)))
       (if (= (wrap ,(1- w) ,v) 0) 0 ,v))))

;; Signed integer value of W-bit sign-magnitude X
(defmacro sm-to-int (w x)
  (let ((v (gensym "V")) (m (gensym "M")))
    `(let* ((,v (wrap ,w ,x))
            (,m (wrap ,(1- w) ,v)))
       (if (= (bit-at ,v ,(1- w)) 1) (- ,m) ,m))))

;; Convert W-bit sign-magnitude X to W-bit two's-complement bit pattern
(defmacro sm-to-tc (w x)
  `(wrap ,w (sm-to-int ,w ,x)))

;; Convert W-bit two's-complement X (except -2^(W-1)) to W-bit sign-magnitude
(defmacro tc-to-sm (w x)
  (let ((s (gensym "S")))
    `(let ((,s (sext ,w ,x)))
       (if (< ,s 0)
           (logior ,(non2c-sign-bit w) (wrap ,(1- w) (- ,s)))
           (wrap ,(1- w) ,s)))))

;; Convert signed integer V in [-(2^(W-1)-1), 2^(W-1)-1] to W-bit sign-magnitude
(defmacro int-to-sm (w v)
  (let ((s (gensym "S")))
    `(let ((,s ,v))
       (if (< ,s 0)
           (logior ,(non2c-sign-bit w) (wrap ,(1- w) (- ,s)))
           (wrap ,(1- w) ,s)))))

;; Sign-magnitude addition (exact cancellation produces +0; same-sign wraps magnitude mod 2^(W-1))
(defmacro sm-add (w a b)
  (let ((va (gensym "A")) (vb (gensym "B")) (sa (gensym "SA")) (sb (gensym "SB"))
        (ma (gensym "MA")) (mb (gensym "MB")))
    `(let* ((,va (wrap ,w ,a))
            (,vb (wrap ,w ,b))
            (,sa (bit-at ,va ,(1- w)))
            (,sb (bit-at ,vb ,(1- w)))
            (,ma (wrap ,(1- w) ,va))
            (,mb (wrap ,(1- w) ,vb)))
       (if (= ,sa ,sb)
           (sm-pack ,w ,sa (+ ,ma ,mb))
           (if (> ,ma ,mb)
               (sm-pack ,w ,sa (- ,ma ,mb))
               (if (> ,mb ,ma)
                   (sm-pack ,w ,sb (- ,mb ,ma))
                   0))))))

;; Sign-magnitude subtraction: a + (-b)
(defmacro sm-sub (w a b)
  `(sm-add ,w ,a (sm-neg ,w ,b)))

;; Sign-magnitude multiplication: sign = sa ^ sb, magnitude = (ma * mb) mod 2^(W-1)
(defmacro sm-mul (w a b)
  (let ((va (gensym "A")) (vb (gensym "B")))
    `(let ((,va (wrap ,w ,a)) (,vb (wrap ,w ,b)))
       (sm-pack ,w
                (logxor (bit-at ,va ,(1- w)) (bit-at ,vb ,(1- w)))
                (* (wrap ,(1- w) ,va) (wrap ,(1- w) ,vb))))))

;; Sign-magnitude equality (+0 equals -0)
(defmacro sm-eq (w a b)
  `(= (sm-canon ,w ,a) (sm-canon ,w ,b)))

;; Sign-magnitude signed less-than (+0 equals -0)
(defmacro sm-lt (w a b)
  `(< (sm-to-int ,w ,a) (sm-to-int ,w ,b)))

;; Order-preserving bijection from W-bit sign-magnitude to W-bit signed two's-complement
;; (-0 maps to -1, +0 maps to 0, preserving total order with -0 < +0)
(defmacro sm-order-key (w x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,w ,x)))
       (sext ,w (logxor ,v (if (= (bit-at ,v ,(1- w)) 1) ,(non2c-mag-mask w) 0))))))

;;; ============================================================================
;;; 3. Biased / Excess-K arithmetic (arbitrary width W >= 1 and bias K)
;;; ============================================================================

;; Encode signed integer V into W-bit Excess-K unsigned bit pattern: (V + K) mod 2^W
(defmacro bias-encode (w k v)
  `(wrap ,w (+ ,v ,k)))

;; Decode W-bit Excess-K unsigned bit pattern U to signed integer: (wrap W U) - K
(defmacro bias-decode (w k u)
  `(- (wrap ,w ,u) ,k))

;; Biased addition: (a + b - K) mod 2^W
(defmacro bias-add (w k a b)
  `(wrap ,w (- (+ (wrap ,w ,a) (wrap ,w ,b)) ,k)))

;; Biased subtraction: (a - b + K) mod 2^W
(defmacro bias-sub (w k a b)
  `(wrap ,w (+ (- (wrap ,w ,a) (wrap ,w ,b)) ,k)))

;; Biased negation: (2*K - a) mod 2^W
(defmacro bias-neg (w k a)
  `(wrap ,w (- ,(* 2 k) (wrap ,w ,a))))

;; Re-bias from Excess-K1 to Excess-K2: (a + (K2 - K1)) mod 2^W
(defmacro bias-rescale (w k1 k2 a)
  `(wrap ,w (+ (wrap ,w ,a) ,(- k2 k1))))

;; Biased comparison: unsigned order directly matches value order (independent of K)
(defmacro bias-lt (w k a b)
  (declare (ignore k))
  `(< (wrap ,w ,a) (wrap ,w ,b)))

(defmacro bias-eq (w k a b)
  (declare (ignore k))
  `(= (wrap ,w ,a) (wrap ,w ,b)))

;; Convert W-bit Excess-K to/from W-bit two's-complement bit pattern
;; (for offset binary K = 2^(W-1), both reduce to flipping the sign bit via LOGXOR)
(defmacro bias-to-tc (w k u)
  (if (and (integerp w) (integerp k) (= k (non2c-sign-bit w)))
      `(logxor (wrap ,w ,u) ,k)
      `(wrap ,w (- (wrap ,w ,u) ,k))))

(defmacro tc-to-bias (w k x)
  (if (and (integerp w) (integerp k) (= k (non2c-sign-bit w)))
      `(logxor (wrap ,w ,x) ,k)
      `(wrap ,w (+ (wrap ,w ,x) ,k))))

;;; ============================================================================
;;; 4. Packed & unpacked BCD / decimal arithmetic (arbitrary digit count N >= 1)
;;; ============================================================================

;; Extract nibble I (0 = least significant decimal digit) from packed BCD X
(defmacro bcd-nibble (x i)
  `(bit-field ,x (* 4 ,i) 4))

;; Extract byte I (0 = least significant decimal digit) from unpacked BCD X
(defmacro bcd-unpack-digit (x i)
  `(bit-field ,x (* 8 ,i) 8))

;; Predicate: are all N nibbles of packed BCD X valid decimal digits (<= 9)?
(defmacro bcd-packed-valid-p (n x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,(* 4 n) ,x)))
       (and ,@(loop for i below n collect `(<= (bit-field ,v ,(* 4 i) 4) 9))))))

;; Predicate: are all N bytes of unpacked BCD X valid decimal digits (<= 9)?
(defmacro bcd-unpacked-valid-p (n x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,(* 8 n) ,x)))
       (and ,@(loop for i below n collect `(<= (bit-field ,v ,(* 8 i) 8) 9))))))

;; Convert N-nibble packed BCD X to binary unsigned integer: sum_{i=0}^{N-1} d_i * 10^i
(defmacro bcd-packed-to-bin (n x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,(* 4 n) ,x)))
       (+ ,@(loop for i below n
                  for p10 = 1 then (* p10 10)
                  collect (if (= i 0)
                              `(bit-field ,v 0 4)
                              `(* (bit-field ,v ,(* 4 i) 4) ,p10)))))))

;; Convert N-byte unpacked BCD X to binary unsigned integer
(defmacro bcd-unpacked-to-bin (n x)
  (let ((v (gensym "V")))
    `(let ((,v (wrap ,(* 8 n) ,x)))
       (+ ,@(loop for i below n
                  for p10 = 1 then (* p10 10)
                  collect (if (= i 0)
                              `(bit-field ,v 0 8)
                              `(* (bit-field ,v ,(* 8 i) 8) ,p10)))))))

;; Branchless SWAR parallel packed BCD addition (N nibbles, W = 4*N bits):
;;   Add 0x66...6 to A (cannot overflow any valid BCD nibble), add B + cin,
;;   recover each nibble's binary carry-out from (sum ^ a6 ^ b) and carry-out(W),
;;   and subtract 6 from every nibble that did NOT carry.
(defmacro bcd-packed-add-val (n a b &optional (cin 0))
  (let* ((w (* 4 n))
         (va (gensym "A")) (vb (gensym "B")) (vc (gensym "C"))
         (a6 (gensym "A6")) (s (gensym "S")) (co (gensym "CO"))
         (cn (gensym "CN")) (nc (gensym "NC")))
    `(let* ((,va (wrap ,w ,a))
            (,vb (wrap ,w ,b))
            (,vc (logand ,cin 1))
            (,a6 (+ ,va ,(bcd-rep6 n)))
            (,s (wrap ,w (+ ,a6 ,vb ,vc)))
            (,co (carry-out ,w ,a6 ,vb ,vc))
            (,cn (logior (logand (ash (logxor ,s ,a6 ,vb) -4) ,(bcd-rep1 (1- n)))
                         (ash ,co ,(* 4 (1- n)))))
            (,nc (logxor ,cn ,(bcd-rep1 n))))
       (wrap ,w (- ,s (* 6 ,nc))))))

(defmacro bcd-packed-add-carry (n a b &optional (cin 0))
  (let* ((w (* 4 n))
         (va (gensym "A")) (vb (gensym "B")) (vc (gensym "C")))
    `(let ((,va (wrap ,w ,a)) (,vb (wrap ,w ,b)) (,vc (logand ,cin 1)))
       (carry-out ,w (+ ,va ,(bcd-rep6 n)) ,vb ,vc))))

;; Branchless SWAR parallel packed BCD subtraction (N nibbles, W = 4*N bits):
;;   Compute binary difference diff = (A - B - bin) mod 2^W and top borrow,
;;   recover each nibble's borrow-out from (diff ^ A ^ B) and borrow-out(W),
;;   and subtract 6 from every nibble that borrowed.
(defmacro bcd-packed-sub-val (n a b &optional (bin 0))
  (let* ((w (* 4 n))
         (va (gensym "A")) (vb (gensym "B")) (vc (gensym "C"))
         (d (gensym "D")) (bo (gensym "BO")) (bn (gensym "BN")))
    `(let* ((,va (wrap ,w ,a))
            (,vb (wrap ,w ,b))
            (,vc (logand ,bin 1))
            (,d (wrap ,w (- ,va ,vb ,vc)))
            (,bo (borrow-out ,w ,va ,vb ,vc))
            (,bn (logior (logand (ash (logxor ,d ,va ,vb) -4) ,(bcd-rep1 (1- n)))
                         (ash ,bo ,(* 4 (1- n))))))
       (wrap ,w (- ,d (* 6 ,bn))))))

(defmacro bcd-packed-sub-borrow (n a b &optional (bin 0))
  (let* ((w (* 4 n))
         (va (gensym "A")) (vb (gensym "B")) (vc (gensym "C")))
    `(let ((,va (wrap ,w ,a)) (,vb (wrap ,w ,b)) (,vc (logand ,bin 1)))
       (borrow-out ,w ,va ,vb ,vc))))

;; Byte-level Decimal Adjust after Addition (DAA): adjusts 8-bit binary sum VAL
;; given half-carry HC (from bit 3) and carry C (from bit 7).
(defmacro bcd-daa-val (val hc c)
  (let ((v (gensym "V")) (lo (gensym "LO")) (hi (gensym "HI")))
    `(let* ((,v (wrap 8 ,val))
            (,lo (if (or (/= (logand ,hc 1) 0) (> (logand ,v 15) 9)) 6 0))
            (,hi (if (or (/= (logand ,c 1) 0) (> ,v #x99)) #x60 0)))
       (wrap 8 (+ ,v ,lo ,hi)))))

(defmacro bcd-daa-carry (val hc c)
  (declare (ignore hc))
  (let ((v (gensym "V")))
    `(let ((,v (wrap 8 ,val)))
       (b2i (or (/= (logand ,c 1) 0) (> ,v #x99))))))

;; Byte-level Decimal Adjust after Subtraction (DAS): adjusts 8-bit binary diff VAL
;; given half-borrow HB (from bit 3) and borrow B (from bit 7).
(defmacro bcd-das-val (val hb b)
  (let ((v (gensym "V")) (lo (gensym "LO")) (hi (gensym "HI")))
    `(let* ((,v (wrap 8 ,val))
            (,lo (if (or (/= (logand ,hb 1) 0) (> (logand ,v 15) 9)) 6 0))
            (,hi (if (or (/= (logand ,b 1) 0) (> ,v #x99)) #x60 0)))
       (wrap 8 (- ,v ,lo ,hi)))))

(defmacro bcd-das-borrow (val hb b)
  (declare (ignore hb))
  (let ((v (gensym "V")))
    `(let ((,v (wrap 8 ,val)))
       (b2i (or (/= (logand ,b 1) 0) (> ,v #x99))))))

;;; ============================================================================
;;; 5. Compile-time BCD / non-2C evaluation helpers & lowering / rewrite engine
;;; ============================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun bin-to-bcd-packed (n v)
    "encode non-negative integer V (mod 10^N) as an N-nibble packed BCD integer"
    (let ((rem (mod v (expt 10 n)))
          (out 0))
      (dotimes (i n out)
        (multiple-value-bind (q d) (floor rem 10)
          (setq out (logior out (ash d (* 4 i)))
                rem q)))))

  (defun bin-to-bcd-unpacked (n v)
    "encode non-negative integer V (mod 10^N) as an N-byte unpacked BCD integer"
    (let ((rem (mod v (expt 10 n)))
          (out 0))
      (dotimes (i n out)
        (multiple-value-bind (q d) (floor rem 10)
          (setq out (logior out (ash d (* 8 i)))
                rem q)))))

  (defun bcd-packed-add (n a b &optional (cin 0))
    "exact N-nibble packed BCD addition returning (values sum cout)"
    (let* ((w (* 4 n))
           (va (logand a (non2c-mask w)))
           (vb (logand b (non2c-mask w)))
           (vc (logand cin 1))
           (a6 (+ va (bcd-rep6 n)))
           (raw (+ a6 vb vc))
           (s (logand raw (non2c-mask w)))
           (co (logand (ash raw (- w)) 1))
           (cn (logior (logand (ash (logxor s a6 vb) -4) (bcd-rep1 (1- n)))
                       (ash co (* 4 (1- n)))))
           (nc (logxor cn (bcd-rep1 n))))
      (values (logand (- s (* 6 nc)) (non2c-mask w)) co)))

  (defun bcd-packed-sub (n a b &optional (bin 0))
    "exact N-nibble packed BCD subtraction returning (values diff bout)"
    (let* ((w (* 4 n))
           (va (logand a (non2c-mask w)))
           (vb (logand b (non2c-mask w)))
           (vc (logand bin 1))
           (raw (- va vb vc))
           (d (logand raw (non2c-mask w)))
           (bo (if (< raw 0) 1 0))
           (bn (logior (logand (ash (logxor d va vb) -4) (bcd-rep1 (1- n)))
                       (ash bo (* 4 (1- n))))))
      (values (logand (- d (* 6 bn)) (non2c-mask w)) bo)))

  (defun bcd-unpacked-add (n a b &optional (cin 0))
    "exact N-byte unpacked BCD addition returning (values sum cout)"
    (let ((c (logand cin 1))
          (out 0))
      (dotimes (i n (values out c))
        (let* ((da (logand (ash a (* -8 i)) #xFF))
               (db (logand (ash b (* -8 i)) #xFF))
               (s (+ da db c)))
          (if (>= s 10)
              (setq out (logior out (ash (- s 10) (* 8 i))) c 1)
              (setq out (logior out (ash s (* 8 i))) c 0))))))

  (defun bcd-unpacked-sub (n a b &optional (bin 0))
    "exact N-byte unpacked BCD subtraction returning (values diff bout)"
    (let ((bw (logand bin 1))
          (out 0))
      (dotimes (i n (values out bw))
        (let* ((da (logand (ash a (* -8 i)) #xFF))
               (db (logand (ash b (* -8 i)) #xFF))
               (d (- da db bw)))
          (if (< d 0)
              (setq out (logior out (ash (+ d 10) (* 8 i))) bw 1)
              (setq out (logior out (ash d (* 8 i))) bw 0))))))

  (defun bcd-daa (val hc c)
    "exact 8-bit Decimal Adjust after Addition returning (values adjusted-byte cout)"
    (let* ((v (logand val #xFF))
           (lo (if (or (/= (logand hc 1) 0) (> (logand v #xF) 9)) 6 0))
           (hi-p (or (/= (logand c 1) 0) (> v #x99)))
           (hi (if hi-p #x60 0)))
      (values (logand (+ v lo hi) #xFF) (if hi-p 1 0))))

  (defun bcd-das (val hb b)
    "exact 8-bit Decimal Adjust after Subtraction returning (values adjusted-byte bout)"
    (let* ((v (logand val #xFF))
           (lo (if (or (/= (logand hb 1) 0) (> (logand v #xF) 9)) 6 0))
           (hi-p (or (/= (logand b 1) 0) (> v #x99)))
           (hi (if hi-p #x60 0)))
      (values (logand (- v lo hi) #xFF) (if hi-p 1 0))))

  (defun non2c-lower-form (expr)
    "lower a single non-2C IR node EXPR to core's normalised bitvector vocabulary, or NIL if not a non-2C form"
    (when (and (consp expr) (symbolp (car expr)))
      (let ((op (car expr)) (args (cdr expr)))
        (case op
          (oc-neg (when (= (length args) 2) `(wrap ,(first args) (lognot ,(second args)))))
          (oc-sign (when (= (length args) 2) `(bit-at ,(second args) ,(1- (first args)))))
          (oc-neg-zero-p (when (= (length args) 2) `(= (wrap ,(first args) ,(second args)) ,(non2c-mask (first args)))))
          (oc-zero-p (when (= (length args) 2) `(<= (wrap ,(first args) (+ ,(second args) 1)) 1)))
          (oc-to-int (when (= (length args) 2)
                       (let ((w (first args)) (x (second args)))
                         `(+ (sext ,w ,x) (bit-at ,x ,(1- w))))))
          (oc-to-tc (when (= (length args) 2)
                      (let ((w (first args)) (x (second args)))
                        `(wrap ,w (+ ,x (bit-at ,x ,(1- w)))))))
          (tc-to-oc (when (= (length args) 2)
                      (let ((w (first args)) (x (second args)))
                        `(wrap ,w (- ,x (bit-at ,x ,(1- w)))))))
          (oc-add (when (= (length args) 3)
                    (let ((w (first args)) (a (second args)) (b (third args)))
                      `(wrap ,w (+ (wrap ,w (+ ,a ,b)) (carry-out ,w ,a ,b))))))
          (oc-sub (when (= (length args) 3)
                    `(oc-add ,(first args) ,(second args) (oc-neg ,(first args) ,(third args)))))
          (sm-sign (when (= (length args) 2) `(bit-at ,(second args) ,(1- (first args)))))
          (sm-mag (when (= (length args) 2) `(wrap ,(1- (first args)) ,(second args))))
          (sm-abs (when (= (length args) 2) `(wrap ,(1- (first args)) ,(second args))))
          (sm-neg (when (= (length args) 2) `(logxor (wrap ,(first args) ,(second args)) ,(non2c-sign-bit (first args)))))
          (sm-zero-p (when (= (length args) 2) `(= (wrap ,(1- (first args)) ,(second args)) 0)))
          (sm-neg-zero-p (when (= (length args) 2) `(= (wrap ,(first args) ,(second args)) ,(non2c-sign-bit (first args)))))
          (bias-encode (when (= (length args) 3) `(wrap ,(first args) (+ ,(third args) ,(second args)))))
          (bias-decode (when (= (length args) 3) `(- (wrap ,(first args) ,(third args)) ,(second args))))
          (bias-add (when (= (length args) 4) `(wrap ,(first args) (- (+ (wrap ,(first args) ,(third args)) (wrap ,(first args) ,(fourth args))) ,(second args)))))
          (bias-sub (when (= (length args) 4) `(wrap ,(first args) (+ (- (wrap ,(first args) ,(third args)) (wrap ,(first args) ,(fourth args))) ,(second args)))))
          (bias-neg (when (= (length args) 3) `(wrap ,(first args) (- ,(* 2 (second args)) (wrap ,(first args) ,(third args))))))
          (bias-rescale (when (= (length args) 4) `(wrap ,(first args) (+ (wrap ,(first args) ,(fourth args)) ,(- (third args) (second args))))))
          (bias-lt (when (= (length args) 4) `(< (wrap ,(first args) ,(third args)) (wrap ,(first args) ,(fourth args)))))
          (bias-eq (when (= (length args) 4) `(= (wrap ,(first args) ,(third args)) (wrap ,(first args) ,(fourth args)))))
          (t nil)))))

  ;; Declarative algebraic rewrite table for non-2C IR forms (all exact over all 2^W bit patterns)
  (defvar *non2c-identities* nil
    "((name vars pattern replacement when) ...) of exact non-2C algebraic identities")

  (defmacro defnon2c-identity (name vars pattern replacement &key when)
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *non2c-identities*
             (append (remove ',name *non2c-identities* :key #'first)
                     (list (list ',name ',vars ',pattern ',replacement ',when))))
       ',name))

  (defun non2c-width-p (w) (and (integerp w) (>= w 2)))
  (defun non2c-bias-p (w k) (and (integerp w) (>= w 1) (integerp k)))

  ;; Ones'-complement exact identities (valid across all 2^W patterns including +0 and -0)
  (defnon2c-identity oc-neg-neg (w x) (oc-neg w (oc-neg w x)) (wrap w x) :when (non2c-width-p w))
  (defnon2c-identity oc-abs-neg (w x) (oc-abs w (oc-neg w x)) (oc-abs w x) :when (non2c-width-p w))
  (defnon2c-identity oc-abs-abs (w x) (oc-abs w (oc-abs w x)) (oc-abs w x) :when (non2c-width-p w))
  (defnon2c-identity oc-canon-canon (w x) (oc-canon w (oc-canon w x)) (oc-canon w x) :when (non2c-width-p w))
  (defnon2c-identity oc-canon-abs (w x) (oc-canon w (oc-abs w x)) (oc-abs w x) :when (non2c-width-p w))
  (defnon2c-identity oc-add-zero-r (w x) (oc-add w x 0) (wrap w x) :when (non2c-width-p w))
  (defnon2c-identity oc-add-zero-l (w x) (oc-add w 0 x) (wrap w x) :when (non2c-width-p w))
  (defnon2c-identity oc-zero-p-neg (w x) (oc-zero-p w (oc-neg w x)) (oc-zero-p w x) :when (non2c-width-p w))
  (defnon2c-identity oc-zero-p-canon (w x) (oc-zero-p w (oc-canon w x)) (oc-zero-p w x) :when (non2c-width-p w))
  (defnon2c-identity oc-to-tc-canon (w x) (oc-to-tc w (oc-canon w x)) (oc-to-tc w x) :when (non2c-width-p w))
  (defnon2c-identity oc-to-int-canon (w x) (oc-to-int w (oc-canon w x)) (oc-to-int w x) :when (non2c-width-p w))

  ;; Sign-magnitude exact identities (valid across all 2^W patterns including +0 and -0)
  (defnon2c-identity sm-neg-neg (w x) (sm-neg w (sm-neg w x)) (wrap w x) :when (non2c-width-p w))
  (defnon2c-identity sm-abs-neg (w x) (sm-abs w (sm-neg w x)) (sm-abs w x) :when (non2c-width-p w))
  (defnon2c-identity sm-abs-abs (w x) (sm-abs w (sm-abs w x)) (sm-abs w x) :when (non2c-width-p w))
  (defnon2c-identity sm-mag-neg (w x) (sm-mag w (sm-neg w x)) (sm-mag w x) :when (non2c-width-p w))
  (defnon2c-identity sm-mag-abs (w x) (sm-mag w (sm-abs w x)) (sm-mag w x) :when (non2c-width-p w))
  (defnon2c-identity sm-canon-canon (w x) (sm-canon w (sm-canon w x)) (sm-canon w x) :when (non2c-width-p w))
  (defnon2c-identity sm-canon-abs (w x) (sm-canon w (sm-abs w x)) (sm-abs w x) :when (non2c-width-p w))
  (defnon2c-identity sm-zero-p-neg (w x) (sm-zero-p w (sm-neg w x)) (sm-zero-p w x) :when (non2c-width-p w))
  (defnon2c-identity sm-zero-p-canon (w x) (sm-zero-p w (sm-canon w x)) (sm-zero-p w x) :when (non2c-width-p w))
  (defnon2c-identity sm-sub-self (w x) (sm-sub w x x) 0 :when (non2c-width-p w))
  (defnon2c-identity sm-add-neg-r (w x) (sm-add w x (sm-neg w x)) 0 :when (non2c-width-p w))
  (defnon2c-identity sm-add-neg-l (w x) (sm-add w (sm-neg w x) x) 0 :when (non2c-width-p w))
  (defnon2c-identity sm-to-tc-canon (w x) (sm-to-tc w (sm-canon w x)) (sm-to-tc w x) :when (non2c-width-p w))
  (defnon2c-identity sm-to-int-canon (w x) (sm-to-int w (sm-canon w x)) (sm-to-int w x) :when (non2c-width-p w))

  ;; Biased / Excess-K exact identities
  (defnon2c-identity bias-neg-neg (w k x) (bias-neg w k (bias-neg w k x)) (wrap w x) :when (non2c-bias-p w k))
  (defnon2c-identity bias-add-zero-r (w k x) (bias-add w k x k) (wrap w x) :when (non2c-bias-p w k))
  (defnon2c-identity bias-add-zero-l (w k x) (bias-add w k k x) (wrap w x) :when (non2c-bias-p w k))
  (defnon2c-identity bias-sub-zero-r (w k x) (bias-sub w k x k) (wrap w x) :when (non2c-bias-p w k))
  (defnon2c-identity bias-rescale-id (w k x) (bias-rescale w k k x) (wrap w x) :when (non2c-bias-p w k))
  (defnon2c-identity bias-rescale-compose (w k0 k1 k2 x)
    (bias-rescale w k1 k2 (bias-rescale w k0 k1 x)) (bias-rescale w k0 k2 x)
    :when (non2c-bias-p w k1))
  (defnon2c-identity bias-encode-decode (w k u)
    (bias-encode w k (bias-decode w k u)) (wrap w u) :when (non2c-bias-p w k))
  (defnon2c-identity bias-lt-unsigned (w k a b)
    (bias-lt w k a b) (< (wrap w a) (wrap w b)) :when (non2c-bias-p w k))
  (defnon2c-identity bias-eq-unsigned (w k a b)
    (bias-eq w k a b) (= (wrap w a) (wrap w b)) :when (non2c-bias-p w k))

  (defvar *non2c-hook-heads*
    '(oc-neg oc-abs oc-canon oc-add oc-sub oc-zero-p oc-to-tc oc-to-int
      sm-neg sm-abs sm-mag sm-canon sm-add sm-sub sm-zero-p sm-to-tc sm-to-int
      bias-neg bias-add bias-sub bias-rescale bias-encode bias-lt bias-eq))

  (defun non2c-lower-op (op args &key context)
    "representation-parametric lowering of generic arithmetic operation OP (:add :sub :neg :abs
     :mul :zero-p :eq :lt :to-tc :from-tc) driven strictly by contextual facts CONTEXT
     (:num-repr, :width, :bias, :neg-zero-canon)."
    (let* ((ctx (alg-ctx-coerce context))
           (repr (if ctx (alg-ctx-num-repr ctx) :twos-complement))
           (w (and ctx (alg-ctx-width ctx)))
           (k (and ctx (alg-ctx-bias ctx)))
           (canon (and ctx (alg-ctx-neg-zero-canon ctx))))
      (unless (and (integerp w) (>= w 2))
        (error "non2c-lower-op: context requires integer :width >= 2, got ~S" w))
      (ecase repr
        (:twos-complement
         (ecase op
           (:add `(wrap ,w (+ ,(first args) ,(second args))))
           (:sub `(wrap ,w (- ,(first args) ,(second args))))
           (:neg `(wrap ,w (- ,(first args))))
           (:abs `(let ((v (sext ,w ,(first args)))) (wrap ,w (if (< v 0) (- v) v))))
           (:mul `(wrap ,w (* ,(first args) ,(second args))))
           (:zero-p `(= (wrap ,w ,(first args)) 0))
           (:eq `(= (wrap ,w ,(first args)) (wrap ,w ,(second args))))
           (:lt `(< (sext ,w ,(first args)) (sext ,w ,(second args))))
           (:to-tc `(wrap ,w ,(first args)))
           (:from-tc `(wrap ,w ,(first args)))))
        (:ones-complement
         (ecase op
           (:add (if canon `(oc-add-canon ,w ,(first args) ,(second args))
                     `(oc-add ,w ,(first args) ,(second args))))
           (:sub (if canon `(oc-canon ,w (oc-sub ,w ,(first args) ,(second args)))
                     `(oc-sub ,w ,(first args) ,(second args))))
           (:neg `(oc-neg ,w ,(first args)))
           (:abs `(oc-abs ,w ,(first args)))
           (:mul `(oc-mul ,w ,(first args) ,(second args)))
           (:zero-p `(oc-zero-p ,w ,(first args)))
           (:eq `(oc-eq ,w ,(first args) ,(second args)))
           (:lt `(oc-lt ,w ,(first args) ,(second args)))
           (:to-tc `(oc-to-tc ,w ,(first args)))
           (:from-tc `(tc-to-oc ,w ,(first args)))))
        (:sign-magnitude
         (ecase op
           (:add `(sm-add ,w ,(first args) ,(second args)))
           (:sub `(sm-sub ,w ,(first args) ,(second args)))
           (:neg `(sm-neg ,w ,(first args)))
           (:abs `(sm-abs ,w ,(first args)))
           (:mul `(sm-mul ,w ,(first args) ,(second args)))
           (:zero-p `(sm-zero-p ,w ,(first args)))
           (:eq `(sm-eq ,w ,(first args) ,(second args)))
           (:lt `(sm-lt ,w ,(first args) ,(second args)))
           (:to-tc `(sm-to-tc ,w ,(first args)))
           (:from-tc `(tc-to-sm ,w ,(first args)))))
        (:biased
         (unless (integerp k)
           (error "non2c-lower-op: :biased context requires integer :bias, got ~S" k))
         (ecase op
           (:add `(bias-add ,w ,k ,(first args) ,(second args)))
           (:sub `(bias-sub ,w ,k ,(first args) ,(second args)))
           (:neg `(bias-neg ,w ,k ,(first args)))
           (:zero-p `(= (wrap ,w ,(first args)) ,(logand k (non2c-mask w))))
           (:eq `(bias-eq ,w ,k ,(first args) ,(second args)))
           (:lt `(bias-lt ,w ,k ,(first args) ,(second args)))
           (:to-tc `(bias-to-tc ,w ,k ,(first args)))
           (:from-tc `(tc-to-bias ,w ,k ,(first args)))))
        (:bcd-packed
         (let ((n (floor w 4)))
           (ecase op
             (:add `(bcd-packed-add-val ,n ,(first args) ,(second args) ,(or (third args) 0)))
             (:sub `(bcd-packed-sub-val ,n ,(first args) ,(second args) ,(or (third args) 0)))
             (:zero-p `(= (wrap ,(* 4 n) ,(first args)) 0))
             (:eq `(= (wrap ,(* 4 n) ,(first args)) (wrap ,(* 4 n) ,(second args))))
             (:to-tc `(bcd-packed-to-bin ,n ,(first args)))))))))

  (defun non2c-try-rewrite-impl (expr &key (lower nil) context)
    "O(1)/bounded-cost exact non-2C algebraic rewrite hook; accepts optional ALG-CONTEXT CONTEXT.
     When CONTEXT sets :neg-zero-canon T, canonicalised -0 simplifications apply automatically.
     When LOWER is true, also lowers non-2C operations to core's normalised bitvector vocabulary."
    (when (and (consp expr) (symbolp (car expr)))
      (let* ((op (car expr))
             (ctx (alg-ctx-coerce context))
             (nz-canon (and ctx (alg-ctx-neg-zero-canon ctx))))
        ;; Contextual canonicalisation: when machine canonicalises -0, (oc-canon w x) -> (wrap w x)
        (when (and nz-canon (eq op 'oc-canon) (= (length expr) 3) (non2c-width-p (second expr)))
          (return-from non2c-try-rewrite-impl `(wrap ,(second expr) ,(third expr))))
        ;; Parametric rules whose replacement computes a constant from W or K
        (cond
          ;; (oc-sub w x x) -> 0 when neg-zero-canon, else 2^w - 1 (-0)
          ((and (eq op 'oc-sub) (= (length expr) 4)
                (non2c-width-p (second expr)) (equal (third expr) (fourth expr)))
           (return-from non2c-try-rewrite-impl (if nz-canon 0 (non2c-mask (second expr)))))
          ;; (oc-add w x (oc-neg w x)) or (oc-add w (oc-neg w x) x) -> 0 when neg-zero-canon, else -0
          ((and (eq op 'oc-add) (= (length expr) 4) (non2c-width-p (second expr)))
           (let ((w (second expr)) (a (third expr)) (b (fourth expr)))
             (when (or (and (consp b) (eq (car b) 'oc-neg) (= (length b) 3)
                            (eql (second b) w) (equal (third b) a))
                       (and (consp a) (eq (car a) 'oc-neg) (= (length a) 3)
                            (eql (second a) w) (equal (third a) b)))
               (return-from non2c-try-rewrite-impl (if nz-canon 0 (non2c-mask w))))))
          ;; (oc-sub w x (2^w - 1)) -> (wrap w x)  (subtracting -0 adds +0)
          ((and (eq op 'oc-sub) (= (length expr) 4) (non2c-width-p (second expr))
                (eql (fourth expr) (non2c-mask (second expr))))
           (return-from non2c-try-rewrite-impl `(wrap ,(second expr) ,(third expr))))
          ;; (bias-sub w k x x) -> k mod 2^w (biased zero)
          ((and (eq op 'bias-sub) (= (length expr) 5)
                (non2c-bias-p (second expr) (third expr))
                (equal (fourth expr) (fifth expr)))
           (return-from non2c-try-rewrite-impl (logand (third expr) (non2c-mask (second expr))))))
        ;; Table-driven declarative identities
        (loop for r in *non2c-identities* do
          (destructuring-bind (name vars pat repl when-fn) r
            (declare (ignore name))
            (when (eq (car pat) op)
              (let ((b (if (listp (cdr (last expr))) (identity-match pat expr vars nil) :fail)))
                (when (and (not (eq b :fail))
                           (or (null when-fn)
                               (apply (car when-fn)
                                      (mapcar (lambda (v) (cdr (assoc v b))) (cdr when-fn)))))
                  (return-from non2c-try-rewrite-impl (sublis b repl)))))))
        ;; Optional lowering to core normalised bitvector ops
        (when lower
          (non2c-lower-form expr)))))

  (defun non2c-identity-hook (expr)
    "exact, strictly simplifying non-2C hook registered with CORE:IDENTITY-REWRITE"
    (non2c-try-rewrite-impl expr :lower nil))

  ;; Wire live into src/core/rules.lisp
  (setq *non2c-rewrite-fn* #'non2c-try-rewrite-impl)
  (register-identity-rewrite-hook :non2c *non2c-hook-heads* #'non2c-identity-hook)

) ; end eval-when
