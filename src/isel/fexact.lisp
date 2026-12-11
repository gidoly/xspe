;;;; fexact.lisp - float identities that hold where IEEE 754 says a rounding cannot happen.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/meta.md, "Floats: derivation": a float rule is proved by identity
;;;; of operations or as an exact case, with the IEEE argument written down
;;;; with it; IEEE operations are not bit-blasted at build time (ucas's
;;;; fpsat gives up on the binary64 product below, 44652 AIG nodes past its
;;;; budget). Two such rules, for a guest whose single-precision values are
;;;; computed in binary64 (the SPU: src/isa/spu/float.lisp, a single
;;;; widened exactly, the operation rounded toward zero, then truncated):
;;;;
;;;;  - FEXACT-PRODUCT: (fmul :f64 RM a b) is (fmul :f64 :rne a b) in every
;;;;    mode when the product is exact: each operand's significand has at
;;;;    most 53 - k bits where the other's has k (trailing zero fraction
;;;;    bits, DOUBLE-FACTS), and its exponents keep the product between the
;;;;    smallest normal and the largest finite value. Then the exact product
;;;;    is a binary64 number, which every rounding mode returns.
;;;;  - FEXACT-SUM: (fadd :f64 RM a b), RM :rtz, :rup or :rdn, is the sum s
;;;;    rounded to nearest even moved one unit toward the exact sum when
;;;;    TwoSum's error e (Knuth; Moller) says it lies that way: rtz when e
;;;;    has the sign opposite to s, rup when e > 0, rdn when e < 0 (P2's
;;;;    fdir rule, ctilrt.h). TwoSum's e is the exact a + b - s when no
;;;;    operation overflows, so the operands' exponents must keep |a| + |b|
;;;;    under the largest finite value; an exact zero sum keeps s (rdn's -0
;;;;    of x + -x aside: that rule leaves rdn out); a sum of binary64 values
;;;;    is a multiple of the smallest subnormal, so s is 0 only when the
;;;;    exact sum is.
;;;;
;;;; Each is offered as another spelling (FEXACT-ALTERNATIVES) only where
;;;; DOUBLE-FACTS shows its condition; tests/isel/fexact.lisp checks both
;;;; on sampled operands in every mode against the reference, and that the
;;;; conditions are needed.
;;;;
;;;; A rule of another kind spells not an operation but what reads it
;;;; (FEXACT-SINGLE-READ):
;;;;
;;;;  - a reader of single precision reads a quotient of two 24-bit values
;;;;    rounded toward zero as it reads the one rounded to nearest even. The
;;;;    two quotients differ as doubles (half of them, in the last bit); the
;;;;    readers of the SPU's narrowing cannot tell: a bit field from bit 29
;;;;    up, the sign, a zero test, an order against a 24-bit value. Let a
;;;;    and b have significands A and B, integers in [2^23, 2^24), and q =
;;;;    a/b fall in [1, 2) after scaling (in [1/2, 1) likewise, one bit
;;;;    finer). A 24-bit value there is m/2^23, and
;;;;        |q - m/2^23| = |A' - m B| / (2^23 B),  A' = A 2^23 or A 2^24,
;;;;    an integer over less than 2^47: 0, or more than 2^-47. A rounding to
;;;;    53 bits moves q by less than 2^-52. So when q is no 24-bit value,
;;;;    both roundings stay strictly between the same two neighbouring
;;;;    24-bit values, on the same side of every 24-bit value, and when it
;;;;    is one, both are q. Their bits from 29 up are then equal, and so is
;;;;    every order against a 24-bit value. The operands' exponents must
;;;;    keep the quotient normal (the 53 bits above) and finite (toward
;;;;    zero an overflow is the largest finite value, to nearest an
;;;;    infinity); a zero operand gives a zero, an infinity or the NaN, the
;;;;    same in every mode. (The same count holds for a value of up to 30
;;;;    bits, so the bits agree from 23 up and bit 22 is the first that can
;;;;    differ: tests/isel/fexact.lisp has the pair of singles where it
;;;;    does. The rule asks for no more than a single holds.)

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(double-facts fexact-product fexact-sum fexact-alternatives fexact-single-read fdir-sum32))

  ;; ---- one reading of a form, for every fact ------------------------------------------
  ;; The cover reads a guest's lane as one tree; the prover meets the same lane
  ;; with its LETs (a narrowing's double, VMAP's lane variable), and a sign is
  ;; cleared or flipped in several spellings. A fact that read only some of
  ;; them would spell the guest otherwise than its plan was made, and the
  ;; prover would refute a plan that is right. So every fact below looks at a
  ;; form through WITH-FEXACT-FORM, never at the form as it was written.

  (defvar *fexact-bindings* nil
    "((variable form . scope) ...): each LET variable the prover is under, the
     form it names and the bindings that form was written under (SCOPE: a
     variable in the form is the outer one of that name, never the one being
     bound), for facts of a value a LET names")

  (defun fexact-name-p (x)
    "is X a LET variable the prover is under?"
    (and x (symbolp x) (assoc x *fexact-bindings*) t))

  (defun fexact-form (x &optional (scope *fexact-bindings*))
    "-> the form X stands for and the bindings it was written under: a LET's
     variable is the form it names, that one's too when it is a variable
     again; anything else is itself"
    (let ((b (and x (symbolp x) (assoc x scope))))
      (if b (fexact-form (cadr b) (cddr b)) (values x scope))))

  (defun fexact-sign (x)
    "-> :abs and d when the binary64 pattern X is d with its sign cleared,
     however spelled ((fabs :f64 d), (wrap 63 d), (logand d 2^63-1) either way
     round); :neg and d for its sign flipped ((fneg :f64 d), (logxor d 2^63));
     nil for anything else"
    (when (consp x)
      (let ((n (length x)) (m (1- (ash 1 63))) (top (ash 1 63)))
        (cond ((and (eq (car x) 'fabs) (eq (second x) :f64) (= n 3)) (values :abs (third x)))
              ((and (eq (car x) 'fneg) (eq (second x) :f64) (= n 3)) (values :neg (third x)))
              ((and (eq (car x) 'wrap) (eql (second x) 63) (= n 3)) (values :abs (third x)))
              ((and (eq (car x) 'logand) (= n 3) (eql (third x) m)) (values :abs (second x)))
              ((and (eq (car x) 'logand) (= n 3) (eql (second x) m)) (values :abs (third x)))
              ((and (eq (car x) 'logxor) (= n 3) (eql (third x) top)) (values :neg (second x)))
              ((and (eq (car x) 'logxor) (= n 3) (eql (second x) top)) (values :neg (third x)))
              (t nil)))))

  (defmacro with-fexact-form ((x &optional sign operand) &body body)
    "BODY with X the form it stands for (FEXACT-FORM) under that form's
     bindings, and, when named, SIGN and OPERAND as FEXACT-SIGN reads it"
    (let ((scope (gensym "SCOPE")))
      `(multiple-value-bind (,x ,scope) (fexact-form ,x)
         (let ((*fexact-bindings* ,scope))
           ,@(if sign
                 `((multiple-value-bind (,sign ,operand) (fexact-sign ,x) ,@body))
                 body)))))

  (defun fexact-constant (x)
    "the integer X stands for (a number, a constant's name, or a LET's
     variable that names one), or nil"
    (with-fexact-form (x)
      (cond ((integerp x) x)
            ((and x (symbolp x) (not (eq x t)) (not (keywordp x)) (constantp x) (integerp (symbol-value x)))
             (symbol-value x))
            (t nil))))

  (defun low-zero-bits (x)
    "how many low bits of the integer X are known to be 0"
    (with-fexact-form (x)
      (cond ((integerp x) (if (= x 0) 64 (loop for k from 0 until (logbitp k x) finally (return k))))
            ((atom x) 0)
            ((and (eq (car x) 'ash) (integerp (third x)) (> (third x) 0))
             (+ (third x) (low-zero-bits (second x))))
            ((member (car x) '(logior logxor)) (reduce #'min (mapcar #'low-zero-bits (cdr x))))
            ((eq (car x) 'logand) (reduce #'max (mapcar #'low-zero-bits (cdr x))))
            ((and (eq (car x) 'if) (= (length x) 4)) (min (low-zero-bits (third x)) (low-zero-bits (fourth x))))
            (t 0))))

  (defun fexact-lane-width (x)
    "w for (lane w ...), a lane of a register: a value of w bits"
    (and (consp x) (member (car x) '(lane lane-le lane-be)) (integerp (second x)) (second x)))

  (defvar *fexact-inline-room* 0 "the lists FEXACT-INLINE may still copy")

  (defun fexact-inline (x)
    "-> X with each LET's variable in it replaced by the form it names (that
     form's variables too, each under its own bindings), and t: the tree the
     cover reads, for the readers of other files that know no names
     (UWIDTH, CONST-RANGE; a field of a variable's name is another thing).
     A LET inside X stays as it is. nil and nil when the tree would pass
     4096 lists (a host's nested operands): its facts are then unknown"
    (if (null *fexact-bindings*)
        (values x t)
        (let* ((*fexact-inline-room* 4096)
               (r (catch 'fexact-inline (list (fexact-inline-1 x)))))
          (if (consp r) (values (car r) t) (values nil nil)))))

  (defun fexact-inline-1 (x)
    (cond ((fexact-name-p x) (with-fexact-form (x) (fexact-inline-1 x)))
          ((atom x) x)
          ((member (car x) '(quote let let* lambda)) x)
          (t (when (< (decf *fexact-inline-room*) 0) (throw 'fexact-inline nil))
             (mapcar #'fexact-inline-1 x))))

  (defun fexact-lane-width (x)
    "w for (lane w ...), a lane of a register: a value of w bits"
    (and (consp x) (member (car x) '(lane lane-le lane-be)) (integerp (second x)) (second x)))

  (defun fexact-int-width (v)
    "the bits of the integer V, not negative: its UWIDTH, each LET's variable
     in it read as the form it names (the prover's lanes: VMAP's (lane w
     ...) is w bits)"
    (if (null *fexact-bindings*)
        (or (uwidth v) (fexact-lane-width v))
        (multiple-value-bind (e ok) (fexact-inline v)
          (and ok
               (let* ((outer *uwidth-leaf*)
                      (*uwidth-leaf* (lambda (y) (or (fexact-lane-width y) (and outer (funcall outer y))))))
                 (uwidth e))))))

  (defun fexact-range (x)
    "CONST-RANGE of X, each LET's variable in it read as the form it names"
    (multiple-value-bind (e ok) (fexact-inline x)
      (if ok (const-range e) nil)))

  (defvar *double-facts-memo* (make-hash-table :test 'eq)
    "an EQ table: an expression -> its DOUBLE-FACTS, while no LET binding is
     in effect (a cover asks for the same subexpressions again and again)")

  (defun double-facts (x)
    "-> the trailing zero fraction bits and the lowest and highest biased
     exponent of the binary64 bit pattern X where it is not a zero (both nil
     when it is always one), when X is built of a sign, an exponent and a
     fraction (or a choice of such); nil when not known"
    (if (and (consp x) (null *fexact-bindings*))
        (values-list (multiple-value-bind (hit found) (gethash x *double-facts-memo*)
                       (if found hit (setf (gethash x *double-facts-memo*) (multiple-value-list (double-facts-1 x))))))
        (double-facts-1 x)))

  (defun double-facts-1 (x)
    (with-fexact-form (x sign operand)
      (double-facts-2 x sign operand)))

  (defun double-facts-2 (x sign operand)
    (cond ((integerp x)
           (if (= (ldb (byte 63 0) x) 0)
               (values 52 nil nil)
               (values (min 52 (low-zero-bits x)) (ldb (byte 11 52) x) (ldb (byte 11 52) x))))
          ;; a value no NaN with its infinities replaced by a finite constant: finite
          ((and (consp x) (eq (car x) 'if) (= (length x) 4) (consp (second x)) (eq (car (second x)) '=)
                (equal (third (second x)) #x7FF0000000000000)
                (consp (second (second x))) (eq (car (second (second x))) 'logand)
                (eql (third (second (second x))) (1- (ash 1 63)))
                (equal (second (second (second x))) (fourth x))
                (integerp (third x)) (< (ldb (byte 11 52) (third x)) 2047)
                (fnonnan-p (fourth x)))
           (values 0 0 2046))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4))
           (multiple-value-bind (za la ha) (double-facts (third x))
             (multiple-value-bind (zb lb hb) (double-facts (fourth x))
               (and za zb (values (min za zb)
                                  (if (and la lb) (min la lb) (or la lb))
                                  (if (and ha hb) (max ha hb) (or ha hb)))))))
          ((and (consp x) (eq (car x) 'logior))
           ;; disjoint terms: the sign at 63, the exponent at 52, the fraction below
           (let ((z 52) (lo 0) (hi 0))
             (dolist (term (cdr x) (values z lo hi))
               (let ((k (low-zero-bits term)))
                 (multiple-value-bind (l h) (fexact-range term)
                   (cond ((>= k 63) nil)                                ; the sign
                         ((and (= k 52) (consp term) (eq (car term) 'ash) (eql (third term) 52))
                          (multiple-value-bind (el eh) (fexact-range (second term))
                            (unless (and el (>= el 0) (< eh 2048)) (return nil))
                            (setq lo el hi eh)))
                         ;; a constant exponent (and sign)
                         ((and (integerp term) (>= k 52)) (setq lo (ldb (byte 11 52) term) hi lo))
                         ;; a fraction: below 2^52, by its range or its width (a LET's
                         ;; variable by the width of what it names)
                         ((or (and l (>= l 0) (< h (ash 1 52)))
                              (let ((u (fexact-int-width term))) (and u (<= u 52))))
                          (setq z (min z k)))
                         (t (return nil))))))))
          ;; an exponent alone
          ((and (consp x) (eq (car x) 'ash) (eql (third x) 52)) (double-facts-1 (list 'logior x)))
          ;; the sign cleared or flipped, however spelled: the same magnitude
          (sign (double-facts operand))
          ((and (consp x) (eq (car x) 'ash) (eql (third x) 63)) (values 52 nil nil))
          ;; an exact product (FEXACT-PRODUCT): significands of 53-za and 53-zb
          ;; bits make one of at most 106-za-zb, so za+zb-53 trailing zeros; the
          ;; biased exponent is ea+eb-1023, or one more when the product carries
          ((and (consp x) (eq (car x) 'fmul) (eq (second x) :f64) (fexact-product (fourth x) (fifth x)))
           (multiple-value-bind (za la ha) (double-facts (fourth x))
             (multiple-value-bind (zb lb hb) (double-facts (fifth x))
               (values (max 0 (- (+ za zb) 53)) (and la lb (+ la lb -1023)) (and ha hb (+ ha hb -1022))))))
          ;; a rounded product: below 2^(ea+eb-2044), so a biased exponent of at
          ;; most ea+eb-1022, one more when it rounds up to that power of two
          ((and (consp x) (eq (car x) 'fmul) (eq (second x) :f64) (= (length x) 5))
           (multiple-value-bind (za la ha) (double-facts (fourth x))
             (declare (ignore za))
             (multiple-value-bind (zb lb hb) (double-facts (fifth x))
               (declare (ignore zb))
               (cond ((or (and (null ha) (null la)) (and (null hb) (null lb)))
                      (and (double-facts (fourth x)) (double-facts (fifth x)) (values 52 nil nil)))
                     ((and ha hb) (values 0 (and la lb (max 0 (+ la lb -1023))) (+ ha hb -1021)))
                     (t nil)))))
          ;; an integer converted: exact below 2^53, a biased exponent from 1023 for a
          ;; magnitude of 1 to 1022 + its width
          ((and (consp x) (eq (car x) 'int-to-f) (eq (second x) :f64) (= (length x) 4))
           (let* ((v (fourth x))
                  (w (cond ((and (consp v) (eq (car v) 'sext) (integerp (second v))) (second v))
                           (t (fexact-int-width v)))))
             (and w (<= w 53) (values 0 1023 (+ 1022 w)))))
          ;; a sum or a difference: below twice the larger magnitude, so at
          ;; most one exponent more (the largest such sum is representable,
          ;; no rounding passes it); it may cancel to anything smaller
          ((and (consp x) (member (car x) '(fadd fsub)) (eq (second x) :f64) (= (length x) 5))
           (multiple-value-bind (za la ha) (double-facts (fourth x))
             (declare (ignore la))
             (multiple-value-bind (zb lb hb) (double-facts (fifth x))
               (declare (ignore lb))
               (and za zb (if (or ha hb) (values 0 0 (1+ (max (or ha 0) (or hb 0)))) (values 52 nil nil))))))
          ;; a fused multiply-add of an exact product: that product's sum
          ((and (consp x) (eq (car x) 'ffma) (eq (second x) :f64) (= (length x) 6)
                (fexact-product (fourth x) (fifth x)))
           (double-facts `(fadd :f64 ,(third x) (fmul :f64 :rne ,(fourth x) ,(fifth x)) ,(sixth x))))
          ;; the root of a value not negative: about half its unbiased exponent
          ((and (consp x) (eq (car x) 'fsqrt) (eq (second x) :f64) (= (length x) 4))
           (multiple-value-bind (z lo hi) (double-facts (fourth x))
             (declare (ignore z))
             (cond ((and (null lo) (null hi) (double-facts (fourth x))) (values 52 nil nil))
                   ((and lo hi) (values 0 (max 0 (+ 1022 (floor (- lo 1023) 2))) (+ 1024 (ceiling (- hi 1023) 2))))
                   (t nil))))
          (t nil)))

  (defparameter *f64-min-normal-exp* 1 "the lowest biased exponent of a normal binary64")
  (defparameter *f64-max-exp* 2046 "the highest biased exponent of a finite binary64")

  (defun fexact-product (a b)
    "is (fmul :f64 RM A B) exact, so the same in every mode (the header)?"
    (multiple-value-bind (za la ha) (double-facts a)
      (multiple-value-bind (zb lb hb) (double-facts b)
        (and za zb
             ;; the significands: 53 - za and 53 - zb bits, their product at most 53
             (<= (+ (- 53 za) (- 53 zb)) 53)
             ;; an operand always zero gives an exact zero; otherwise the
             ;; product's exponent (la + lb - 1023, one more for a carry) stays normal
             (or (null la) (null lb)
                 (and (>= (+ la lb -1023) *f64-min-normal-exp*)
                      (<= (+ ha hb -1023 1) *f64-max-exp*)))))))

  (defun fexact-sum (a b)
    "is (fadd :f64 RM A B) TwoSum's step of the nearest-even sum (the header):
     both operands far enough from the largest finite value that no step of
     TwoSum overflows"
    (multiple-value-bind (za la ha) (double-facts a)
      (declare (ignore za la))
      (multiple-value-bind (zb lb hb) (double-facts b)
        (declare (ignore zb lb))
        (and (or ha hb) (< (max (or ha 0) (or hb 0)) (- *f64-max-exp* 2))))))

  (defun fexact-twosum (a b)
    "TwoSum (s, e) of A and B in :f64, where s + e = a + b exactly under
     fexact-sum, in the core vocabulary"
    (let* ((s `(fadd :f64 :rne ,a ,b))
           (bb `(fsub :f64 :rne ,s ,a))
           (e `(fadd :f64 :rne (fsub :f64 :rne ,a (fsub :f64 :rne ,s ,bb)) (fsub :f64 :rne ,b ,bb))))
      (values s e)))

  (defun fexact-step-sum (a b rm)
    "the sum of A and B in mode RM (:rtz :rup) from the nearest-even sum and
     TwoSum's error, in the core vocabulary"
    (multiple-value-bind (s e) (fexact-twosum a b)
      (let ((toward (ecase rm
                      ;; the exact sum below s in magnitude: e's sign opposite to s's
                      (:rtz `(and (not (fzero-p :f64 ,e)) (/= (fsign :f64 ,e) (fsign :f64 ,s))))
                      ;; above s: e > 0
                      (:rup `(and (not (fzero-p :f64 ,e)) (= (fsign :f64 ,e) 0))))))
        ;; one unit toward the exact sum: the bit pattern one less in
        ;; magnitude (rtz), one more toward +inf (rup: +1 on a positive s,
        ;; -1 on a negative one)
        (ecase rm
          (:rtz `(if ,toward (wrap 64 (- ,s 1)) ,s))
          (:rup `(if ,toward (if (= (fsign :f64 ,s) 0) (wrap 64 (+ ,s 1)) (wrap 64 (- ,s 1))) ,s))))))

;; ---- a sum of singles in a directed rounding, for every operand -------------------
  ;; (step 9's G8: SM53's FADD .RM, .RP, .RZ on SPIR-V, whose arithmetic rounds
  ;; to nearest even only; Q3 says no module-wide RTZ). The same rule as
  ;; ctilrt.h's fdir_add, with its two refusals made exact cases, so it has no
  ;; condition to read off the expression. Let s = RN(a + b):
  ;;  - s a NaN: the sum is that NaN in every mode (the NaN rules read no mode);
  ;;  - s an infinity and a or b one: the exact sum is that infinity;
  ;;  - s an infinity of finite a and b: the sum overflowed. Toward zero it is
  ;;    the largest finite value of s's sign, the infinity's pattern less 1;
  ;;    upward +inf for a positive s, -max for a negative one; downward the
  ;;    other way (IEEE 754-2019 7.4);
  ;;  - else s is finite, and Fast2Sum (Dekker) with the operand of the larger
  ;;    magnitude first, z = RN(s - big), e = RN(small - z), gives the exact
  ;;    error e = a + b - s: with |big| >= |small| and no overflow in s, z is
  ;;    exact by Sterbenz's lemma and e is a float (the error of a rounded sum
  ;;    is one, also among the subnormals: every sum of singles is a multiple
  ;;    of 2^-149). Neither step overflows: |z| <= |small| + ulp, |e| <= ulp(s).
  ;;    The exact sum lies on e's side of s, within one unit, so the mode's
  ;;    result is s or its neighbour on that side, the pattern one more or one
  ;;    less in magnitude (an s of the largest magnitude steps to the
  ;;    infinity). e = 0 when s is the exact sum; s = 0 only when the exact sum
  ;;    is 0, since a nonzero multiple of 2^-149 does not round to 0;
  ;;  - an exact zero sum is +0 unless both operands are -0, but -0 downward
  ;;    unless both are +0 (IEEE 754-2019 6.3): the sign bit of a OR b.
  ;; The bit operations read the patterns as SPIR-V's uints (spv.lisp's
  ;; bitcasts); the magnitudes compare as integers. tests/isel/fexact.lisp
  ;; checks the rule against FADD in each mode on sampled singles and their
  ;; edges, and that each case is needed.

  (defun fdir-sum32 (a b rm)
    "(fadd :f32 RM A B), RM :rtz, :rup or :rdn, from the nearest-even sum and
     Fast2Sum's error (the rule above), in the core vocabulary"
    (let* ((s `(fadd :f32 :rne ,a ,b))
           (ge `(>= (logand ,a #x7FFFFFFF) (logand ,b #x7FFFFFFF)))
           ;; the choice on the order as a select on its bit (OpSelect's shape, EXPLICIT-CONDITIONS)
           (big `(if (= (b2i ,ge) 1) ,a ,b)) (small `(if (= (b2i ,ge) 1) ,b ,a))
           (e `(fsub :f32 :rne ,small (fsub :f32 :rne ,s ,big)))
           (e-zero `(= (logand ,e #x7FFFFFFF) 0))
           (s-neg `(= (bit-at ,s 31) 1))
           (e-neg `(= (bit-at ,e 31) 1))
           (less `(wrap 32 (- ,s 1))) (more `(wrap 32 (+ ,s 1)))
           (overflow (ecase rm
                       (:rtz less)
                       (:rup `(if ,s-neg ,less ,s))
                       (:rdn `(if ,s-neg ,s ,less))))
           (finite (ecase rm
                     ;; one less in magnitude where e's sign is not s's
                     (:rtz `(if ,e-zero ,s (if (= (bit-at ,s 31) (bit-at ,e 31)) ,s ,less)))
                     ;; toward +inf where e > 0
                     (:rup `(if ,e-zero ,s (if ,e-neg ,s (if ,s-neg ,less ,more))))
                     ;; toward -inf where e < 0; an exact zero by the operands' signs
                     (:rdn `(if (= (logand ,s #x7FFFFFFF) 0)
                                (logand (logior ,a ,b) #x80000000)
                                (if ,e-zero ,s (if ,e-neg (if ,s-neg ,more ,less) ,s)))))))
      `(if (fnan-p :f32 ,s) ,s
           (if (finf-p :f32 ,s)
               (if (finf-p :f32 ,a) ,s (if (finf-p :f32 ,b) ,s ,overflow))
               ,finite))))

  (defun fnonneg-finite-p (x)
    "is the binary64 pattern X known not negative and finite: the sign
     cleared (FEXACT-SIGN) of a d DOUBLE-FACTS shows finite, or a constant"
    (with-fexact-form (x sign operand)
      (cond ((fexact-constant x) (let ((k (fexact-constant x))) (and (<= 0 k) (< k (ash 1 63)) (< (ldb (byte 11 52) k) 2047))))
            ;; a choice of two such (simp moves a sign's clearing into the branches)
            ((and (consp x) (eq (car x) 'if) (= (length x) 4))
             (and (fnonneg-finite-p (third x)) (fnonneg-finite-p (fourth x))))
            ((eq sign :abs) (fexact-finite-p operand))
            (t nil))))

  (defun fnonnan-p (x)
    "is the binary64 pattern X known not a NaN: finite by DOUBLE-FACTS, not
     negative and finite, or a constant that is no NaN"
    (with-fexact-form (x sign operand)
      (cond ((fexact-constant x)
             (let ((k (fexact-constant x))) (not (and (= (ldb (byte 11 52) k) 2047) (/= (ldb (byte 52 0) k) 0)))))
            ((fnonneg-finite-p x) t)
            ;; the sign cleared or flipped: a NaN only if it was one
            (sign (fnonnan-p operand))
            ;; a quotient of a finite nonzero constant: an infinity at worst (x/0), never 0/0 or inf/inf
            ((and (consp x) (eq (car x) 'fdiv) (eq (second x) :f64) (= (length x) 5)
                  (let ((a (fexact-constant (fourth x))))
                    (and a (/= (ldb (byte 63 0) a) 0) (< (ldb (byte 11 52) a) 2047))))
             (fexact-finite-p (fifth x)))
            ;; the root of a value not negative
            ((and (consp x) (eq (car x) 'fsqrt) (eq (second x) :f64) (= (length x) 4)) (fnonneg-finite-p (fourth x)))
            (t (fexact-finite-p x)))))

  (defun fexact-finite-p (x)
    "is the binary64 pattern X known finite (DOUBLE-FACTS)?"
    (multiple-value-bind (z lo hi) (double-facts x) (declare (ignore lo)) (and z (or (null hi) (< hi 2047)))))

  (defun fkey (x)
    "the order key of the binary64 pattern X, no NaN: its magnitude, negated
     when the sign is set, as a 64-bit two's complement lane (-0 and +0 are
     one key, and the keys are ordered as the values)"
    `(sext 64 (wrap 64 (if (logbitp 63 ,x) (- 0 (logand ,x ,(1- (ash 1 63)))) (logand ,x ,(1- (ash 1 63)))))))

  (defun fnot-nan-tests (a b)
    "the tests that the binary64 patterns A and B are no NaNs, none for one known so (FNONNAN-P)"
    (loop for x in (list a b)
          unless (fnonnan-p x) collect `(not (> (logand ,x ,(1- (ash 1 63))) #x7FF0000000000000))))

  (defun fbits-alternatives (expr)
    "the sign-bit spellings of float predicates on binary64 patterns
     (docs/meta.md's exact cases: sign-bit operations): a negation flips bit
     63 and an absolute value clears it, the sign is bit 63, a zero has no
     other bit set, and two patterns that are no NaN compare as their order
     keys (FKEY), or as the integers they are when neither is negative"
    (when (consp expr)
      (case (car expr)
        ;; the sign operations: the sign bit flipped, cleared (exact, NaNs included)
        (fneg (and (eq (second expr) :f64) (list `(logxor ,(third expr) ,(ash 1 63)))))
        (fabs (and (eq (second expr) :f64) (list `(logand ,(third expr) ,(1- (ash 1 63))))))
        (fsign (and (eq (second expr) :f64) (list `(ash ,(third expr) -63))))
        (fzero-p (and (eq (second expr) :f64) (list `(= (logand ,(third expr) ,(1- (ash 1 63))) 0))))
        (finf-p (and (eq (second expr) :f64) (list `(= (logand ,(third expr) ,(1- (ash 1 63))) #x7FF0000000000000))))
        ;; a denormal: the exponent 0 and a fraction
        (fsubnormal-p (and (eq (second expr) :f64)
                           (list `(and (= (logand ,(third expr) #x7FF0000000000000) 0)
                                       (/= (logand ,(third expr) ,(1- (ash 1 52))) 0)))))
        ;; a NaN: the exponent all ones and a fraction; a signaling one with the quiet bit (51) clear; a
        ;; NaN quieted: that bit set
        (fnan-p (and (eq (second expr) :f64) (list `(> (logand ,(third expr) ,(1- (ash 1 63))) #x7FF0000000000000))))
        (fsnan-p (and (eq (second expr) :f64)
                      (list `(and (> (logand ,(third expr) ,(1- (ash 1 63))) #x7FF0000000000000)
                                  (= (logand ,(third expr) ,(ash 1 51)) 0)))))
        (fquiet (and (eq (second expr) :f64) (list `(logior ,(third expr) ,(ash 1 51)))))
        ;; a denormal flushed (read as zero, DAZ; written as zero, FTZ): the zero of its sign where the
        ;; exponent is 0, else the pattern
        ((fdaz fftz) (and (eq (second expr) :f64)
                          (list `(if (= (logand ,(third expr) #x7FF0000000000000) 0)
                                     (logand ,(third expr) ,(ash 1 63)) ,(third expr)))))
        ;; the quiet comparisons of operands that are no NaN: two patterns not
        ;; negative and finite are ordered as the integers they are; any others
        ;; by their order keys (FKEY)
        ;; and operands that may be NaNs: false where either is one (IEEE 754-2019 5.11: an unordered
        ;; pair satisfies no ordering and no equality), else as above by their order keys
        ((flt fle)
         (let ((a (third expr)) (b (fourth expr)) (op (if (eq (car expr) 'flt) '< '<=)))
           (and (eq (second expr) :f64)
                (cond ((and (fnonneg-finite-p a) (fnonneg-finite-p b)) (list `(b2i (,op ,a ,b))))
                      ((and (fnonnan-p a) (fnonnan-p b)) (list `(b2i (,op ,(fkey a) ,(fkey b)))))
                      (t (list `(b2i (and ,@(fnot-nan-tests a b) (,op ,(fkey a) ,(fkey b))))))))))
        ;; equal keys: as 64-bit patterns (the sign extension no equality needs)
        (feq (let ((a (third expr)) (b (fourth expr)) (tests (fnot-nan-tests (third expr) (fourth expr))))
               (and (eq (second expr) :f64)
                    (let ((same `(= ,(third (fkey a)) ,(third (fkey b)))))
                      (list `(b2i ,(if tests `(and ,@tests ,same) same)))))))
        (t nil))))

  (defun fexact-spell-test (test)
    "TEST with each float zero, NaN and infinity test, comparison and
     compared sign spelled by its bits (FBITS-ALTERNATIVES), a comparison's 1
     or 0 read as the test, a test of an inexact flag by the operation's
     directed results (FEXACT-INEXACT-TEST), and one of an overflow, underflow or
     invalid flag by its operands and results (FEXACT-FLAG-TEST); nil when none
     of them has such a spelling"
    (let ((changed nil))
      (labels ((spell (x)
                 (cond ((atom x) x)
                       ((member (car x) '(and or not))
                        (cons (car x) (mapcar #'spell (cdr x))))
                       ;; a comparison of signs: of the sign bits
                       ((and (member (car x) '(= /=)) (= (length x) 3)
                             (some (lambda (a) (and (consp a) (eq (car a) 'fsign))) (cdr x)))
                        (cons (car x) (mapcar (lambda (a) (let ((alt (and (consp a) (eq (car a) 'fsign)
                                                                          (first (fbits-alternatives a)))))
                                                            (if alt (progn (setq changed t) alt) a)))
                                              (cdr x))))
                       ((member (car x) '(fzero-p fnan-p fsnan-p finf-p fsubnormal-p))
                        (let ((alt (first (fbits-alternatives x))))
                          (if alt (progn (setq changed t) alt) x)))
                       ;; an operation's inexact flag: its two directed results
                       ((fexact-inexact-test x) (setq changed t) (fexact-inexact-test x))
                       ;; its overflow, underflow or invalid flag: its operands' classes and its results
                       ((fexact-flag-test x) (setq changed t) (first (fexact-flag-test x)))
                       ;; (= (flt ...) 1) and (= (flt ...) 0), fle and feq alike
                       ((and (eq (car x) '=) (= (length x) 3) (member (third x) '(0 1))
                             (consp (second x)) (member (car (second x)) '(flt fle feq)))
                        (let ((alt (first (fbits-alternatives (second x)))))
                          (if (and alt (eq (car alt) 'b2i))
                              (progn (setq changed t) (if (eql (third x) 1) (second alt) `(not ,(second alt))))
                              x)))
                       (t x))))
        (let ((r (spell test))) (and changed r)))))

  (defun fexact-int-to-f (expr)
    "an integer converted to binary64, exact below 2^52: the pattern with
     that integer as its fraction and 2^52's exponent is 2^52 + v exactly,
     and less 2^52 it is v (Sterbenz); a 32-bit signed one offset by 2^31
     into that range first"
    (when (and (consp expr) (eq (car expr) 'int-to-f) (eq (second expr) :f64) (= (length expr) 4))
      (let ((v (fourth expr)) (magic #x4330000000000000))
        (cond ((and (consp v) (eq (car v) 'sext) (eql (second v) 32))
               (list `(fsub :f64 :rne (logior (logxor (wrap 32 ,(third v)) ,(ash 1 31)) ,magic)
                            ,(+ magic (ash 1 31)))))
              ;; an unsigned one below 2^52, a LET's variable by the width of what it names
              ((let ((u (fexact-int-width v))) (and u (<= u 52)))
               (list `(fsub :f64 :rne (logior ,v ,magic) ,magic)))
              (t nil)))))

  (defun integer-double-bits (k)
    "the binary64 pattern of the integer K, |K| < 2^53 (exact)"
    (if (= k 0) 0
        (let* ((m (abs k)) (n (integer-length m)))
          (logior (if (< k 0) (ash 1 63) 0) (ash (+ 1022 n) 52) (ldb (byte 52 0) (ash m (- 53 n)))))))

  (defun fexact-truncate (expr)
    "a binary64 value, no NaN, truncated toward an integer saturated to [lo,
     hi] (|lo|, |hi| < 2^51): saturated when it is at least hi + 1 or at most
     lo - 1; otherwise below 2^51 in magnitude, so 1.5 * 2^52 added rounds it
     to an integer exactly in the pattern's low bits, and one step toward zero
     undoes a rounding away from zero"
    ;; (wrap n (fcvt-to-int ...)), n <= 64: the same modulo 2^n, every outcome a 64-bit pattern (a lane's)
    (let* ((wrapped (and (consp expr) (eq (car expr) 'wrap) (integerp (second expr)) (<= (second expr) 64)
                         (consp (third expr)) (eq (car (third expr)) 'fcvt-to-int)))
           (cvt (if wrapped (third expr) expr)))
      (when (and (consp cvt) (eq (car cvt) 'fcvt-to-int) (eq (second cvt) :f64) (eq (third cvt) :rtz)
                 (= (length cvt) 6) (integerp (fifth cvt)) (integerp (sixth cvt)))
        (destructuring-bind (d lo hi) (cdddr cvt)
          (when (and (fnonnan-p d) (< (abs lo) (ash 1 51)) (< (abs hi) (ash 1 51)))
            (let* ((magic #x4338000000000000)
                   (q `(fadd :f64 :rne ,d ,magic))
                   (r `(fsub :f64 :rne ,q ,magic))
                   (i `(wrap 64 (- ,q ,magic)))
                   (neg `(logbitp 63 ,d))
                   (away `(or (and ,neg (= (flt :f64 ,r ,d) 1)) (and (not ,neg) (= (flt :f64 ,d ,r) 1))))
                   (tr `(if ,away (wrap 64 (if ,neg (+ ,i 1) (- ,i 1))) ,i)))
              ;; choices as IF, the form a lane's cover reads
              (list (if wrapped
                        `(wrap ,(second expr)
                               (if (= (fle :f64 ,(integer-double-bits (1+ hi)) ,d) 1) ,(ldb (byte 64 0) hi)
                                   (if (= (fle :f64 ,d ,(integer-double-bits (1- lo))) 1) ,(ldb (byte 64 0) lo) ,tr)))
                        `(if (= (fle :f64 ,(integer-double-bits (1+ hi)) ,d) 1) ,hi
                             (if (= (fle :f64 ,d ,(integer-double-bits (1- lo))) 1) ,lo (sext 64 ,tr)))))))))))

  (defparameter *fexact-truncate-bits-case* "a truncation to an integer by the operand's bits"
    "the case the prover cites for FEXACT-TRUNCATE-BITS' spelling (prove.lisp, BLAST-FLOAT)")

  (defconstant +fexact-truncate-bits-max+ 126
    "the widest bound FEXACT-TRUNCATE-BITS spells, in bits: its shift count is 7 bits (WRAP 7)")

  (defun fexact-truncate-bits (expr)
    "(fcvt-to-int FMT :rtz A LO HI), FMT :f64 or :f32, LO and HI constants of at most
     +FEXACT-TRUNCATE-BITS-MAX+ bits, as integer operations on A's bits: 0 for a NaN; LO..HI's value
     nearest 0 where |A| < 1; LO or HI by A's sign where |A| >= 2^K, K one bit past the wider bound,
     which takes the infinities; else the significand, its leading 1 written, shifted by the exponent
     less the bias, negated for a negative A, and saturated to [LO, HI]. nil for another form"
    (when (and (consp expr) (eq (car expr) 'fcvt-to-int) (= (length expr) 6) (member (second expr) '(:f64 :f32))
               (member (third expr) '(:rtz 2)) (integerp (fifth expr)) (integerp (sixth expr)) (<= (fifth expr) (sixth expr)))
      (destructuring-bind (fmt rm a lo hi) (cdr expr)
        (declare (ignore rm))
        (let ((k (1+ (max (integer-length (abs lo)) (integer-length (abs hi))))))
          (when (<= k +fexact-truncate-bits-max+)
            (multiple-value-bind (w fw bias) (if (eq fmt :f64) (values 64 52 1023) (values 32 23 127))
              (let* ((bits `(wrap ,w ,a))
                     (e `(logand (ash ,bits ,(- fw)) ,(1- (ash 1 (- w fw 1)))))
                     (m `(logior (logand ,bits ,(1- (ash 1 fw))) ,(ash 1 fw)))
                     (mag `(ash (ash ,m (wrap 7 (- ,e ,bias))) ,(- fw)))
                     (neg `(logbitp ,(1- w) ,bits)))
                `(if (> (logand ,bits ,(1- (ash 1 (1- w)))) ,(ash (1- (ash 1 (- w fw 1))) fw)) 0
                     (if (< ,e ,bias) ,(max lo (min hi 0))
                         (if (>= ,e ,(+ bias k)) (if ,neg ,lo ,hi)
                             (if ,neg
                                 (if (> ,mag ,(- lo)) ,lo (if (< ,mag ,(- hi)) ,hi (- 0 ,mag)))
                                 (if (> ,mag ,hi) ,hi (if (< ,mag ,lo) ,lo ,mag)))))))))))))

  (defun fexact-rtz-quotient (expr)
    "a finite nonzero constant divided toward zero by a finite value: the
     nearest-even quotient q, stepped one unit toward zero when it rounded
     away from zero, which the sign of the residual a - q*b (exact, from a
     fused multiply-add, the quotient being normal) says against q's and
     b's; a quotient by zero is the infinity itself"
    (when (and (consp expr) (eq (car expr) 'fdiv) (eq (second expr) :f64) (eq (third expr) :rtz) (= (length expr) 5))
      (let ((a (fexact-constant (fourth expr))) (b (fifth expr)))
        (when (and a (/= (ldb (byte 63 0) a) 0) (>= (ldb (byte 11 52) a) 107)
                   (< (ldb (byte 11 52) a) 2047) (fexact-finite-p b))
          (multiple-value-bind (zb lb hb) (double-facts b)
            (declare (ignore zb lb))
            ;; the quotient normal: a's exponent less b's highest, well above the subnormals
            (when (or (null hb) (>= (- (ldb (byte 11 52) a) hb -1022) 54))
              (let* ((m (1- (ash 1 63)))
                     (q `(fdiv :f64 :rne ,a ,b))
                     ;; the residual of a finite quotient (an infinite one is taken as 0:
                     ;; its residual is not read, and no form is fed an infinity)
                     (r `(ffma :f64 :rne (fneg :f64 (if (= (logand ,q ,m) #x7FF0000000000000) 0 ,q)) ,b ,a))
                     (away `(and (/= (logand ,q ,m) #x7FF0000000000000) (/= (logand ,r ,m) 0)
                                 (logbitp 63 (logxor ,r ,b ,q)))))
                (list `(if ,away (wrap 64 (- ,q 1)) ,q)))))))))

  ;; ---- readers of single precision -----------------------------------------------------
  ;; The header's rule of another kind. It is asked of the reader, never of
  ;; the quotient: the quotient toward zero is no other spelling of anything.

  (defparameter *f64-single-low-bits* 29
    "the fraction bits of a binary64 below a single's 23: zero in a 24-bit
     value, and what a reader of single precision does not read")

  (defparameter *fexact-single-read-case* "quotient to nearest even under a reader of single precision"
    "the rule's name, as FEXACT-CHECK samples it and the prover cites it")

  (defun fexact-single-p (x)
    "is the binary64 pattern X known a finite 24-bit value (DOUBLE-FACTS: its
     low fraction bits zero, as a widened single's)?"
    (let* ((x (or (fexact-constant x) x))   ; a constant by its name too (the SPU's Smin, Smax)
           (z (double-facts x)))
      (and z (>= z *f64-single-low-bits*) (fexact-finite-p x))))

  (defun fexact-single-quotient-p (a b)
    "is A / B a quotient of two finite 24-bit values, exact (an operand
     always zero) or normal and finite by their exponents (the header)?"
    (multiple-value-bind (za la ha) (double-facts a)
      (declare (ignore za))
      (multiple-value-bind (zb lb hb) (double-facts b)
        (declare (ignore zb))
        (and (fexact-single-p a) (fexact-single-p b)
             (or (null la) (null lb)
                 ;; above 2^(la - hb - 1) and below 2^(ha - lb + 1), unbiased
                 (and (>= (+ (- la hb) 1022) *f64-min-normal-exp*)
                      (<= (+ (- ha lb) 1023) *f64-max-exp*)))))))

  (defun fexact-closed-p (x)
    "has X no LET of its own? Then, its outer variables put in
     (FEXACT-INLINE), it reads the same wherever it is written"
    (or (atom x)
        (eq (car x) 'quote)
        (and (not (member (car x) '(let let* lambda)))
             (every #'fexact-closed-p (cdr x)))))

  (defun fexact-rne-quotient (x)
    "-> X with the quotient it holds rounded to nearest even, when X is
     (fdiv :f64 :rtz a b) of two 24-bit values (FEXACT-SINGLE-QUOTIENT-P),
     its sign cleared or flipped or not, however spelled and through any
     LET's variable: a tree with none of those variables, so that it stands
     where the reader does. nil for anything else"
    (with-fexact-form (x sign operand)
      (cond (sign (let ((q (fexact-rne-quotient operand)))
                    (and q (mapcar (lambda (part) (if (eq part operand) q part)) x))))
            ((and (consp x) (eq (car x) 'fdiv) (eq (second x) :f64) (eq (third x) :rtz) (= (length x) 5)
                  (fexact-single-quotient-p (fourth x) (fifth x)))
             (multiple-value-bind (e ok) (fexact-inline `(fdiv :f64 :rne ,(fourth x) ,(fifth x)))
               (and ok (fexact-closed-p e) e)))
            (t nil))))

  (defun fexact-single-read (expr)
    "EXPR, a reader of single precision of a quotient of two 24-bit values
     rounded toward zero, as the same reader of that quotient rounded to
     nearest even (the header); nil when EXPR is no such reader. The
     readers: a bit field from bit 29 up, the sign, a zero test, and flt,
     fle or feq against a finite 24-bit value, of the quotient, its
     magnitude or its negation"
    (when (consp expr)
      (case (car expr)
        (bit-field
         (and (= (length expr) 4) (integerp (third expr)) (integerp (fourth expr))
              (>= (third expr) *f64-single-low-bits*) (<= (+ (third expr) (fourth expr)) 64)
              (let ((q (fexact-rne-quotient (second expr))))
                (and q (list 'bit-field q (third expr) (fourth expr))))))
        ((fsign fzero-p)
         (and (eq (second expr) :f64) (= (length expr) 3)
              (let ((q (fexact-rne-quotient (third expr))))
                (and q (list (car expr) :f64 q)))))
        ((flt fle feq)
         (and (eq (second expr) :f64) (= (length expr) 4)
              (destructuring-bind (a b) (cddr expr)
                (let ((qa (and (fexact-single-p b) (fexact-rne-quotient a))))
                  (if qa
                      (list (car expr) :f64 qa b)
                      (let ((qb (and (fexact-single-p a) (fexact-rne-quotient b))))
                        (and qb (list (car expr) :f64 a qb))))))))
        (t nil))))

  (defun fexact-single-read-test (test)
    "TEST with each reader of single precision in it read off the quotient
     to nearest even (FEXACT-SINGLE-READ), through AND, OR, NOT and a
     reader compared with a constant; nil when it holds none"
    (let ((changed nil))
      (labels ((read-1 (x)
                 (let ((r (fexact-single-read x)))
                   (cond (r (setq changed t) r)
                         ((atom x) x)
                         ((member (car x) '(and or not = /=)) (cons (car x) (mapcar #'read-1 (cdr x))))
                         (t x)))))
        (let ((r (read-1 test))) (and changed r)))))

  (defun fexact-alternatives (expr)
    "other spellings of EXPR by the exact cases (the header), where their
     conditions hold"
    (or
     (fbits-alternatives expr)
     (let ((c (fexact-mode-choice expr))) (and c (list c)))
     (fexact-int-to-f expr)
     (fexact-truncate expr)
     (fexact-rtz-quotient expr)
     (when (and (consp expr) (eq (car expr) 'fcvt-to-int) (= (length expr) 6)
                (member (second expr) '(:f32 :f64)) (member (third expr) '(:rne :rdn :rup))
                (integerp (fifth expr)) (integerp (sixth expr)))
       (list `(fcvt-to-int ,(second expr) :rtz (fround-int ,(second expr) ,(third expr) ,(fourth expr))
                           ,(fifth expr) ,(sixth expr))))
     (when (and (consp expr) (= (length expr) 5) (eq (second expr) :f64) (keywordp (third expr))
               (not (eq (third expr) :rne)))
      (let ((rm (third expr)) (a (fourth expr)) (b (fifth expr)))
        (case (car expr)
          (fmul (and (fexact-product a b) (list `(fmul :f64 :rne ,a ,b))))
          (fadd (and (member rm '(:rtz :rup)) (fexact-sum a b) (list (fexact-step-sum a b rm))))
          ;; a difference is the sum of the negated subtrahend (exact)
          (fsub (list `(fadd :f64 ,rm ,a (fneg :f64 ,b))))
          (t nil))))
    ;; a fused multiply-add whose product is exact is the sum of that product,
    ;; rounded once (the same one rounding)
    (when (and (consp expr) (eq (car expr) 'ffma) (= (length expr) 6) (eq (second expr) :f64)
               (fexact-product (fourth expr) (fifth expr)))
      (list `(fadd :f64 ,(third expr) (fmul :f64 :rne ,(fourth expr) ,(fifth expr)) ,(sixth expr))))))

;; ---- a mode that is a value, an inexact flag --------------------------------------
  ;; Two identities that hold for every operand, with no condition read off the
  ;; expression:
  ;;  - an operation whose rounding mode is a value (PowerPC's FPSCR[RN]) is
  ;;    the choice, by that value, among the operation in each mode the value
  ;;    can give (FEXACT-MODE-CHOICE): the primitive reads the value as the
  ;;    code of a mode (ROUNDING-FORM), and the choice gives it that mode;
  ;;  - an operation's inexact flag (FFLAGS' 16) is set exactly when its
  ;;    results toward +infinity and toward -infinity differ, unless both are
  ;;    zeros (FEXACT-INEXACT-TEST). An exact result is one value in every mode
  ;;    (but the sign of an exact zero sum: x + -x is +0 upward, -0 downward);
  ;;    an inexact one lies strictly between the two neighbours those modes
  ;;    give (an overflow gives an infinity and the largest finite value, an
  ;;    underflow a zero and the smallest subnormal); a NaN is the same NaN in
  ;;    both, NaN rules reading no mode. PowerPC's single precision rounds to
  ;;    odd by that flag of an operation toward zero, and x86's forms with a
  ;;    static rounding give no flags.

  (defparameter *fexact-mode-case* "a mode that is a value, as a choice of modes")
  (defparameter *fexact-fdir32-case* "Fast2Sum step of a single"
    "the case the prover cites for FDIR-SUM32's spelling (prove.lisp, *PROVE-FDIR32*)")
  (defparameter *fexact-inexact-case* "inexact as two directed results")
  (defparameter *fexact-overflow-case* "overflow to nearest as an infinite result of finite operands")
  (defparameter *fexact-underflow-case* "underflow before rounding as an inexact directed result under the least normal")
  (defparameter *fexact-invalid-case* "invalid by the operands' classes")
  (defparameter *fexact-f32-compare-case* "a single's comparison by its bits"
    "the case the prover cites for FEXACT-F32-COMPARE's spelling (prove.lisp, FLOAT-EXACT-SPELLING)")
  (defparameter *fexact-fcvt-round-case* "a conversion through roundToIntegral"
    "the case the prover cites for non-RTZ FCVT-TO-INT (prove.lisp, FLOAT-EXACT-SPELLING)")

  (defun fexact-f32-compare (expr)
    "(flt :f32 A B), (fle ...) or (feq ...) of binary32 patterns by their bits: false where either is a
     NaN (IEEE 754-2019 5.11: an unordered pair satisfies no ordering and no equality), else their order
     keys compared (the magnitude, negated when the sign is set, so -0 and +0 are one key); nil for
     another form. The prover reads a single's comparisons so, which relates them to each other: a
     host's predicate table reads flt and feq where the guest asks fle (VMX's vcmpgefp)"
    (when (and (consp expr) (member (car expr) '(flt fle feq)) (= (length expr) 4) (eq (second expr) :f32))
      (flet ((key (x) `(sext 32 (wrap 32 (if (logbitp 31 ,x) (- 0 (logand ,x #x7FFFFFFF)) (logand ,x #x7FFFFFFF)))))
             (ordered (x) `(not (> (logand ,x #x7FFFFFFF) #x7F800000))))
        (let ((a (third expr)) (b (fourth expr)))
          `(b2i (and ,(ordered a) ,(ordered b)
                     (,(ecase (car expr) (flt '<) (fle '<=) (feq '=)) ,(key a) ,(key b))))))))

  (defun fexact-mode-position (expr)
    "where an operation's rounding mode is in EXPR: 2 in (op fmt rm . args) of
     the arithmetic, 3 in (fcvt to from rm x); nil for another form"
    (and (consp expr)
         (cond ((and (member (car expr) '(fadd fsub fmul fdiv ffma fsqrt fround-int int-to-f fcvt-to-int))
                     (> (length expr) 3)) 2)
               ((and (eq (car expr) 'fcvt) (= (length expr) 5)) 3)
               (t nil))))

  (defun fexact-mode-codes (m)
    "the codes (0 to 4) of the rounding modes the value M can give, ascending,
     enumerated over the bit fields and instruction fields it reads when they
     come to 4 bits at most and it reads nothing else; nil otherwise"
    (let ((parts nil) (other nil))
      (labels ((walk (x)
                 (cond ((consp x)
                        (cond ((eq (car x) 'quote))
                              ((and (eq (car x) 'bit-field) (integerp (third x)) (integerp (fourth x)))
                               (pushnew (cons x (fourth x)) parts :test #'equal))
                              (t (mapc #'walk (cdr x)))))
                       ((and (symbolp x) x (not (eq x t)))
                        (let ((w (cdr (assoc x *field-widths*))))
                          (if w (pushnew (cons x w) parts :test #'equal) (setq other t)))))))
        (walk m))
      (let ((bits (reduce #'+ (mapcar #'cdr parts))))
        (when (and (not other) parts (<= bits 4))
          (let* ((vars (loop for p in parts collect (gensym "F")))
                 (fn (eval `(function (lambda ,vars ,(sublis (mapcar (lambda (p v) (cons (car p) v)) parts vars) m :test #'equal)))))
                 (codes nil))
            (dotimes (k (ash 1 bits))
              (let ((args nil) (shift 0))
                (dolist (p parts)
                  (push (ldb (byte (cdr p) shift) k) args)
                  (incf shift (cdr p)))
                (let ((c (apply fn (nreverse args))))
                  (unless (and (integerp c) (<= 0 c 4)) (return-from fexact-mode-codes nil))
                  (pushnew c codes))))
            (sort codes #'<))))))

  (defun fexact-in-mode (expr at mode)
    "EXPR with the rounding mode at AT (FEXACT-MODE-POSITION) the keyword MODE"
    (append (subseq expr 0 at) (list mode) (nthcdr (1+ at) expr)))

  (defun fexact-mode-choice (expr)
    "EXPR, an operation whose rounding mode is a value M, as the choice among
     it in each mode M can give: (if (= M c) EXPR-in-c ...), the last code the
     else; nil for a mode that is a keyword, or a value whose codes are not
     known (FEXACT-MODE-CODES)"
    (let ((at (fexact-mode-position expr)))
      (when at
        (let* ((m (nth at expr)) (codes (and (not (keywordp m)) (fexact-mode-codes m))))
          (when codes
            (let ((r (fexact-in-mode expr at (nth (car (last codes)) *rounding-modes*))))
              (dolist (c (cdr (reverse codes)) r)
                (setq r `(if (= ,m ,c) ,(fexact-in-mode expr at (nth c *rounding-modes*)) ,r)))))))))

  (defun fexact-exact-inexact (op at)
    "inexactness predicate for :f64 OP when TwoSum or exact-product proves it
     on finite operands without :rdn; nil if general :rup/:rdn comparison is needed"
    (let ((args (nthcdr (1+ at) op)))
      (flet ((twosum-inexact (a b)
               (when (and (fexact-finite-p a) (fexact-finite-p b) (fexact-sum a b))
                 (multiple-value-bind (s e) (fexact-twosum a b)
                   (declare (ignore s))
                   `(not (fzero-p :f64 ,e))))))
        (case (first op)
          (fmul (when (and (fexact-finite-p (first args)) (fexact-finite-p (second args))
                           (fexact-product (first args) (second args)))
                  '(= 0 1)))
          (fadd (twosum-inexact (first args) (second args)))
          (fsub (twosum-inexact (first args) `(fneg :f64 ,(second args))))
          (ffma (let ((a (first args)) (b (second args)) (p `(fmul :f64 :rne ,(first args) ,(second args))))
                  (when (and (fexact-finite-p a) (fexact-finite-p b) (fexact-product a b))
                    (twosum-inexact p (third args)))))))))

  (defun fexact-inexact-test (test)
    "TEST, (/= (logand (fflags OP . ARGS) K) 0) or the same with =, K the
     inexact flag, as OP's results toward +infinity and toward -infinity
     differing and not both zeros (or its negation), or an exact-range
     TwoSum/product predicate; nil for another test"
    (when (and (consp test) (member (car test) '(= /=)) (= (length test) 3) (eql (third test) 0)
               (consp (second test)) (eq (car (second test)) 'logand) (= (length (second test)) 3))
      (let* ((fl (second (second test))) (k (third (second test)))
             (kv (cond ((integerp k) k) ((and (symbolp k) (boundp k)) (symbol-value k)) (t nil))))
        (when (and (eql kv 16) (consp fl) (eq (car fl) 'fflags))
          (let* ((op (cdr fl))
                 (op (subseq op 0 (or (position :tiny op) (length op))))
                 (at (fexact-mode-position op))
                 (fmt (second op)))
            (when (and at (member fmt '(:f32 :f64)))
              (let ((inex (or (and (eq fmt :f64) (= at 2) (fexact-exact-inexact op at))
                              (let* ((up (fexact-in-mode op at :rup)) (down (fexact-in-mode op at :rdn)))
                                `(and (not (= ,up ,down)) (not (and (fzero-p ,fmt ,up) (fzero-p ,fmt ,down))))))))
                (if (eq (car test) '/=)
                    inex
                    (if (and (consp inex) (eq (car inex) 'not)) (second inex) `(not ,inex))))))))))

  (defun fexact-class-test (class fmt x)
    "X, a binary32 or binary64 pattern, of CLASS (:nan, :snan, :inf, :zero, or :exp0: a zero or a denormal),
     as a test of its bits"
    (multiple-value-bind (mag inf quiet)
        (ecase fmt
          (:f64 (values #x7FFFFFFFFFFFFFFF #x7FF0000000000000 (ash 1 51)))
          (:f32 (values #x7FFFFFFF #x7F800000 (ash 1 22))))
      (ecase class
        (:nan `(> (logand ,x ,mag) ,inf))
        (:snan `(and (> (logand ,x ,mag) ,inf) (= (logand ,x ,quiet) 0)))
        (:inf `(= (logand ,x ,mag) ,inf))
        (:zero `(= (logand ,x ,mag) 0))
        (:exp0 `(= (logand ,x ,inf) 0)))))

  (defun fexact-flag-parts (test)
    "TEST, (/= (logand (fflags OP . ARGS) K) 0) or the same with =, K a flag's bit -> (K, the operation
     (OP . ARGS) without its :tiny tail, that tail's word (:after when none), whether the test is the
     negation); nil for another test"
    (when (and (consp test) (member (car test) '(= /=)) (= (length test) 3) (eql (third test) 0)
               (consp (second test)) (eq (car (second test)) 'logand) (= (length (second test)) 3))
      (let* ((fl (second (second test))) (k (third (second test)))
             (kv (cond ((integerp k) k) ((and (symbolp k) (boundp k)) (symbol-value k)) (t nil))))
        (when (and (member kv '(1 2 4 8 16)) (consp fl) (eq (car fl) 'fflags))
          (let ((tail (member :tiny (cdr fl))))
            (list kv (subseq (cdr fl) 0 (- (length (cdr fl)) (length tail))) (if tail (second tail) :after)
                  (eq (car test) '=)))))))

  (defun fexact-flag-test (test)
    "TEST, (/= (logand (fflags OP . ARGS) K) 0) or the same with =, K the overflow, the underflow or the
     invalid flag of a sum, difference, product, fused multiply-add or conversion in binary32 or binary64,
     as tests of the operands' bits and of the operation's results (or its negation) -> (the spelling,
     the name of its exact case); nil for another test.
     Invalid (any mode): a signaling NaN operand, or with no NaN operand an infinity less itself, a zero
     times an infinity (IEEE 754-2019 7.2; a fused multiply-add of them plus a quiet NaN raises none, as
     the primitive: src/core/float.lisp's IEEE-FMA).
     Overflow, to nearest: the result is an infinity and no operand is one (7.4: to nearest an overflow
     gives an infinity, and a finite operation gives one no other way).
     Underflow with tininess before rounding (any mode): the result is inexact (FEXACT-INEXACT-TEST) and
     one of its two directed results is under the least normal: the exact result lies between them, so
     it is under the least normal, a value the format holds, exactly when the one toward zero is"
    (when (and (consp test) (member (car test) '(= /=)) (= (length test) 3) (eql (third test) 0)
               (consp (second test)) (eq (car (second test)) 'logand) (= (length (second test)) 3))
      (let* ((fl (second (second test))) (k (third (second test)))
             (kv (cond ((integerp k) k) ((and (symbolp k) (boundp k)) (symbol-value k)) (t nil))))
        (when (and (member kv '(1 4 8)) (consp fl) (eq (car fl) 'fflags))
          (let* ((tail (member :tiny (cdr fl)))
                 (op (subseq (cdr fl) 0 (- (length (cdr fl)) (length tail))))
                 (at (fexact-mode-position op))
                 (cvt (eq (car op) 'fcvt))
                 (fmt (second op))
                 (from (if cvt (third op) fmt))
                 (args (and at (nthcdr (1+ at) op))))
            (when (and at (member fmt '(:f32 :f64)) (member from '(:f32 :f64))
                       (member (car op) '(fadd fsub fmul ffma fcvt))
                       (= (length args) (case (car op) (ffma 3) (fcvt 1) (t 2))))
              (flet ((is (class x) (fexact-class-test class from x))
                     (sign-differs (&rest vs) `(/= (logand (logxor ,@vs) ,(if (eq from :f64) (ash 1 63) (ash 1 31))) 0)))
                (let ((found
                    (case kv
                      (1 (list
                          (destructuring-bind (a &optional b c) args
                            `(or ,@(mapcar (lambda (v) (is :snan v)) args)
                                 ,@(ecase (car op)
                                     (fadd (list `(and ,(is :inf a) ,(is :inf b) ,(sign-differs a b))))
                                     (fsub (list `(and ,(is :inf a) ,(is :inf b) (not ,(sign-differs a b)))))
                                     (fmul (list `(and ,(is :inf a) ,(is :zero b)) `(and ,(is :zero a) ,(is :inf b))))
                                     (ffma (list `(and (not ,(is :nan c))
                                                       (or (and ,(is :inf a) ,(is :zero b)) (and ,(is :zero a) ,(is :inf b))))
                                                 `(and (or (and ,(is :inf a) (not ,(is :nan b)))
                                                           (and ,(is :inf b) (not ,(is :nan a))))
                                                       ,(is :inf c) ,(sign-differs a b c))))
                                     (fcvt nil))))
                          *fexact-invalid-case*))
                      (4 (when (member (nth at op) '(:rne :rna))
                           (list `(and ,(fexact-class-test :inf fmt op)
                                         ,@(mapcar (lambda (v) `(not ,(is :inf v))) args))
                                   *fexact-overflow-case*)))
                      (8 (when (eq (second tail) :before)
                           (let ((up (fexact-in-mode op at :rup)) (down (fexact-in-mode op at :rdn)))
                             (list `(and (not (= ,up ,down))
                                           (not (and ,(fexact-class-test :zero fmt up) ,(fexact-class-test :zero fmt down)))
                                           (or ,(fexact-class-test :exp0 fmt up) ,(fexact-class-test :exp0 fmt down)))
                                     *fexact-underflow-case*)))))))
                  (when found
                    (list (if (eq (car test) '/=) (first found) `(not ,(first found))) (second found)))))))))))

    ;; ---- each exact case sampled in the run that trusts it ----------------------------
  ;; The prover reads a guest's float operation through these spellings without
  ;; proving them (it has no IEEE circuits), so a wrong spelling would make a
  ;; wrong proof. FEXACT-CHECK samples each case's spelling, as this file
  ;; computes it, against the core primitives once per run, and a proof that
  ;; used a case whose samples differ is no proof (prove.lisp's MITER).

  (defvar *fexact-checked* nil
    "alist: an exact case's name, as the prover cites it -> (differences . samples), sampled in this run")

  (defun fexact-wide (x)
    "a 32-bit extended-range single X as a binary64 pattern (exponent 0 a
     zero of its sign), the operands the cases are sampled on"
    `(if (= (bit-field ,x 23 8) 0) (ash (bit-at ,x 31) 63)
         (logior (ash (bit-at ,x 31) 63) (ash (+ (bit-field ,x 23 8) 896) 52) (ash (bit-field ,x 0 23) 29))))

  (defun fexact-sample-single ()
    (let ((e (if (= (ash (rnd 31) -30) 0) (nth (rnd 3) '(0 1 2 127 128 253 254 255)) (rnd 8)))
          (f (if (= (ash (rnd 31) -30) 0) (nth (rnd 2) '(0 1 #x7FFFFF #x400000)) (rnd 23))))
      (logior (ash (ash (rnd 31) -30) 31) (ash e 23) f)))

  (defun fexact-differences (pairs)
    "PAIRS ((expr spelling) ...) over x, y, z: -> (differences . samples) on
     200 sampled extended-range singles each; a spelling missing is all differ"
    (let ((tuples (loop repeat 200 collect (list (fexact-sample-single) (fexact-sample-single) (fexact-sample-single))))
          (n 0) (total 0))
      (dolist (p pairs (cons n total))
        (if (null (second p))
            (incf n (length tuples))
            (let ((fa (eval `(function (lambda (x y z) (declare (ignorable x y z)) ,(first p)))))
                  (fb (eval `(function (lambda (x y z) (declare (ignorable x y z)) ,(second p))))))
              (dolist (tp tuples)
                (unless (eql (apply fa tp) (apply fb tp)) (incf n)))))
        (incf total (length tuples)))))

  (defun fexact-flag-pairs (k modes)
    "the pairs FEXACT-DIFFERENCES takes for the flag K (1 invalid, 4 overflow, 8 underflow) of each
     operation FEXACT-FLAG-TEST spells, in each of MODES: the test and its negation against the spelling"
    (flet ((dd (p q)
             `(logior (ash (bit-at ,p 31) 63)
                      (ash (nth (bit-field ,q 23 4) '(0 0 1 2 512 873 896 897 1022 1023 1024 1150 1151 2046 2047 2047)) 52)
                      (ash (bit-field ,p 0 23) 29) (if (logbitp 30 ,p) (bit-field ,q 0 23) 0))))
      (let ((a (dd 'x 'y)) (b (dd 'y 'z)) (c (dd 'z 'x)))
        (loop for e in (append (loop for rm in modes
                                     append (list `(fadd :f64 ,rm ,a ,b) `(fsub :f64 ,rm ,a ,b) `(fmul :f64 ,rm ,a ,b)
                                                  `(ffma :f64 ,rm ,a ,b ,c) `(ffma :f64 ,rm ,a ,b (fneg :f64 ,c))
                                                  `(fcvt :f32 :f64 ,rm ,a)))
                               (list `(fcvt :f64 :f32 :rne x) `(fadd :f32 :rne x y) `(fmul :f32 :rne x y)))
              append (loop for test in (list `(/= (logand (fflags ,@e :tiny :before) ,k) 0)
                                             `(= (logand (fflags ,@e :tiny :before) ,k) 0))
                           collect (let ((sp (fexact-flag-test test)))
                                     (list `(b2i ,test) (and sp `(b2i ,(first sp))))))))))

  (defun fexact-check ()
    "-> *FEXACT-CHECKED*, sampling each case once per run (the generator's
     seed kept, so a caller's own samples do not move)"
    (or *fexact-checked*
        (let* ((*seed* 20261203)
               (wx (fexact-wide 'x)) (wy (fexact-wide 'y)) (wz (fexact-wide 'z))
               (spell (lambda (e) (first (fexact-alternatives e)))))
          (setq *fexact-checked*
                (list
                 (cons "exact product"
                       (fexact-differences (loop for rm in '(:rtz :rup :rdn)
                                                 collect (let ((e `(fmul :f64 ,rm ,wx ,wy))) (list e (funcall spell e))))))
                 (cons "TwoSum step"
                       (fexact-differences (loop for rm in '(:rtz :rup)
                                                 collect (let ((e `(fadd :f64 ,rm ,wx ,wy))) (list e (funcall spell e))))))
                 (cons "exact product of a fused multiply-add"
                       (fexact-differences (loop for rm in '(:rtz :rup :rne)
                                                 collect (let ((e `(ffma :f64 ,rm ,wx ,wy ,wz))) (list e (funcall spell e))))))
                 (cons "sign-bit spelling"
                       (fexact-differences
                        (append (loop for op in '(flt fle feq)
                                      collect (let ((e `(,op :f64 ,wx ,wy))) (list e (funcall spell e))))
                                (loop for op in '(flt fle feq)
                                      collect (let ((e `(,op :f64 (wrap 63 ,wx) (wrap 63 ,wy)))) (list e (funcall spell e))))
                                ;; with operands that may be NaNs or infinities (an exponent of all
                                ;; ones, either sign, a fraction or none) and finite ones, each order
                                (let ((nx `(logior #x7FF0000000000000 (ash (bit-field z 0 23) 29) (ash (bit-at y 31) 63))))
                                  (loop for (u v) in (list (list nx wx) (list wx nx) (list nx `(logxor ,nx ,(ash 1 63))))
                                        append (loop for op in '(flt fle feq)
                                                     collect (let ((e `(,op :f64 ,u ,v))) (list e (funcall spell e))))))
                                ;; a flush, on a denormal (y's 23 bits under a zero exponent) and a normal
                                (loop for v in (list `(logior (ash (bit-at y 31) 63) (bit-field y 0 23)) wx)
                                      append (loop for op in '(fdaz fftz)
                                                   collect (let ((e `(,op :f64 ,v))) (list e (funcall spell e)))))
                                (list (let ((e `(fsign :f64 ,wx))) (list e (funcall spell e)))
                                      (let ((e `(fneg :f64 ,wx))) (list e (funcall spell e)))
                                      (let ((e `(fabs :f64 ,wx))) (list e (funcall spell e)))
                                      (let ((e `(fzero-p :f64 ,wx)))
                                        (list `(b2i ,e) (let ((a (funcall spell e))) (and a `(b2i ,a)))))))))
                 ;; NaN tests and a quieted NaN by their bits, on patterns with the exponent all ones
                 ;; (an infinity, a quiet or a signaling NaN of either sign) and on finite ones
                 (cons "NaN bits"
                       (fexact-differences
                        (let ((nx `(logior #x7FF0000000000000 (ash (bit-field x 0 23) 29) (ash (bit-at y 31) 63))))
                          (loop for v in (list nx wx)
                                append (append (loop for op in '(fnan-p fsnan-p finf-p fsubnormal-p)
                                                     collect (let ((e `(,op :f64 ,v)))
                                                               (list `(b2i ,e) (let ((a (funcall spell e))) (and a `(b2i ,a))))))
                                               (list (let ((e `(fquiet :f64 ,v))) (list e (funcall spell e)))))))))
                 ;; each operation with the mode a value as FPSCR[RN] gives it, on doubles with full
                 ;; significands (a quotient of two singles) and on the singles
                 (cons *fexact-mode-case*
                       (fexact-differences
                        (let ((m '(if (= (bit-field z 0 2) 0) 0 (+ (bit-field z 0 2) 1)))
                              (a `(fdiv :f64 :rne ,wx ,wy)) (b `(fdiv :f64 :rne ,wy ,wx)))
                          (loop for e in (list `(fadd :f64 ,m ,a ,b) `(fsub :f64 ,m ,wx ,a) `(fmul :f64 ,m ,a ,b)
                                               `(fdiv :f64 ,m ,wx ,wy) `(fsqrt :f64 ,m (fabs :f64 ,a))
                                               `(ffma :f64 ,m ,a ,b ,wx) `(fcvt :f32 :f64 ,m ,a))
                                collect (list e (fexact-mode-choice e))))))
                 ;; each operation's inexact flag toward zero against its two directed results, on
                 ;; doubles with full significands, on the singles and on the NaN and zero they make
                 (cons *fexact-inexact-case*
                       (fexact-differences
                        (let ((a `(fdiv :f64 :rne ,wx ,wy)) (b `(fdiv :f64 :rne ,wy ,wz)))
                          (loop for e in (list `(fadd :f64 :rtz ,a ,b) `(fadd :f64 :rtz ,wx ,(list 'fneg :f64 wx))
                                               `(fsub :f64 :rtz ,a ,wz) `(fmul :f64 :rtz ,a ,b) `(fmul :f64 :rtz ,wx ,wy)
                                               `(fdiv :f64 :rtz ,wx ,wy) `(fsqrt :f64 :rtz (fabs :f64 ,a))
                                               `(ffma :f64 :rtz ,a ,b ,wz) `(fcvt :f32 :f64 :rtz ,a))
                                append (loop for test in (list `(/= (logand (fflags ,@e) +fflag-inexact+) 0)
                                                               `(= (logand (fflags ,@e :tiny :before) 16) 0))
                                             collect (list `(b2i ,test)
                                                           (let ((sp (fexact-inexact-test test))) (and sp `(b2i ,sp)))))))))
                 ;; each operation's invalid, overflow and underflow flag against its spelling, on doubles of
                 ;; every class: the exponent one of sixteen (zeros and denormals, the least normals, pairs whose
                 ;; product or whose single lies at the least normal, at the greatest and past it, infinities and
                 ;; NaNs, quiet and signaling), the fraction x's and y's bits; and a single's flags, on singles of
                 ;; every class. Overflow has a spelling to nearest alone
                 (cons *fexact-invalid-case* (fexact-differences (fexact-flag-pairs 1 '(:rne :rtz :rup :rdn))))
                 (cons *fexact-overflow-case* (fexact-differences (fexact-flag-pairs 4 '(:rne))))
                 (cons *fexact-underflow-case* (fexact-differences (fexact-flag-pairs 8 '(:rne :rtz :rup :rdn))))
                 (cons "truncation by the magic number"
                       (fexact-differences
                        (loop for (lo hi) in '((#x-80000000 #x7FFFFFFF) (0 #xFFFFFFFF))
                              append (loop for k in '(0 1 31 40)
                                           append (let ((e `(fcvt-to-int :f64 :rtz (fmul :f64 :rne ,wx ,(ash (+ 1023 k) 52)) ,lo ,hi)))
                                                    (list (list e (funcall spell e))
                                                          (list `(wrap 32 ,e) (funcall spell `(wrap 32 ,e)))))))))
                 (cons "RTZ quotient by the FMA residual"
                       (fexact-differences
                        (loop for a in (list #x3FF0000000000000 #x4008000000000000 #xC014000000000000)
                              append (list (let ((e `(fdiv :f64 :rtz ,a ,wx))) (list e (funcall spell e)))
                                           (let ((e `(fdiv :f64 :rtz ,a (fsqrt :f64 :rne (wrap 63 ,wx)))))
                                             (list e (funcall spell e)))))))
                 ;; a sum of singles in a directed rounding as Fast2Sum's step, on their bits
                 (cons *fexact-fdir32-case*
                       (fexact-differences (loop for rm in '(:rtz :rup :rdn)
                                                 collect (list `(fadd :f32 ,rm x y) (fdir-sum32 'x 'y rm)))))
                 ;; a single's comparisons by their bits, on singles of every class (a NaN, an
                 ;; infinity, zeros of both signs, denormals) and on a value against itself and its
                 ;; negation
                 (cons *fexact-f32-compare-case*
                       (fexact-differences
                        (loop for op in '(flt fle feq)
                              append (loop for (u v) in '((x y) (y x) (x x) (x (logxor x #x80000000)))
                                           collect (let ((e `(,op :f32 ,u ,v))) (list e (fexact-f32-compare e)))))))
                 ;; a truncation by the operand's bits, on doubles whose exponent is one of sixteen (zeros
                 ;; and denormals, about 1, the integers' end at 2^52, about 2^63, 2^64 and 2^65, the
                 ;; greatest, infinities and NaNs), and on singles of every class and about the same powers,
                 ;; saturated to signed and unsigned 64-bit bounds, x86's (one past each end) and small ones
                 (cons *fexact-truncate-bits-case*
                       (fexact-differences
                        (loop with dd = '(logior (ash (bit-at x 31) 63)
                                                 (ash (nth (bit-field y 23 4)
                                                           '(0 1 1022 1023 1024 1074 1075 1076 1085 1086 1087 1088 1089 2046 2047 2047))
                                                      52)
                                                 (ash (bit-field x 0 23) 29) (if (logbitp 30 x) (bit-field y 0 23) 0))
                              with ds = '(logior (ash (bit-at x 31) 31)
                                                 (ash (nth (bit-field y 23 4) '(0 1 126 127 128 149 150 151 189 190 191 192 193 254 255 255))
                                                      23)
                                                 (bit-field x 0 23))
                              for (lo hi) in (list (list (- (ash 1 63)) (1- (ash 1 63))) (list 0 (1- (ash 1 64)))
                                                   (list (- -1 (ash 1 63)) (ash 1 63)) (list -1 (ash 1 64))
                                                   '(-5 10) '(3 7) '(-9 -2))
                              append (loop for (fmt v) in (list (list :f64 dd) (list :f32 ds) (list :f32 'x))
                                           collect (let ((e `(fcvt-to-int ,fmt :rtz ,v ,lo ,hi)))
                                                     (list e (fexact-truncate-bits e)))))))
                 (cons *fexact-fcvt-round-case*
                       (fexact-differences
                        (loop with ds = '(logior (ash (bit-at x 31) 31)
                                                 (ash (nth (bit-field y 23 4) '(0 1 126 127 128 149 150 151 189 190 191 192 193 254 255 255))
                                                      23)
                                                 (bit-field x 0 23))
                              for rm in '(:rne :rdn :rup)
                              append (loop for (lo hi) in '((-2147483648 2147483647) (0 4294967295) (-32768 32767) (0 65535))
                                           append (loop for v in (list ds 'x)
                                                        collect (let ((e `(fcvt-to-int :f32 ,rm ,v ,lo ,hi)))
                                                                  (list e (funcall spell e))))))))
                 (cons "exact integer conversion"
                       (fexact-differences (loop for v in '((sext 32 x) (wrap 32 x))
                                                 collect (let ((e `(int-to-f :f64 :rne ,v))) (list e (funcall spell e))))))
                 ;; a quotient that may be infinite is no NaN
                 (cons "results no NaN by the operands' facts"
                       (fexact-differences
                        (loop for a in (list #x3FF0000000000000 #xC014000000000000)
                              collect (let ((e `(fdiv :f64 :rne ,a ,wx)))
                                        (list `(b2i (and ,(fnonnan-p e) (not (fnan-p :f64 ,e)))) 1)))))
                 ;; the facts the prover constrains results by: each result's exponent within them
                 (cons "finite results by the operands' facts"
                       (fexact-differences
                        (loop for e in (list `(fmul :f64 :rne ,wx ,wy) `(fadd :f64 :rne ,wx ,wy) `(fsub :f64 :rne ,wx ,wy)
                                             `(ffma :f64 :rne ,wx ,wy ,wz))
                              collect (multiple-value-bind (z lo hi) (double-facts e)
                                        (declare (ignore z))
                                        (list `(let ((r ,e)) (if (= (ldb (byte 63 0) r) 0) 1
                                                                 (b2i (and (<= ,(or lo 0) (ldb (byte 11 52) r) ,(or hi -1))
                                                                           (< (ldb (byte 11 52) r) 2047)))))
                                              1)))))
                 ;; each reader of single precision, of 1/x and of x/y toward zero and
                 ;; of their magnitude and negation, against the one FEXACT-SINGLE-READ
                 ;; gives (of the quotient to nearest even)
                 (cons *fexact-single-read-case*
                       (fexact-differences
                        (loop for q in (list `(fdiv :f64 :rtz #x3FF0000000000000 ,wx) `(fdiv :f64 :rtz ,wx ,wy))
                              append (loop for e in (list `(bit-field ,q 29 23) `(bit-field ,q 52 11) `(fsign :f64 ,q)
                                                          `(bit-field (fneg :f64 ,q) 29 35)
                                                          `(flt :f64 (fabs :f64 ,q) #x3810000000000000)
                                                          `(flt :f64 #x47FFFFFFE0000000 (fabs :f64 ,q))
                                                          `(fle :f64 ,q ,wz) `(feq :f64 ,wz (fneg :f64 ,q)))
                                           collect (list e (fexact-single-read e)))
                              collect (let ((e `(fzero-p :f64 (fabs :f64 ,q))))
                                        (list `(b2i ,e) (let ((r (fexact-single-read e))) (and r `(b2i ,r)))))))))))))
)
