;;;; fmode.lisp - float modes: where an ISA's floating point weakens or leaves IEEE 754, declared once.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An ISA's float semantics are the primitives of float.lisp with its own rules around them (its NaNs,
;;;; flush to zero, clamping). Those rules stay in the ISA's files, where the interpreter runs them. A
;;;; float mode says the same thing once more, as data: what a solver, a cover or a prover needs to know of
;;;; the rules without reading them back from the code (the maintainer's rule: each ISA describes exactly
;;;; where it weakens or breaks IEEE semantics, and the deviations are part of its description, never a
;;;; hand case of a pair). IEEE 754 is the mode with no key. One ISA may declare several modes (A64's
;;;; FPCR, Alpha's instruction qualifiers): a mode is named, and its keys say what its controls select.
;;;;
;;;; (DEFFLOAT-MODE isa name key value ...), the keys:
;;;;
;;;;   :formats      the formats the mode computes in (:f16 :f32 :f64)
;;;;   :control      the state that selects the mode's variants: (slot (field pos width) ...)
;;;;   :rounding     the modes it rounds in: a list of core's keywords (:rne :rna :rtz :rup :rdn), with
;;;;                 :field (pos width) and :codes, the keyword of each value of the field, where a
;;;;                 control selects it; or one keyword, a mode fixed (PS2 VU :rtz)
;;;;   :nan-rule     which NaN an operation on NaNs gives: :first-operand (the first NaN operand quieted),
;;;;                 :snan-first (the first signalling NaN quieted, else the first quiet NaN), :default
;;;;                 (always the default NaN), :none (no NaN: :inf-nan :clamp-max)
;;;;   :default-nan  the NaN an invalid operation gives, by format: ((:f32 . bits) (:f64 . bits));
;;;;                 :core where it is float.lisp's (FDEFAULT-NAN: sign 0, the quiet bit only)
;;;;   :dn           where a control replaces every NaN result by the default NaN: (field pos)
;;;;   :snan         how a signalling NaN operand is taken: :quieted (its quiet bit set, invalid raised)
;;;;   :daz          a subnormal operand read as a zero of its sign: nil (never), t (always), or the
;;;;                 control's field (pos) that selects it; :daz-flag, the sticky flag it sets, if any
;;;;   :ftz          a subnormal result written as a zero of its sign: nil, t or (pos); :ftz-tiny
;;;;                 :before or :after rounding (the tininess it tests)
;;;;   :tininess     :before or :after rounding, for the underflow flag
;;;;   :exceptions   the flags: (:slot slot :sticky ((flag bit) ...)) with flag one of :invalid :divzero
;;;;                 :overflow :underflow :inexact :denormal; :traps nil where none is ever taken
;;;;   :inf-nan      :ieee, or :clamp-max (no infinity or NaN: the largest finite value instead)
;;;;   :denormals    :ieee or :none
;;;;   :fused        t where the mode has a fused multiply-add
;;;;   :fma-nan-order the NaN rule's operand order in a fused multiply-add A*B + C: a list of :addend,
;;;;                 :first, :second (A64: (:addend :first :second)); without it, :first :second :addend
;;;;   :fma-qnan-addend-invalid   t where a quiet NaN addend with infinity times zero gives the default NaN
;;;;
;;;; Keys a mode of one family needs and others do not:
;;;;
;;;;   :rounding-except   ((primitive . mode) ...): the operations that round otherwise (the EE FPU's quotient
;;;;                      and root, to nearest)
;;;;   :invalid-result    what an invalid operation gives where the mode has no NaN: :magnitude (the
;;;;                      operation on the operands' magnitudes, the EE's root of a negative number)
;;;;   :nan-rule          also :last-operand (the last NaN operand's: the Alpha's Fb before Fa)
;;;;   :snan              also :trap (an invalid operation trap, the Alpha without /S)
;;;;   :daz-otherwise     what a denormal operand is where :daz does not hold (:trap: the Alpha)
;;;;   :ftz-sign          :positive where a flushed result is +0 whatever its sign (the Alpha's true zero)
;;;;   :underflow, :inexact   :trap or :zero / nil: what those exceptions do in the mode (Alpha's /U, /I)
;;;;   :exceptions        also :last (the flags of the last operation, beside the sticky ones: FCR31) and
;;;;                      :per-lane (a vector unit's per-lane flags: the VUs' MAC)
;;;;
;;;; FLOAT-MODE gives a mode's keys; FLOAT-MODE-KEY one of them. Nothing in the kit reads a mode at run
;;;; time: isel reads them when it searches (src/isel/fnan.lisp: a guest's NaN rule on a host's).

(in-package :core)

(defvar *float-modes* nil
  "((isa name . keys) ...): every DEFFLOAT-MODE, the latest first")

(defmacro deffloat-mode (isa name &rest keys)
  "ISA's float mode NAME (a keyword) with KEYS (the header): data, read by isel"
  `(progn
     (setq *float-modes* (cons (list* ',isa ',name ',keys)
                               (remove-if (lambda (m) (and (eq (first m) ',isa) (eq (second m) ',name)))
                                          *float-modes*)))
     ',name))

(defun float-mode (isa &optional name)
  "the keys of ISA's float mode NAME, or of its first declared mode without NAME; nil for none (IEEE 754)"
  (let ((m (find-if (lambda (m) (and (eq (first m) isa) (or (null name) (eq (second m) name))))
                    (reverse *float-modes*))))
    (cddr m)))

(defun float-mode-key (isa key &optional name)
  "KEY of ISA's float mode NAME (FLOAT-MODE)"
  (getf (float-mode isa name) key))

(defun float-mode-default-nan (isa fmt &optional name)
  "the bits of the NaN ISA's mode gives for an invalid operation in FMT, or nil where it declares none"
  (let ((d (float-mode-key isa :default-nan name)))
    (cond ((eq d :core) (ieee-dnan (float-desc fmt)))
          ((consp d) (cdr (assoc fmt d)))
          (t nil))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *grv-float-model* :exact "the build's float model: :exact or :unsafe (XSPE_FLOAT_MODEL)")

  (defun fp-fmt-bits (fmt)
    "FMT's (magnitude-mask infinity quiet-bit) as integers for :f32 or :f64"
    (ecase fmt
      (:f32 (list #x7FFFFFFF #x7F800000 #x00400000))
      (:f64 (list #x7FFFFFFFFFFFFFFF #x7FF0000000000000 #x0008000000000000))))

  (defun fp-and-parts (x)
    "conjuncts of X, whether written as (and ...) or IF-FORMS' (if p q nil)"
    (cond ((and (consp x) (eq (car x) 'and) (cdr x))
           (mapcan #'fp-and-parts (cdr x)))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4) (null (fourth x)))
           (cons (second x) (if (eq (third x) t) nil (fp-and-parts (third x)))))
          (t (list x))))

  (defun fp-or-parts (x)
    "disjuncts of X, whether written as (or ...) or IF-FORMS' (if p t/p q)"
    (cond ((and (consp x) (eq (car x) 'or) (cdr x))
           (mapcan #'fp-or-parts (cdr x)))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4)
                (or (eq (third x) t) (equal (third x) (second x))))
           (append (fp-or-parts (second x)) (when (fourth x) (fp-or-parts (fourth x)))))
          (t (list x))))

  (defun fp-not-arg (x)
    "the negated test when X is (not P) or (if P nil t), else nil"
    (cond ((and (consp x) (eq (car x) 'not) (= (length x) 2)) (second x))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4) (null (third x)) (eq (fourth x) t))
           (second x))
          (t nil)))

  (defun fp-nan-disjunction-ops (x &optional (pred 'fnan-p))
    "when X is a disjunction of (PRED FMT OP) in one format FMT, return (values ops fmt); else nil"
    (let ((parts (fp-or-parts x)) (fmt nil) (ops nil))
      (when (and parts
                 (every (lambda (p)
                          (and (consp p) (eq (car p) pred) (= (length p) 3)
                               (member (second p) '(:f32 :f64))
                               (or (null fmt) (eq fmt (second p)))
                               (progn (setq fmt (second p)) (push (third p) ops) t)))
                        parts))
        (values (nreverse ops) fmt))))

  (defun fp-fma-qnan-addend-inf0-p (cond fmt a b c)
    "does COND test (fnan-p FMT C) & (not (fsnan-p FMT C)) & inf*0(A, B)?"
    (let ((parts (fp-and-parts cond)))
      (flet ((pair-p (x p1 p2)
               (let ((cs (fp-and-parts x)))
                 (and (= (length cs) 2)
                      (or (and (equal (first cs) p1) (equal (second cs) p2))
                          (and (equal (first cs) p2) (equal (second cs) p1)))))))
        (when (= (length parts) 3)
          (let ((has-nan (find `(fnan-p ,fmt ,c) parts :test #'equal))
                (has-not-snan (find-if (lambda (p) (equal (fp-not-arg p) `(fsnan-p ,fmt ,c))) parts)))
            (when (and has-nan has-not-snan)
              (let ((rest (find-if (lambda (p) (and (not (eq p has-nan)) (not (eq p has-not-snan)))) parts)))
                (when rest
                  (let ((disj (fp-or-parts rest)))
                    (and (= (length disj) 2)
                         (or (and (pair-p (first disj) `(finf-p ,fmt ,a) `(fzero-p ,fmt ,b))
                                  (pair-p (second disj) `(fzero-p ,fmt ,a) `(finf-p ,fmt ,b)))
                             (and (pair-p (first disj) `(fzero-p ,fmt ,a) `(finf-p ,fmt ,b))
                                  (pair-p (second disj) `(finf-p ,fmt ,a) `(fzero-p ,fmt ,b))))))))))))))

  (defun fp-snan-first-repair-form (fmt ops x ind q &optional lane)
    "arch-neutral :snan-first NaN repair of OPS from exact value X, indefinite NaN IND, and default NaN Q.
     LANE true uses signed lane compares over values below 2^(w-1)."
    (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
      (let* ((w (if (eq fmt :f32) 32 64))
             (gt (lambda (m c) (if lane `(> (sext ,w ,m) (sext ,w ,c)) `(> ,m ,c))))
             (v `(if (= ,x ,ind)
                     ,(reduce (lambda (o rest) `(if (= ,o ,ind) ,x ,rest)) ops :from-end t :initial-value q)
                     ,x)))
        (if (second ops)
            (let ((a (first ops)) (b (second ops)))
              `(if (if ,(funcall gt `(logand ,a ,mag) (1- (logior inf quiet)))
                       (if ,(funcall gt `(logand ,b ,mag) inf)
                           ,(if lane
                                `(> (sext ,w ,(logior inf quiet)) (sext ,w (logand ,b ,mag)))
                                `(< (logand ,b ,mag) ,(logior inf quiet)))
                           nil)
                       nil)
                   (logior ,b ,quiet)
                   ,v))
            v))))

  (defun fp-unwrap-abs-if (expr &optional lane-w)
    "When EXPR is (if TEST (wrap k A) (wrap k B)) or (wrap k (if TEST A B)) with k = 31 (:f32) or 63 (:f64),
     return (values inner k mag); else nil."
    (flet ((valid-k (k)
             (and (member k '(31 63)) (or (null lane-w) (= lane-w (1+ k))))))
      (cond ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                  (consp (third expr)) (eq (car (third expr)) 'wrap) (= (length (third expr)) 3)
                  (consp (fourth expr)) (eq (car (fourth expr)) 'wrap) (= (length (fourth expr)) 3)
                  (eql (second (third expr)) (second (fourth expr)))
                  (valid-k (second (third expr))))
             (let ((k (second (third expr))))
               (values `(if ,(second expr) ,(third (third expr)) ,(third (fourth expr))) k (1- (ash 1 k)))))
            ((and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (valid-k (second expr))
                  (consp (third expr)) (eq (car (third expr)) 'if) (= (length (third expr)) 4))
             (let ((k (second expr)))
               (values (third expr) k (1- (ash 1 k))))))))

  (defun fp-round-away-form (expr &optional lane-w)
    "Bit-exact arch-neutral IEEE 754 roundToIntegralTiesToAway (:rna) for :f32/:f64 using only :rtz and :rup.
     Matches (fround-int FMT :rna A) or its NaN-quieted form (optionally wrapped in (wrap W ...)).
     Proof: for non-NaN magnitude y = |A| >= 1, t = trunc(y) and c = ceil(y) share exponent binade or
     c = t + 2^s exactly in raw bit patterns, so y - t < c - y iff frac(y) < 0.5 (no overflow, < 2^(w-1))."
    (let* ((wrapped (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (member (second expr) '(32 64))))
           (ow (and wrapped (second expr)))
           (e (if wrapped (third expr) expr))
           (fmt nil) (a nil) (quiet-nan nil))
      (cond ((and (consp e) (eq (car e) 'fround-int) (= (length e) 4)
                  (member (second e) '(:f32 :f64)) (eq (third e) :rna))
             (setq fmt (second e) a (fourth e) quiet-nan nil))
            ((and (consp e) (eq (car e) 'if) (= (length e) 4)
                  (consp (second e)) (eq (car (second e)) 'fnan-p) (= (length (second e)) 3)
                  (member (second (second e)) '(:f32 :f64))
                  (consp (third e)) (eq (car (third e)) 'fquiet) (= (length (third e)) 3)
                  (eq (second (third e)) (second (second e)))
                  (equal (third (third e)) (third (second e)))
                  (let* ((f4 (fourth e))
                         (fw (if (and (consp f4) (eq (car f4) 'wrap) (= (length f4) 3)
                                      (eql (second f4) (if (eq (second (second e)) :f32) 32 64)))
                                 (third f4) f4)))
                    (and (consp fw) (eq (car fw) 'fround-int) (= (length fw) 4)
                         (eq (second fw) (second (second e))) (eq (third fw) :rna)
                         (equal (fourth fw) (third (second e))))))
             (setq fmt (second (second e)) a (third (second e)) quiet-nan t)))
      (when fmt
        (let ((w (if (eq fmt :f32) 32 64)))
          (when (and (or (null ow) (= ow w)) (or (null lane-w) (= lane-w w)))
            (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
              (let* ((sign (ash 1 (1- w)))
                     (dnan (logior inf quiet))
                     (half (if (= w 32) #x3F000000 #x3FE0000000000000))
                     (one (if (= w 32) #x3F800000 #x3FF0000000000000))
                     (y `(logand ,a ,mag))
                     (t0 `(fround-int ,fmt :rtz ,y))
                     (c0 `(fround-int ,fmt :rup ,y))
                     (dlo `(wrap ,w (- ,y ,t0)))
                     (dhi `(wrap ,w (- ,c0 ,y)))
                     (nan-val (if quiet-nan `(logior ,a ,quiet) dnan))
                     (res (if lane-w
                              (flet ((gt (p q) `(> (sext ,w ,p) (sext ,w ,q))))
                                `(if ,(gt y inf)
                                     ,nan-val
                                     (logior (logand ,a ,sign)
                                             (if ,(gt one y)
                                                 (if ,(gt half y) 0 ,one)
                                                 (if ,(gt dhi dlo) ,t0 ,c0)))))
                              `(if (> ,y ,inf)
                                   ,nan-val
                                   (logior (logand ,a ,sign)
                                           (if (< ,y ,one)
                                               (if (< ,y ,half) 0 ,one)
                                               (if (< ,dlo ,dhi) ,t0 ,c0)))))))
                (list (if wrapped `(wrap ,ow ,res) res)))))))))

  (defun fp-cvt-rna-form (expr &optional lane-w)
    "Arch-neutral IEEE 754 :rna float-to-integer conversion as :rtz of (fround-int FMT :rna A)."
    (let* ((wrapped (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr))))
           (ow (and wrapped (second expr)))
           (c (if wrapped (third expr) expr)))
      (when (and (consp c) (eq (car c) 'fcvt-to-int) (= (length c) 6)
                 (member (second c) '(:f32 :f64)) (eq (third c) :rna)
                 (integerp (fifth c)) (integerp (sixth c)))
        (let ((w (if (eq (second c) :f32) 32 64)))
          (when (or (null lane-w) (= lane-w w))
            (let ((r `(fcvt-to-int ,(second c) :rtz (fround-int ,(second c) :rna ,(fourth c)) ,(fifth c) ,(sixth c))))
              (list (if wrapped `(wrap ,ow ,r) r))))))))

  (defun fp-bit-class-rewrite (expr fmt lane-w)
    "Rewrite IEEE class predicates (fnan-p/finf-p/fzero-p/fsnan-p/fsubnormal-p/fquiet/fsign/fdefault-nan),
     finfinity constants, and exponent threshold tests in EXPR to flat bit operations (FMT nil: both :f32/:f64)."
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) x)
                       ((multiple-value-bind (hit ok) (gethash x memo)
                          (when ok (return-from walk hit))))
                       (t (let ((res
                                  (cond
                                    ((and (member (car x) '(finfinity finf-p fzero-p fnan-p fsnan-p fsubnormal-p fquiet fsign))
                                          (= (length x) 3) (member (second x) '(:f32 :f64))
                                          (or (null fmt) (eq (second x) fmt)))
                                     (let* ((f (second x))
                                            (w (if (eq f :f32) 32 64))
                                            (fb (if (= w 32) 23 52))
                                            (sign (ash 1 (1- w)))
                                            (a (walk (third x))))
                                       (destructuring-bind (mag inf quiet) (fp-fmt-bits f)
                                         (flet ((gt (p q) (if lane-w `(> (sext ,w ,p) (sext ,w ,q)) `(> ,p ,q)))
                                                (lt (p q) (if lane-w `(> (sext ,w ,q) (sext ,w ,p)) `(< ,p ,q))))
                                           (case (car x)
                                             (finfinity (if (integerp a) (if (= a 0) inf (logior sign inf)) x))
                                             (finf-p `(= (logand ,a ,mag) ,inf))
                                             (fzero-p `(= (logand ,a ,mag) 0))
                                             (fnan-p (gt `(logand ,a ,mag) inf))
                                             (fsnan-p `(if ,(gt `(logand ,a ,mag) inf) ,(lt `(logand ,a ,mag) (logior inf quiet)) nil))
                                             (fsubnormal-p `(if (/= (logand ,a ,mag) 0) ,(lt `(logand ,a ,mag) (ash 1 fb)) nil))
                                             (fquiet `(logior ,a ,quiet))
                                             (fsign `(bit-at ,a ,(1- w))))))))
                                    ((and (eq (car x) 'fdefault-nan) (= (length x) 2) (member (second x) '(:f32 :f64))
                                          (or (null fmt) (eq (second x) fmt)))
                                     (destructuring-bind (mag inf quiet) (fp-fmt-bits (second x))
                                       (declare (ignore mag))
                                       (logior inf quiet)))
                                    ((and fmt (eq (car x) '>) (= (length x) 3) (eql (third x) 1)
                                          (consp (second x)) (eq (car (second x)) 'bit-field) (= (length (second x)) 4)
                                          (eql (third (second x)) (if (eq fmt :f32) 23 52))
                                          (eql (fourth (second x)) (if (eq fmt :f32) 8 11)))
                                     (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
                                       (declare (ignore inf quiet))
                                       (let* ((w (if (eq fmt :f32) 32 64))
                                              (exp1-max (1- (ash 2 (if (= w 32) 23 52))))
                                              (a (walk (second (second x)))))
                                         (if lane-w `(> (sext ,w (logand ,a ,mag)) (sext ,w ,exp1-max)) `(> (logand ,a ,mag) ,exp1-max)))))
                                    ((and fmt (eq (car x) '-) (= (length x) 3))
                                     `(wrap ,(if (eq fmt :f32) 32 64) (- ,(walk (second x)) ,(walk (third x)))))
                                    (t (cons (car x) (mapcar #'walk (cdr x)))))))
                            (setf (gethash x memo) res))))))
        (walk expr))))

  (defun fp-fcvt-overflow-test (to from rm a)
    "Exact IEEE 754 overflow predicate for narrowing (fcvt TO FROM RM A); nil for widening conversions."
    (when (and (eq to :f32) (eq from :f64))
      (let ((mag `(logand ,a #x7FFFFFFFFFFFFFFF)))
        (case rm
          (:rne `(if (< ,mag #x7FF0000000000000) (>= ,mag #x47EFFFFFF0000000) nil))
          (:rtz `(if (< ,mag #x7FF0000000000000) (>= ,mag #x47F0000000000000) nil))
          (:rup `(if (< ,mag #x7FF0000000000000)
                     (if (= (bit-at ,a 63) 0) (> ,mag #x47EFFFFFE0000000) (>= ,mag #x47F0000000000000))
                     nil))
          (:rdn `(if (< ,mag #x7FF0000000000000)
                     (if (/= (bit-at ,a 63) 0) (> ,mag #x47EFFFFFE0000000) (>= ,mag #x47F0000000000000))
                     nil))))))

  (defun fp-fcvt-tiny-before-test (to from a)
    "Exact IEEE 754 tininess-before-rounding predicate (0 < |A| < 2^emin(TO)) for narrowing (fcvt TO FROM RM A);
     nil for widening conversions (which are never tiny)."
    (let ((spec (cond ((and (eq to :f32) (eq from :f64)) '(#x7FFFFFFFFFFFFFFF #x3810000000000000))
                      ((and (eq to :f16) (eq from :f32)) '(#x7FFFFFFF #x38800000))
                      ((and (eq to :f16) (eq from :f64)) '(#x7FFFFFFFFFFFFFFF #x3F10000000000000)))))
      (when spec
        `(if (/= (logand ,a ,(first spec)) 0) (< (logand ,a ,(first spec)) ,(second spec)) nil))))

  (defun fp-unroll-fcvt-vmap (expr)
    "Unroll a constant-index VMAP containing :f32/:f64 fcvt or constant integer table lookups (e.g.
     recip/rsqrt estimates) into scalar lane expressions."
    (let* ((w64 (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 64)))
           (vm (if w64 (third expr) expr)))
      (when (and (consp vm) (eq (car vm) 'vmap) (= (length vm) 4)
                 (member (second vm) '(32 64)) (integerp (fourth vm))
                 (consp (third vm)) (eq (car (third vm)) 'lambda)
                 (consp (second (third vm))) (= (length (second (third vm))) 1))
        (let* ((w (second vm))
               (ivar (first (second (third vm))))
               (body (third (third vm)))
               (idx-vec (fourth vm))
               (seen (make-hash-table :test 'eq))
               (saw-fcvt nil) (saw-nan nil) (saw-tbl nil))
          (labels ((scan (e)
                     (when (and (consp e) (not (eq (car e) 'quote)) (not (gethash e seen)))
                       (setf (gethash e seen) t)
                       (cond ((and (eq (car e) 'fcvt) (= (length e) 5)
                                   (member (second e) '(:f32 :f64)) (member (third e) '(:f32 :f64)))
                              (setq saw-fcvt t))
                             ((and (eq (car e) 'fnan-p) (= (length e) 3) (member (second e) '(:f32 :f64)))
                              (setq saw-nan t))
                             ((and (eq (car e) 'aref) (= (length e) 3)
                                   (symbolp (second e)) (boundp (second e)) (vectorp (symbol-value (second e))))
                              (setq saw-tbl t)))
                       (dolist (c (cdr e)) (scan c)))))
            (when (or (and w64 (= w 32)) (not w64))
              (scan body)
              (when (or saw-fcvt (and saw-nan saw-tbl))
                (labels ((beta-let (e)
                           (cond ((or (atom e) (eq (car e) 'quote)) e)
                                 ((and (member (car e) '(let let*)) (= (length e) 3) (listp (second e)))
                                  (let ((res (third e)))
                                    (dolist (b (if (eq (car e) 'let*) (second e) (reverse (second e))))
                                      (when (and (consp b) (= (length b) 2))
                                        (setq res (subst (beta-let (second b)) (first b) res))))
                                    (beta-let res)))
                                 (t (cons (car e) (mapcar #'beta-let (cdr e)))))))
                  (flet ((lane (k) `(wrap ,w ,(beta-let (subst (ldb (byte w (* k w)) idx-vec) ivar body)))))
                    (cond ((and w64 (= w 32)) (list `(logior ,(lane 0) (ash ,(lane 1) 32))))
                          ((= w 64) (list `(set-lane-le 64 ,(lane 0) 1 ,(lane 1))
                                          `(logior ,(lane 0) (ash ,(lane 1) 64))))
                          ((= w 32)
                           (let ((lo `(logior ,(lane 0) (ash ,(lane 1) 32)))
                                 (hi `(logior ,(lane 2) (ash ,(lane 3) 32))))
                             (list `(set-lane-le 64 ,lo 1 ,hi) `(logior ,lo (ash ,hi 64)))))))))))))))

  (defun fp-scalar-table-alternatives (expr)
    "Arch-neutral scalar decompositions for:
     0. Scalar denormal flush (fdaz/fftz :f32/:f64 X) -> zero-exponent sign-preserve test.
     1. Right rotates of vector register leaves or 4+-addend sums -> wrapped left rotate.
     2. Modular sums of 4+ addends (wrap W (+ a b c d ...)) -> binary modular addition chain.
     3. Constant integer table lookup (logand (aref TBL IDX) 255) (256 or 384 entries) -> 8-bit lane lookup.
     4. Pure bit-op float estimate trees (if (fnan-p FMT X) ...) with no float arithmetic -> flat bit ops."
    (cond
      ((and (consp expr) (member (car expr) '(fdaz fftz)) (= (length expr) 3)
            (member (second expr) '(:f32 :f64)))
       (let ((f64 (eq (second expr) :f64)) (v (third expr)))
         (list `(if (= (logand ,v ,(if f64 #x7FF0000000000000 #x7F800000)) 0)
                    (logand ,v ,(if f64 #x8000000000000000 #x80000000))
                    ,v))))
      ;; 128-bit equality against 0 or (ones 128) lowered to 64-bit lo/hi reduction
      ((and (consp expr) (eq (car expr) 'b2i) (= (length expr) 2)
            (consp (second expr)) (eq (car (second expr)) '=) (= (length (second expr)) 3))
       (let ((lhs (second (second expr))) (rhs (third (second expr))))
         (cond ((eql rhs #xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF)
                (list `(b2i (= (logand (wrap 64 ,lhs) (wrap 64 (ash ,lhs -64))) #xFFFFFFFFFFFFFFFF))))
               ((and (eql rhs 0) (consp lhs) (member (car lhs) '(vmap vsplat set-lane-le)))
                (list `(b2i (= (logior (wrap 64 ,lhs) (wrap 64 (ash ,lhs -64))) 0)))))))
      ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
            (consp (second expr)) (eq (car (second expr)) '=) (= (length (second expr)) 3))
       (let ((lhs (second (second expr))) (rhs (third (second expr))))
         (cond ((eql rhs #xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF)
                (list `(if (= (logand (wrap 64 ,lhs) (wrap 64 (ash ,lhs -64))) #xFFFFFFFFFFFFFFFF)
                           ,(third expr) ,(fourth expr))))
               ((and (eql rhs 0) (consp lhs) (member (car lhs) '(vmap vsplat set-lane-le)))
                (list `(if (= (logior (wrap 64 ,lhs) (wrap 64 (ash ,lhs -64))) 0)
                           ,(third expr) ,(fourth expr)))))))
      ;; Variable-index lane extraction from 128-bit vector -> 64-bit half select + single shift
      ((and (consp expr) (eq (car expr) 'lane-le) (= (length expr) 4)
            (member (second expr) '(8 16 32)) (not (integerp (fourth expr))))
       (let* ((w (second expr)) (vec (third expr)) (idx (fourth expr))
              (half (/ 64 w)) (sh (ecase w (8 3) (16 4) (32 5))))
         (list `(wrap ,w (ash (if (< ,idx ,half) (wrap 64 ,vec) (wrap 64 (ash ,vec -64)))
                              (- (logand (ash ,idx ,sh) 63)))))))
      ((and (consp expr) (eq (car expr) 'rotr) (= (length expr) 4)
            (member (second expr) '(8 16 32 64)) (integerp (fourth expr))
            (consp (third expr))
            (or (eq (car (third expr)) ':rf)
                (and (eq (car (third expr)) '+) (> (length (third expr)) 2))))
       (let ((w (second expr)))
         (list `(rotl ,w (wrap ,w ,(third expr)) ,(mod (- w (fourth expr)) w)))))
      ((and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (member (second expr) '(8 16 32 64))
            (consp (third expr)) (eq (car (third expr)) '+)
            (>= (count-if-not #'integerp (cdr (third expr))) 3))
       (let ((w (second expr)))
         (list (reduce (lambda (a b) `(wrap ,w (+ ,a ,b))) (cdr (third expr))))))
      ((and (consp expr) (eq (car expr) 'logand) (= (length expr) 3) (eql (third expr) 255)
            (consp (second expr)) (eq (car (second expr)) 'aref) (= (length (second expr)) 3)
            (symbolp (second (second expr))) (boundp (second (second expr)))
            (vectorp (symbol-value (second (second expr)))))
       (let* ((tbl (second (second expr)))
              (vec (symbol-value tbl))
              (idx (third (second expr)))
              (b (gensym "B")))
         (cond ((= (length vec) 256)
                (list `(wrap 8 (wrap 64 (vmap 8 (lambda (,b) (logand (aref ,tbl ,b) 255))
                                              (wrap 64 (logand ,idx 255)))))))
               ((= (length vec) 384)
                (list `(if (< ,idx 256)
                           (wrap 8 (wrap 64 (vmap 8 (lambda (,b) (logand (aref ,tbl ,b) 255))
                                                  (wrap 64 (logand ,idx 255)))))
                           (wrap 8 (wrap 64 (vmap 8 (lambda (,b) (logand (aref ,tbl (+ 256 (logand ,b 127))) 255))
                                                  (wrap 64 (logand ,idx 127)))))))))))
      ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
            (consp (second expr)) (eq (car (second expr)) 'fnan-p) (= (length (second expr)) 3)
            (member (second (second expr)) '(:f32 :f64)))
       (let ((seen (make-hash-table :test 'eq))
             (saw-tbl nil) (saw-fop nil) (saw-class nil))
         (labels ((scan (e)
                    (when (and (consp e) (not (eq (car e) 'quote)) (not (gethash e seen)))
                      (setf (gethash e seen) t)
                      (cond ((and (eq (car e) 'aref) (= (length e) 3)
                                  (symbolp (second e)) (boundp (second e)) (vectorp (symbol-value (second e))))
                             (setq saw-tbl t))
                            ((member (car e) '(fadd fsub fmul fdiv fsqrt ffma fcvt fcvt-to-int int-to-f fround-int fflags))
                             (setq saw-fop t))
                            ((and (member (car e) '(finf-p fzero-p finfinity fsign))
                                  (= (length e) 3) (member (second e) '(:f32 :f64)))
                             (setq saw-class t)))
                      (dolist (c (cdr e)) (scan c)))))
           (scan expr)
           (when (or saw-tbl (and saw-class (not saw-fop)))
             (list (fp-bit-class-rewrite expr nil nil))))))))

  (defun fp-fcvt-alternatives (expr fcvt-fn)
    "Rewrite a guest float-format conversion (if (fnan-p FROM X) NAN-BRANCH TAIL) containing (fcvt TO FROM RM X)
     using host exact conversion FCVT-FN (TO FROM RM X -> host form with NaN payload conversion)."
    (let ((unr (fp-unroll-fcvt-vmap expr)))
      (when unr (return-from fp-fcvt-alternatives unr)))
    (let* ((wrapped (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr))))
           (ow (and wrapped (second expr)))
           (inner (if wrapped (third expr) expr)))
      (when (and (consp inner) (eq (car inner) 'fcvt) (= (length inner) 5)
                 (member (second inner) '(:f32 :f64)) (member (third inner) '(:f32 :f64))
                 (keywordp (fourth inner)))
        (let ((h (funcall fcvt-fn (second inner) (third inner) (fourth inner) (fifth inner))))
          (when h
            (let ((res `(if ,(fp-bit-class-rewrite `(fnan-p ,(third inner) ,(fifth inner)) nil nil)
                            ,(fp-bit-class-rewrite `(fdefault-nan ,(second inner)) nil nil)
                            ,h)))
              (return-from fp-fcvt-alternatives (list (if wrapped `(wrap ,ow ,res) res)))))))
      (when (and (consp inner) (eq (car inner) 'if) (= (length inner) 4)
                 (consp (second inner)) (eq (car (second inner)) 'fnan-p) (= (length (second inner)) 3)
                 (member (second (second inner)) '(:f32 :f64)))
        (let* ((from (second (second inner)))
               (x (third (second inner)))
               (nan-branch (third inner))
               (tail (fourth inner))
               (seen (make-hash-table :test 'eq))
               (found nil))
          (labels ((find-fcvt (e)
                     (when (and (consp e) (not (eq (car e) 'quote)) (null found) (not (gethash e seen)))
                       (setf (gethash e seen) t)
                       (if (and (eq (car e) 'fcvt) (= (length e) 5) (member (second e) '(:f32 :f64))
                                (eq (third e) from) (keywordp (fourth e)) (equal (fifth e) x))
                           (setq found e)
                           (dolist (c (cdr e)) (find-fcvt c))))))
            (find-fcvt tail))
          (when found
            (let* ((to (second found))
                   (rm (fourth found))
                   (h (funcall fcvt-fn to from rm x)))
              (when h
                (let ((smemo (make-hash-table :test 'eq)))
                  (labels ((subst-fcvt (e)
                             (cond ((equal e found) h)
                                   ((or (atom e) (eq (car e) 'quote)) e)
                                   ((multiple-value-bind (hit ok) (gethash e smemo)
                                      (when ok (return-from subst-fcvt hit))))
                                   (t (setf (gethash e smemo) (cons (car e) (mapcar #'subst-fcvt (cdr e))))))))
                    (let* ((new-tail (subst-fcvt (fp-bit-class-rewrite tail nil nil)))
                           (new-test (fp-bit-class-rewrite (second inner) nil nil))
                           (new-nan (fp-bit-class-rewrite nan-branch nil nil))
                           (res (if (equal tail found)
                                    (if (and (consp nan-branch) (eq (car nan-branch) 'logior))
                                        h
                                        `(if ,new-test ,new-nan ,h))
                                    `(if ,new-test ,new-nan ,new-tail))))
                      (list (if wrapped `(wrap ,ow ,res) res))))))))))))

  (defun fp-guarded-nan-tree (expr fmt a b exact-fn &optional lane-w)
    "Rewrite a 2-operand :snan-first guarded float decision tree (if NAN-TEST NAN-BRANCH BODY) whose BODY is
     a nested IF tree ending in IEEE fadd/fsub/fmul/fdiv/ffma leaves (e.g. extended mul, recip/rsqrt step).
     Replaces NaN selection with flat :snan-first bit ops and each float leaf via EXACT-FN. Returns list or nil."
    (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
               (consp (fourth expr)) (eq (car (fourth expr)) 'if))
      (destructuring-bind (mag inf quiet) (fp-fmt-bits fmt)
        (let ((w (if (eq fmt :f32) 32 64)) (changed nil) (ok t))
          (labels ((gt (p q) (if lane-w `(> (sext ,w ,p) (sext ,w ,q)) `(> ,p ,q)))
                   (nanb (v) (gt `(logand ,v ,mag) inf))
                   (snanb (v)
                     `(if ,(gt `(logand ,v ,mag) inf)
                          ,(if lane-w
                               `(> (sext ,w ,(logior inf quiet)) (sext ,w (logand ,v ,mag)))
                               `(< (logand ,v ,mag) ,(logior inf quiet)))
                          nil))
                   (rw-leaf (x)
                     (let* ((wr (and (consp x) (eq (car x) 'wrap) (= (length x) 3) (eql (second x) w)))
                            (inner (if wr (third x) x)))
                       (cond ((and (consp inner) (eq (car inner) 'if) (= (length inner) 4))
                              `(if ,(fp-bit-class-rewrite (second inner) fmt lane-w)
                                   ,(rw-leaf (third inner))
                                   ,(rw-leaf (fourth inner))))
                             ((and (consp inner) (member (car inner) '(fadd fsub fmul fdiv ffma))
                                   (eq (second inner) fmt) (keywordp (third inner)))
                              (let* ((args (mapcar (lambda (arg) (fp-bit-class-rewrite arg fmt lane-w)) (cdddr inner)))
                                     (inst (funcall exact-fn (list* (car inner) (second inner) (third inner) args))))
                                (if inst (progn (setq changed t) inst) (progn (setq ok nil) inner))))
                             (t (fp-bit-class-rewrite inner fmt lane-w))))))
            (let ((new-body (rw-leaf (fourth expr))))
              (when (and ok changed)
                (list `(if (if ,(nanb a) t ,(nanb b))
                           (if ,(snanb a) (logior ,a ,quiet)
                               (if ,(snanb b) (logior ,b ,quiet)
                                   (if ,(nanb a) (logior ,a ,quiet) (logior ,b ,quiet))))
                           ,new-body)))))))))

  (defun pack-byte-chunk-16 (vec offset)
    "Pack 16 bytes from VEC starting at OFFSET (zero-padded past length) into a 128-bit little-endian integer."
    (let ((n (length vec)) (v 0))
      (dotimes (i 16 v)
        (let ((idx (+ offset i)))
          (when (< idx n)
            (setq v (logior v (ash (logand (aref vec idx) 255) (* 8 i)))))))))

  (defun const-byte-table-lookup-form (vec x)
    "Lower an 8-bit lane lookup (aref VEC X) over a constant byte table (length <= 256, entries 0..255)
     into 16-byte masked chunked lookups (saturating-add + 16-byte lane-lookup + bitwise-or)."
    (let ((n (length vec)))
      (when (and (<= 1 n 256) (every (lambda (b) (and (integerp b) (<= 0 b 255))) vec))
        (let* ((nchunks (ceiling n 16))
               (chunks (loop for j below nchunks
                             for tbl = (pack-byte-chunk-16 vec (* 16 j))
                             for d = (if (= j 0) x `(wrap 8 (- ,x ,(* 16 j))))
                             for c = `(wrap 8 (saturate 0 255 (+ ,d 112)))
                             collect `(if (= (logand ,c 128) 128) 0 (lane-le 8 ,tbl (logand ,c 15))))))
          (list (if (= nchunks 1) (first chunks) (reduce (lambda (a b) `(logior ,a ,b)) chunks)))))))

  (defun byte-table-lookup-form (expr lane-w)
    "Arch-neutral lane decompositions:
     1. Variable-count lane rotate (rotl W X Y) -> shift-left OR shift-right (branchless, exact at y=0).
     2. 8-bit variable arithmetic right shift -> sign-biased logical right shifts.
     3. 32-bit NaN-guarded lane fmax/fmin -> ordered float min/max or comparisons with signed-zero tie-break.
     4. Nested 16-byte lane-le lookups / constant byte tables (aref TBL X) -> saturating-add chunked lookups."
    (when (consp expr)
      (let* ((wr (and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) lane-w)))
             (uw (if wr (third expr) expr)))
        ;; Variable-count lane rotate
        (when (and (member lane-w '(8 16 32 64)) (consp uw) (eq (car uw) 'rotl) (= (length uw) 4)
                   (eql (second uw) lane-w) (not (integerp (fourth uw))))
          (let* ((w lane-w) (x (third uw)) (y (fourth uw)) (m (1- w))
                 (k `(logand ,y ,m))
                 (r `(logand (wrap ,w (- ,w ,k)) ,m)))
            (return-from byte-table-lookup-form
              (list `(logior (wrap ,w (ash ,x ,k)) (ash ,x (- ,r)))))))
        ;; 8-bit variable arithmetic right shift: floor((u - 128) / 2^n) = floor(u / 2^n) - (128 / 2^n)
        (when (and (eql lane-w 8) (consp uw) (eq (car uw) 'ash) (= (length uw) 3)
                   (consp (second uw)) (eq (car (second uw)) 'sext) (eql (second (second uw)) 8)
                   (consp (third uw)) (eq (car (third uw)) '-) (= (length (third uw)) 2)
                   (not (integerp (second (third uw)))))
          (let ((x (third (second uw))) (n (second (third uw))))
            (when (and (consp n)
                       (or (and (eq (car n) 'bit-field) (eql (third n) 0) (eql (fourth n) 3))
                           (and (eq (car n) 'logand) (eql (third n) 7))))
              (return-from byte-table-lookup-form
                (list `(wrap 8 (- (ash (logxor ,x 128) (- ,n)) (ash 128 (- ,n)))))))))
        ;; 32-bit shifted negated float comparison bit: (ash (- 1 (fle/flt/feq/funord :f32 a b)) k) -> masked select
        (when (and (eql lane-w 32) (consp uw) (eq (car uw) 'ash) (= (length uw) 3)
                   (integerp (third uw)) (<= 0 (third uw) 31)
                   (consp (second uw)) (eq (car (second uw)) '-) (= (length (second uw)) 3)
                   (eql (second (second uw)) 1)
                   (consp (third (second uw))) (member (car (third (second uw))) '(fle flt feq funord))
                   (= (length (third (second uw))) 4) (eq (second (third (second uw))) :f32))
          (let ((cmp (third (second uw))) (k (third uw)))
            (return-from byte-table-lookup-form
              (list `(logand (if (= ,cmp 1) 0 #xFFFFFFFF) ,(ash 1 k))))))
        ;; 32-bit NaN-guarded lane fmax / fmin
        (when (and (eql lane-w 32) (eq (car expr) 'if) (= (length expr) 4)
                   (consp (second expr)) (eq (car (second expr)) 'or) (= (length (second expr)) 3))
          (let* ((tail (fourth expr))
                 (tail (if (and (consp tail) (eq (car tail) 'wrap) (eql (second tail) 32)) (third tail) tail))
                 (flush (and (consp tail) (eq (car tail) 'fftz) (eq (second tail) :f32)))
                 (op (if flush (third tail) tail)))
            (when (and (consp op) (member (car op) '(fmax fmin)) (= (length op) 4) (eq (second op) :f32))
              (let* ((a (third op)) (b (fourth op))
                     (is-max (eq (car op) 'fmax))
                     (comb (if is-max 'logand 'logior))
                     (test-rw (fp-bit-class-rewrite (second expr) :f32 32))
                     (nan-rw (fp-bit-class-rewrite (third expr) :f32 32))
                     (core1 (if is-max
                                `(logand (if (= (flt :f32 ,b ,a) 1) ,a ,b) (if (= (flt :f32 ,a ,b) 1) ,b ,a))
                                `(logior (if (= (flt :f32 ,a ,b) 1) ,a ,b) (if (= (flt :f32 ,b ,a) 1) ,b ,a))))
                     (core2 (if is-max
                                `(if (= (flt :f32 ,b ,a) 1) ,a (if (= (flt :f32 ,a ,b) 1) ,b (,comb ,a ,b)))
                                `(if (= (flt :f32 ,a ,b) 1) ,a (if (= (flt :f32 ,b ,a) 1) ,b (,comb ,a ,b))))))
                (flet ((wrap-flush (v) (if flush `(fftz :f32 ,v) v)))
                  (return-from byte-table-lookup-form
                    (list `(if ,test-rw ,nan-rw ,(wrap-flush core1))
                          `(if ,test-rw ,nan-rw ,(wrap-flush core2)))))))))))
    (when (and (eql lane-w 8) (consp expr))
      (let* ((uw (if (and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 8)) (third expr) expr)))
        (when (and (consp uw) (eq (car uw) 'aref) (= (length uw) 3)
                   (symbolp (second uw)) (boundp (second uw)) (vectorp (symbol-value (second uw))))
          (let ((alt (const-byte-table-lookup-form (symbol-value (second uw)) (third uw))))
            (when alt (return-from byte-table-lookup-form alt)))))
      (when (and (eq (car expr) 'if) (= (length expr) 4))
        (let ((x nil) (tbls nil) (cur expr) (k 0))
          (loop while (and (consp cur) (eq (car cur) 'if) (= (length cur) 4) (< k 16))
                do (let ((test (second cur)) (then (third cur)))
                     (if (and (consp test) (eq (car test) '<) (= (length test) 3)
                              (eql (third test) (* 16 (1+ k)))
                              (or (null x) (equal (second test) x))
                              (consp then) (eq (car then) 'lane-le) (= (length then) 4)
                              (eql (second then) 8)
                              (let ((idx (fourth then)))
                                (or (equal idx `(logand ,(second test) 15))
                                    (equal idx `(wrap 4 ,(second test))))))
                         (progn (setq x (second test))
                                (push (third then) tbls)
                                (setq cur (fourth cur))
                                (incf k))
                         (return))))
          (when (and (> k 0) (<= k 8))
            (let* ((tbls (nreverse tbls))
                   (chunks (loop for tbl in tbls for j from 0
                                 for d = (if (= j 0) x `(wrap 8 (- ,x ,(* 16 j))))
                                 for c = `(wrap 8 (saturate 0 255 (+ ,d 112)))
                                 collect `(if (= (logand ,c 128) 128) 0 (lane-le 8 ,tbl (logand ,c 15)))))
                   (res (if (= k 1) (first chunks) (reduce (lambda (a b) `(logior ,a ,b)) chunks))))
              (if (eql cur 0)
                  (list res)
                  (let* ((m `(wrap 8 (saturate 0 255 (+ ,x ,(- 128 (* 16 k))))))
                         (mask `(if (> (sext 8 0) (sext 8 ,m)) 255 0)))
                    (list `(logior ,res (logand ,mask ,cur)))))))))))

  (defun byte-table-chunks (table)
    "List of (chunk-index . 128-bit-packed-bytes) for each non-zero 16-byte chunk of 256-entry byte TABLE."
    (let ((v (if (vectorp table) table (coerce table 'vector))))
      (loop for j below (ceiling (length v) 16)
            for packed = (pack-byte-chunk-16 v (* 16 j))
            unless (zerop packed) collect (cons j packed))))

  (defun vec-byte-perm-form (s indices)
    "Express a 16-byte constant permutation of 128-bit vector S (INDICES a list of 16 byte indices 0..15)
     as a masked 8-bit lane lookup."
    (let ((ctrl 0) (cvar (gensym "C")))
      (loop for idx in indices for i from 0
            do (setq ctrl (logior ctrl (ash (logand idx 15) (* 8 i)))))
      `(vmap 8 (lambda (,cvar) (if (= (logand ,cvar 128) 128) 0 (lane-le 8 ,s (logand ,cvar 15)))) ,ctrl)))

  (defun vec-crypto-table-alternatives (expr)
    "Arch-neutral 128-bit vector decompositions for:
     0. Constant-index :f32/:f64 conversion and table-estimate lane map unrolling.
     1. Byte-permuted constant table lookups (e.g. ShiftRows + S-box) -> unary 8-bit table map of permute.
     2. Column-mixed GF(2^8) xtime maps (MixColumns: 2*(a0^a1) ^ a1 ^ a2 ^ a3).
     3. 32-bit lane 256/384-entry constant table lookups -> 8-bit byte-table map."
    (let ((unr (fp-unroll-fcvt-vmap expr)))
      (when unr (return-from vec-crypto-table-alternatives unr)))
    (let* ((w64 (and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 64)))
           (e (if w64 (third expr) expr)))
      (flet ((wrap-out (r) (if w64 `(wrap 64 ,r) r)))
        (cond
          ;; Variable-index lane insertion (set-lane-le W VEC IDX VAL) -> masked lane-index blend
          ((and (consp e) (eq (car e) 'set-lane-le) (= (length e) 5)
                (member (second e) '(8 16 32)) (not (integerp (fourth e))))
           (let* ((w (second e)) (vec (third e)) (idx (fourth e)) (val (fifth e))
                  (n (/ 128 w)) (kconst 0) (ov (gensym "O")) (kv (gensym "K")))
             (dotimes (i n) (setq kconst (logior kconst (ash i (* i w)))))
             (list (wrap-out `(vmap ,w (lambda (,ov ,kv) (if (= ,kv ,idx) ,val ,ov)) ,vec ,kconst)))))
          ;; 8-bit variable-count lane rotate -> byte shift-left OR byte shift-right
          ((and (consp e) (eq (car e) 'vmap) (= (length e) 5) (eql (second e) 8)
                (consp (third e)) (eq (car (third e)) 'lambda) (= (length (second (third e))) 2)
                (let* ((ps (second (third e))) (b (third (third e)))
                       (b (if (and (consp b) (eq (car b) 'wrap) (eql (second b) 8)) (third b) b)))
                  (and (consp b) (eq (car b) 'rotl) (= (length b) 4) (eql (second b) 8)
                       (eq (third b) (first ps)) (eq (fourth b) (second ps)))))
           (let ((a (fourth e)) (b (fifth e)) (x (gensym "X")) (y (gensym "Y")))
             (list (wrap-out
                    `(logior (vmap 8 (lambda (,x ,y) (wrap 8 (ash ,x (bit-field ,y 0 3)))) ,a ,b)
                             (vmap 8 (lambda (,x ,y) (ash ,x (- (bit-field ,y 0 3))))
                                   ,a (vmap 8 (lambda (,y) (wrap 8 (- 8 (bit-field ,y 0 3)))) ,b)))))))
          ;; 8-bit variable-count arithmetic right shift -> sign-biased logical right shifts
          ((and (consp e) (eq (car e) 'vmap) (= (length e) 5) (eql (second e) 8)
                (consp (third e)) (eq (car (third e)) 'lambda) (= (length (second (third e))) 2)
                (let* ((ps (second (third e))) (b (third (third e)))
                       (b (if (and (consp b) (eq (car b) 'wrap) (eql (second b) 8)) (third b) b)))
                  (and (consp b) (eq (car b) 'ash) (= (length b) 3)
                       (equal (second b) `(sext 8 ,(first ps)))
                       (equal (third b) `(- (bit-field ,(second ps) 0 3))))))
           (let ((a (fourth e)) (b (fifth e)) (x (gensym "X")) (y (gensym "Y")) (u (gensym "U")) (v (gensym "V")))
             (list (wrap-out
                    `(vmap 8 (lambda (,u ,v) (wrap 8 (- ,u ,v)))
                           (vmap 8 (lambda (,x ,y) (ash ,x (- (bit-field ,y 0 3))))
                                 (vmap 8 (lambda (,x) (logxor ,x 128)) ,a) ,b)
                           (vmap 8 (lambda (,y)
                                     (if (= (logand (logand ,y 7) 128) 128)
                                         0
                                         (lane-le 8 #x0102040810204080 (logand (logand ,y 7) 15))))
                                 ,b))))))
          ;; 8-bit index-driven vmap: ShiftRows+S-box or MixColumns
          ((and (consp e) (eq (car e) 'vmap) (= (length e) 4) (eql (second e) 8)
                (consp (third e)) (eq (car (third e)) 'lambda)
                (consp (second (third e))) (= (length (second (third e))) 1)
                (eql (fourth e) #x0F0E0D0C0B0A09080706050403020100))
           (let* ((ivar (first (second (third e))))
                  (raw (third (third e)))
                  (body (if (and (consp raw) (eq (car raw) 'wrap) (= (length raw) 3) (eql (second raw) 8))
                            (third raw) raw)))
             (cond
               ((and (consp body) (eq (car body) 'aref) (= (length body) 3)
                     (symbolp (second body)) (boundp (second body)) (vectorp (symbol-value (second body)))
                     (consp (third body)) (eq (car (third body)) 'aes-shift-byte) (= (length (third body)) 4)
                     (eq (third (third body)) ivar) (member (fourth (third body)) '(1 -1)))
                (let* ((tbl (second body))
                       (s (second (third body)))
                       (dir (fourth (third body)))
                       (perm (vec-byte-perm-form s (loop for i below 16
                                                         collect (+ (* 4 (mod (+ (floor i 4) (* dir (mod i 4))) 4))
                                                                    (mod i 4)))))
                       (bvar (gensym "B")))
                  (list (wrap-out `(vmap 8 (lambda (,bvar) (aref ,tbl ,bvar)) ,perm)))))
               ((and (consp body) (eq (car body) 'aes-mix-byte) (= (length body) 4)
                     (eq (third body) ivar) (null (fourth body)))
                (let* ((s (second body))
                       (bvar (gensym "B")))
                  (flet ((col-rot (shift)
                           (vec-byte-perm-form
                            s (loop for i below 16
                                    collect (+ (* 4 (floor i 4)) (mod (+ (mod i 4) shift) 4))))))
                    (let* ((r1 (col-rot 1)) (r2 (col-rot 2)) (r3 (col-rot 3))
                           (m2 `(vmap 8 (lambda (,bvar)
                                          (logxor (wrap 8 (+ ,bvar ,bvar))
                                                  (logand (if (> (sext 8 0) (sext 8 ,bvar)) 255 0) #x1B)))
                                      (logxor ,s ,r1))))
                      (list (wrap-out `(logxor (logxor ,m2 ,r1) (logxor ,r2 ,r3)))))))))))
          ;; 32-bit lane constant table lookup (256/384 entries, hoisted or LET-bound lane reads)
          ((and (consp e) (eq (car e) 'vmap) (= (length e) 4) (eql (second e) 32)
                (consp (third e)) (eq (car (third e)) 'lambda)
                (consp (second (third e))) (= (length (second (third e))) 1))
           (let ((xvar (first (second (third e))))
                 (cur (third (third e)))
                 (src (fourth e)))
             ;; Unwrap nested (wrap 32 ...) and single-binding LET/LET* aliasing (lane-le 32 SRC ivar)
             (loop
               (cond ((and (consp cur) (eq (car cur) 'wrap) (= (length cur) 3) (eql (second cur) 32))
                      (setq cur (third cur)))
                     ((and (consp cur) (member (car cur) '(let let*)) (= (length cur) 3)
                           (consp (second cur)) (= (length (second cur)) 1) (consp (first (second cur))))
                      (let ((v (first (first (second cur)))) (val (second (first (second cur)))))
                        (cond ((and (consp val) (eq (car val) 'lane-le) (= (length val) 4)
                                    (eql (second val) 32) (eq (fourth val) xvar))
                               (setq src (third val) xvar v cur (third cur)))
                              ((eq val xvar)
                               (setq xvar v cur (third cur)))
                              (t (return)))))
                     (t (return))))
             (when (and (consp cur) (eq (car cur) 'if) (= (length cur) 4)
                        (eql (third cur) #xFFFFFFFF)
                        (consp (fourth cur)) (eq (car (fourth cur)) 'ash) (= (length (fourth cur)) 3)
                        (eql (third (fourth cur)) 23)
                        (consp (second (fourth cur))) (eq (car (second (fourth cur))) 'aref)
                        (= (length (second (fourth cur))) 3)
                        (symbolp (second (second (fourth cur))))
                        (boundp (second (second (fourth cur))))
                        (vectorp (symbol-value (second (second (fourth cur))))))
               (let* ((tbl-sym (second (second (fourth cur))))
                      (vec (symbol-value tbl-sym))
                      (idx-e (third (second (fourth cur))))
                      (b (gensym "B")) (xv (gensym "X")) (l0 (gensym "L0")) (l1 (gensym "L1")))
                 (cond
                   ((and (= (length vec) 256)
                         (every (lambda (v) (and (integerp v) (<= 256 v 511))) vec)
                         (or (equal (second cur) `(= (bit-at ,xvar 31) 0))
                             (equal (second cur) `(= (ash ,xvar -31) 0)))
                         (or (equal idx-e `(bit-field ,xvar 23 8))
                             (equal idx-e `(logand (ash ,xvar -23) 255))))
                    (let* ((idx-v `(vmap 32 (lambda (,xv) (logand (ash ,xv -23) 255)) ,src))
                           (lo-v `(vmap 8 (lambda (,b) (logand (aref ,tbl-sym ,b) 255)) ,idx-v)))
                      (list (wrap-out
                             `(vmap 32 (lambda (,xv ,l0)
                                         (if (> (sext 32 0) (sext 32 ,xv))
                                             (wrap 32 (ash (logior 256 (logand ,l0 255)) 23))
                                             #xFFFFFFFF))
                                    ,src ,lo-v)))))
                   ((and (= (length vec) 384)
                         (every (lambda (v) (and (integerp v) (<= 256 v 511))) vec)
                         (or (equal (second cur) `(= (bit-field ,xvar 30 2) 0))
                             (equal (second cur) `(= (ash ,xvar -30) 0)))
                         (let ((ie (if (and (consp idx-e) (eq (car idx-e) 'logand) (eql (third idx-e) 511))
                                       (second idx-e) idx-e)))
                           (and (consp ie) (eq (car ie) '-) (eql (third ie) 128))))
                    (let* ((idx-v `(vmap 32 (lambda (,xv) (logand (ash ,xv -23) 255)) ,src))
                           (lo0-v `(vmap 8 (lambda (,b) (logand (aref ,tbl-sym (logand ,b 127)) 255)) ,idx-v))
                           (lo1-v `(vmap 8 (lambda (,b) (logand (aref ,tbl-sym (+ ,b 128)) 255)) ,idx-v)))
                      (list (wrap-out
                             `(vmap 32 (lambda (,xv ,l0 ,l1)
                                         (if (= (ash ,xv -30) 0)
                                             #xFFFFFFFF
                                             (wrap 32 (ash (logior 256
                                                                   (logand (if (> (sext 32 0) (sext 32 ,xv)) ,l1 ,l0)
                                                                           255))
                                                           23))))
                                    ,src ,lo0-v ,lo1-v))))))))))))))

  (defun fp-lane-fma-rule-form (expr w host-fn)
    "Arch-neutral 32-bit lane FMA / negated-FMA rule (first NaN of A, B, C quieted, default NaN #x7FC00000
     on invalid, optional fftz) lowered via HOST-FN (op fmt mode args -> (values host-x ind)).
     Handles both (ffma :f32 M A C B) and (if (fnan-p :f32 R) R (logxor R #x80000000)) where
     R = (ffma :f32 M A C (logxor B #x80000000))."
    (when (and (= w 32) (consp expr) (eq (car expr) 'if) (= (length expr) 4))
      (destructuring-bind (test nan rest) (cdr expr)
        (let* ((tail (if (and (consp rest) (eq (car rest) 'wrap) (eql (second rest) 32)) (third rest) rest))
               (flush (and (consp tail) (eq (car tail) 'fftz) (eq (second tail) :f32)))
               (body (if flush (third tail) tail))
               (negated nil)
               (op-form body))
          ;; Negated FMA: (if (fnan-p :f32 R) R (logxor R #x80000000))
          (when (and (consp body) (eq (car body) 'if) (= (length body) 4)
                     (consp (second body)) (eq (car (second body)) 'fnan-p) (eq (second (second body)) :f32)
                     (equal (third body) (third (second body)))
                     (consp (fourth body)) (eq (car (fourth body)) 'logxor) (= (length (fourth body)) 3)
                     (or (and (equal (second (fourth body)) (third body)) (eql (third (fourth body)) #x80000000))
                         (and (equal (third (fourth body)) (third body)) (eql (second (fourth body)) #x80000000))))
            (setq negated t op-form (third body)))
          (when (and (consp op-form) (eq (car op-form) 'ffma) (= (length op-form) 6)
                     (eq (second op-form) :f32) (keywordp (third op-form)))
            (destructuring-bind (fmt mode a c raw-b) (cdr op-form)
              (declare (ignore fmt))
              (let ((b (if (and negated (consp raw-b) (eq (car raw-b) 'logxor) (= (length raw-b) 3))
                           (cond ((eql (third raw-b) #x80000000) (second raw-b))
                                 ((eql (second raw-b) #x80000000) (third raw-b))
                                 (t raw-b))
                           raw-b)))
                (when (and (equal test `(or (fnan-p :f32 ,a) (fnan-p :f32 ,b) (fnan-p :f32 ,c)))
                           (equal nan `(fquiet :f32 (if (fnan-p :f32 ,a) ,a (if (fnan-p :f32 ,b) ,b ,c)))))
                  (multiple-value-bind (x ind) (funcall host-fn 'ffma :f32 mode (list a c raw-b))
                    (when x
                      (let* ((nanp (lambda (v) `(> (logand ,v #x7FFFFFFF) #x7F800000)))
                             (out0 (if flush `(if (= (logand ,x #x7F800000) 0) (logand ,x #x80000000) ,x) x))
                             (out (if negated `(logxor ,out0 #x80000000) out0)))
                        (if negated
                            (list `(if ,(funcall nanp a) (logior ,a #x00400000)
                                       (if ,(funcall nanp b) (logior ,b #x00400000)
                                           (if ,(funcall nanp c) (logior ,c #x00400000)
                                               (if (= ,x ,ind) #x7FC00000 ,out)))))
                            (let ((x1 `(if (= ,x ,ind) (if (= ,a ,ind) ,x (if (= ,c ,ind) ,x (if (= ,b ,ind) ,x #x7FC00000))) ,out)))
                              (list `(if ,(funcall nanp a) ,x1
                                         (if ,(funcall nanp b) (if ,(funcall nanp c) (logior ,b #x00400000) ,x1) ,x1))))))))))))))))

  (defun fp-directed-fadd64-p (x)
    "Does expression DAG X contain a direct (fadd :f64 :rup/:rtz ...)?"
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((walk (e)
                 (when (and (consp e) (not (eq (car e) 'quote)) (not (gethash e seen)))
                   (setf (gethash e seen) t)
                   (or (and (eq (car e) 'fadd) (eq (second e) :f64) (member (third e) '(:rup :rtz)))
                       (walk (car e))
                       (walk (cdr e))))))
        (walk x))))

  ;; Pre-export core RVSDG (grv) and float-lowering symbols before src/isel/package.lisp loads.
  (export '(*grv-float-model* defgrv-kind grv-kind-list grv-kind-number grv-kind-prop
            grv-reset grv grv-root +grv-none+
            fp-fmt-bits fp-and-parts fp-or-parts fp-not-arg fp-nan-disjunction-ops
            fp-fma-qnan-addend-inf0-p fp-snan-first-repair-form fp-unwrap-abs-if
            fp-round-away-form fp-cvt-rna-form fp-bit-class-rewrite fp-guarded-nan-tree
            fp-fcvt-overflow-test fp-fcvt-tiny-before-test fp-fcvt-alternatives fp-scalar-table-alternatives
            byte-table-lookup-form byte-table-chunks vec-crypto-table-alternatives
            fp-lane-fma-rule-form fp-directed-fadd64-p)
          :core))
