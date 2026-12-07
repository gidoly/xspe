;;;; x86vec.lisp - the x86-64 host layer's lanes: the lane bodies of the :v128 tiles, a lane map covered through them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest register held whole in an xmm register makes a guest lane map
;;;; (a VMAP: the SPU, VMX, the VUs) the same map of the xmm register's
;;;; lanes. The :v128 tiles (x86.lisp) carry their lane bodies (:lanes,
;;;; X86-FORM-LANES), and the cover takes a VMAP through them (the :x86
;;;; table's :lane-cover, X86-VEC-LANE-COVER): one table for whole registers
;;;; and lanes.
;;;;
;;;; A lane body is not written by hand: X86-LANE-BODY runs a form's SDM body
;;;; on symbols as a shared DAG (X86-DAG-RUN) and reads the bits of each lane
;;;; of its result off it (X86-LANE-FIELD: dpb chains, vmaps, the logic
;;;; operations, choices, the low bits of arithmetic); the form is a lane map
;;;; at width W when every lane is the same function of the operands' same
;;;; lane. A form the SDM writes per lane (PCMPGTD, PMULLD, PMADDWD) and one it
;;;; writes as a VMAP (PADDD) are found the same way; a form whose lane k reads
;;;; another lane (PSHUFD, PSRLDQ, PMOVSXWD) is no lane map.
;;;;
;;;; In a lane cover the kinds are :lane8 ... :lane64 (X86-LANE-KIND; keywords,
;;;; as the cover reads a list kind as an immediate's) and (:imm n :zext); a
;;;; lane known at translation (STATIC-P) is a constant vector loaded from
;;;; memory (priced as MOVDQA xmm, m128).
;;;;
;;;; X86-LANE-ALTERNATIVES are the other spellings of a lane body the cover
;;;; tries, identities of the core vocabulary true on any host, proved in
;;;; tests/isel/spux86l.lisp and checked with ucas over their domains.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(x86-lane-body x86-form-lanes x86-vec-tiles x86-vec-width-tiles x86-vec-lane-cover
            x86-lane-alternatives x86-vec-leaf-cost))

  ;; ---- the lane body of an xmm form ----------------------------------------------

  (defun x86-vec-operand-p (o)
    "is operand O, (name role class width access . options), an xmm register (or its m128)"
    (and (eq (third o) 'isa.x86::vec) (eql (fourth o) 128) (member (second o) '(:reg :rm :vvvv :is4))))

  (defun x86-imm-operand-p (o)
    (and (eq (third o) 'isa.x86::imm) (<= (fourth o) 8)))

  (defvar *x86-lane-memo* nil
    "an EQ table: a subexpression of the form's body -> ((p . s) . its bits) known;
     a body's subexpressions are shared, and reading them again for every
     choice that holds them is exponential")

  (defun x86-lane-scalar (x vecs imms)
    "X, a value of a form's body that is not a vector, with every bit range
     of a vector operand in it read by X86-LANE-FIELD"
    ;; a byte spec of closed constants ((byte 8 (* 8 15))) as its numbers
    (when (and (consp x) (eq (car x) 'ldb) (consp (second x)) (eq (car (second x)) 'byte)
               (not (free-symbols-p (second x)))
               (not (and (integerp (second (second x))) (integerp (third (second x))))))
      (setq x (list 'ldb (list 'byte (eval (second (second x))) (eval (third (second x)))) (third x))))
    (cond ((member x vecs) (throw 'not-lanes nil))
          ((atom x) x)
          ((eq (car x) 'quote) x)
          ((and (eq (car x) 'bit-field) (integerp (third x)) (integerp (fourth x)))
           (x86-lane-field (second x) (third x) (fourth x) vecs imms))
          ((and (eq (car x) 'wrap) (integerp (second x)))
           (x86-lane-field (third x) 0 (second x) vecs imms))
          ((and (eq (car x) 'bit-at) (integerp (third x)))
           (x86-lane-field (second x) (third x) 1 vecs imms))
          ((and (eq (car x) 'ldb) (consp (second x)) (eq (car (second x)) 'byte)
                (integerp (second (second x))) (integerp (third (second x))))
           (x86-lane-field (third x) (third (second x)) (second (second x)) vecs imms))
          (t (cons (car x) (mapcar (lambda (y) (x86-lane-scalar y vecs imms)) (cdr x))))))

  (defun x86-lane-field (x p s vecs imms)
    "the bits [P, P+S) of X, a value of a form's body over its xmm operands
     VECS and immediates IMMS ((name . width) ...), as an S-bit expression in
     which a vector operand appears only as (bit-field v q r); throws
     NOT-LANES when the bits are no function of operand bit ranges it can
     read"
    (let ((memo (and (consp x) *x86-lane-memo* (assoc (cons p s) (gethash x *x86-lane-memo*) :test #'equal))))
      (if memo
          (cdr memo)
          (let ((v (x86-lane-field-1 x p s vecs imms)))
            (when (and (consp x) *x86-lane-memo*)
              (push (cons (cons p s) v) (gethash x *x86-lane-memo*)))
            v))))

  (defun x86-lane-field-1 (x p s vecs imms)
    (flet ((fld (y q r) (x86-lane-field y q r vecs imms))
           (within (q r k) (and (>= q 0) (<= (+ q r) k))))
      (cond
        ((integerp x) (ldb (byte s p) x))
        ((member x vecs) `(bit-field ,x ,p ,s))
        ((assoc x imms)
         (let ((w (cdr (assoc x imms))))
           (cond ((>= p w) 0)
                 ((and (= p 0) (>= s w)) x)
                 (t `(bit-field ,x ,p ,s)))))
        ((atom x) (throw 'not-lanes nil))
        (t
         (case (car x)
           (dpb
            (destructuring-bind (v bs y) (cdr x)
              ;; a byte spec whose size or position is a closed constant ((* 8 0))
              (when (and (consp bs) (eq (car bs) 'byte) (not (free-symbols-p bs))
                         (not (and (integerp (second bs)) (integerp (third bs)))))
                (setq bs (list 'byte (eval (second bs)) (eval (third bs)))))
              (unless (and (consp bs) (eq (car bs) 'byte) (integerp (second bs)) (integerp (third bs)))
                (throw 'not-lanes nil))
              (let ((size (second bs)) (pos (third bs)))
                (cond ((within (- p pos) s size) (fld v (- p pos) s))
                      ((or (<= (+ p s) pos) (>= p (+ pos size))) (fld y p s))
                      (t (throw 'not-lanes nil))))))
           ((bit-field wrap ldb)
            (multiple-value-bind (y q r)
                (case (car x)
                  (bit-field (values (second x) (third x) (fourth x)))
                  (wrap (values (third x) 0 (second x)))
                  (t (values (third x) (third (second x)) (second (second x)))))
              ;; a position known once the operands are put in (a constant control)
              (when (and (not (integerp q)) (consp q) (not (free-symbols-p q)))
                (setq q (eval q)))
              (unless (integerp r) (throw 'not-lanes nil))
              (unless (integerp q)
                ;; a byte read at a position the operands give (PSHUFB's)
                (if (and (= p 0) (= s r) (member y vecs))
                    (return-from x86-lane-field-1 `(bit-field ,y ,(x86-lane-scalar q vecs imms) ,r))
                    (throw 'not-lanes nil)))
              (cond ((<= (+ p s) r) (fld y (+ q p) s))
                    ((>= p r) 0)
                    (t (throw 'not-lanes nil)))))
           (ash
            (let ((k (if (and (consp (third x)) (not (free-symbols-p (third x)))) (eval (third x)) (third x))))
              (cond ((not (integerp k))
                     (if (= p 0)
                         `(wrap ,s ,(x86-lane-scalar x vecs imms))
                         `(bit-field ,(x86-lane-scalar x vecs imms) ,p ,s)))
                    ((<= k 0) (fld (second x) (- p k) s))
                    ((>= p k) (fld (second x) (- p k) s))
                    ((<= (+ p s) k) 0)
                    (t (throw 'not-lanes nil)))))
           ((logand logior logxor)
            (cons (car x) (mapcar (lambda (y) (fld y p s)) (cdr x))))
           (lognot `(wrap ,s (lognot ,(fld (second x) p s))))
           ;; a rotate by a known count: the bits come from (p - n) mod w
           (rotl
            (destructuring-bind (w y n) (cdr x)
              (when (and (consp n) (not (free-symbols-p n))) (setq n (eval n)))
              (unless (and (integerp w) (integerp n) (<= (+ p s) w)) (throw 'not-lanes nil))
              (let ((q (mod (- p n) w)))
                (if (<= (+ q s) w) (fld y q s) (throw 'not-lanes nil)))))
           ;; a byte swap: byte k of n bits is byte n/8 - 1 - k
           (bswap
            (let ((n (second x)))
              (unless (and (integerp n) (= (mod p 8) 0) (= s 8) (< p n)) (throw 'not-lanes nil))
              (fld (third x) (- n 8 p) 8)))
           (if (let ((c (x86-lane-scalar (second x) vecs imms)))
                 ;; a test the operands decide (a constant control's bit)
                 (if (or (member c '(t nil)) (and (consp c) (not (free-symbols-p c))))
                     (fld (if (eval c) (third x) (fourth x)) p s)
                     (let ((a (fld (third x) p s)) (b (fld (fourth x) p s)))
                       (if (equal a b) a (list 'if c a b))))))
           (vmap
            (let ((parts (vmap-parts x)))
              (unless parts (throw 'not-lanes nil))
              (destructuring-bind (w params body args) parts
                (unless (and (= s w) (= (mod p w) 0)) (throw 'not-lanes nil))
                `(wrap ,w ,(sublis (mapcar (lambda (pa a) (cons pa (fld a p w))) params args)
                                   (x86-lane-scalar body nil imms))))))
           ;; arithmetic: its low bits are a function of its operands' values
           (t (let ((y (x86-lane-scalar x vecs imms)))
                (if (= p 0) `(wrap ,s ,y) `(bit-field ,y ,p ,s)))))))))

  (defun x86-lane-rename (e vecs k w)
    "E (a lane's bits) with each bit range of a vector operand inside lane K
     of width W as that range of the lane variable named after the operand;
     throws NOT-LANES for a range outside lane K"
    (cond ((atom e) e)
          ((eq (car e) 'quote) e)
          ;; a whole lane of V at a position the operands give ((* w idx)):
          ;; PSHUFB's data operand, read whole by every lane
          ((and (eq (car e) 'bit-field) (member (second e) vecs) (not (integerp (third e)))
                (eql (fourth e) w) (consp (third e)) (eq (car (third e)) '*) (= (length (third e)) 3)
                (eql (second (third e)) w))
           `(lane-le ,w ,(second e) ,(x86-lane-rename (third (third e)) vecs k w)))
          ((and (eq (car e) 'bit-field) (member (second e) vecs))
           (unless (integerp (third e)) (throw 'not-lanes nil))
           (let ((q (- (third e) (* k w))) (r (fourth e)))
             (unless (and (>= q 0) (<= (+ q r) w)) (throw 'not-lanes nil))
             (if (and (= q 0) (= r w)) (second e) `(bit-field ,(second e) ,q ,r))))
          (t (cons (car e) (mapcar (lambda (y) (x86-lane-rename y vecs k w)) (cdr e))))))

  ;; A form's body is run on symbols by X86-DAG-RUN rather than SYMEXEC: a
  ;; form the SDM writes byte by byte (PCMPEQB, PBLENDVB) tests each byte of
  ;; the result so far, and a value that holds the previous one three times
  ;; over is a tree of 3^16 nodes for SYMEXEC's walks. Here each statement
  ;; only builds the value from the shared values before it (a DAG), and
  ;; X86-LANE-FIELD reads it once per node and bit range.

  (defun x86-dag-expr (e env)
    "expression E with each variable bound in ENV as its value (shared, not copied)"
    (cond ((symbolp e) (let ((b (assoc e env))) (if b (cdr b) e)))
          ((atom e) e)
          ((eq (car e) 'quote) e)
          ((eq (car e) 'lambda)
           (list* 'lambda (second e)
                  (mapcar (lambda (y) (x86-dag-expr y (remove-if (lambda (b) (member (car b) (second e))) env)))
                          (cddr e))))
          (t (cons (car e) (mapcar (lambda (y) (x86-dag-expr y env)) (cdr e))))))

  (defun x86-dag-set (env v value)
    "ENV with the innermost binding of V now VALUE"
    (let ((done nil))
      (unless (assoc v env) (throw 'not-lanes nil))
      (mapcar (lambda (b) (if (and (not done) (eq (car b) v)) (progn (setq done t) (cons v value)) b)) env)))

  (defun x86-dag-run (forms env)
    "ENV after the statements FORMS of a form's body (setq, let, if, when,
     unless, cond, progn); throws NOT-LANES on any other"
    (dolist (f forms env)
      (unless (consp f) (throw 'not-lanes nil))
      (case (car f)
        (setq (loop for (v e) on (cdr f) by #'cddr
                    do (setq env (x86-dag-set env v (x86-dag-expr e env)))))
        (progn (setq env (x86-dag-run (cdr f) env)))
        ((let let*)
         (let ((inner env))
           (dolist (b (second f))
             (let ((v (if (consp b) (first b) b)) (e (if (consp b) (second b) nil)))
               (setq inner (acons v (x86-dag-expr e (if (eq (car f) 'let*) inner env)) inner))))
           (setq inner (x86-dag-run (cddr f) inner))
           ;; the let's own bindings go; what it set outside stays
           (dolist (b (second f))
             (let ((v (if (consp b) (first b) b)))
               (setq inner (remove (assoc v inner) inner :count 1))))
           (setq env inner)))
        ((if when unless)
         (let* ((c (x86-dag-expr (second f) env))
                (a (x86-dag-run (if (eq (car f) 'if) (list (third f)) (if (eq (car f) 'when) (cddr f) nil)) env))
                (b (x86-dag-run (if (eq (car f) 'if) (cdddr f) (if (eq (car f) 'unless) (cddr f) nil)) env)))
           (setq env (mapcar (lambda (x y) (if (eq (cdr x) (cdr y)) x (cons (car x) (list 'if c (cdr x) (cdr y)))))
                             a b))))
        (cond
          (setq env (x86-dag-run (list (reduce (lambda (clause rest) `(if ,(car clause) (progn ,@(cdr clause)) ,rest))
                                               (cdr f) :from-end t :initial-value nil))
                                 env)))
        (t (throw 'not-lanes nil)))))

  (defun x86-lane-body (f w &optional (forms (isa.x86:x86f-body f)))
    "-> the lane parameters (its xmm operands it reads, then its immediates)
     and the lane body of form F (its semantics FORMS) at lane width W, when
     every W-bit lane of its result is that body of the operands' same lane;
     nil otherwise"
    (let* ((ops (isa.x86:x86f-operands f))
           (dest (find-if (lambda (o) (member (fifth o) '(:w :rw))) ops))
           (vecs (mapcar #'first (remove-if-not #'x86-vec-operand-p ops)))
           (imms (loop for o in ops when (x86-imm-operand-p o) collect (cons (first o) (fourth o)))))
      (catch 'not-lanes
        (let* ((*x86-lane-memo* (make-hash-table :test 'eq))
               (start (mapcar (lambda (o) (cons (first o) (first o))) ops))
               (env (x86-dag-run forms start)))
          ;; the destination is the one operand it writes
          (dolist (o ops)
            (unless (or (eq o dest) (eq (cdr (assoc (first o) env)) (first o))) (throw 'not-lanes nil)))
          (let ((e (cdr (assoc (first dest) env))) (body nil))
            (dotimes (k (floor 128 w))
              (let ((l (simp (search-shape (simp (x86-lane-rename (x86-lane-field e (* k w) w vecs imms) vecs k w))))))
                (if (= k 0) (setq body l) (unless (equal l body) (throw 'not-lanes nil)))))
            (when (or (free-flags-p body) (mentions-name-p body "UNDEFINED")) (throw 'not-lanes nil))
            (let ((lanes (remove-if-not (lambda (v) (mentions-p body (list v))) vecs)))
              (values (append lanes (remove-if-not (lambda (i) (mentions-p body (list i))) (mapcar #'car imms)))
                      body)))))))

  ;; ---- the tiles ---------------------------------------------------------------------

  (defparameter *x86-lane-widths* '(8 16 32 64))

  (defun x86-lane-kind (w)
    "the kind of a W-bit lane"
    (ecase w (8 :lane8) (16 :lane16) (32 :lane32) (64 :lane64)))

  (defun x86-lane-kind-width (kind)
    "the width of lane KIND, or nil when KIND is no lane's"
    (case kind (:lane8 8) (:lane16 16) (:lane32 32) (:lane64 64) (t nil)))

  (defun x86-whole-only-p (p body)
    "is P in BODY only the register of (lane-le w P idx) forms?"
    (labels ((walk (x)
               (cond ((eq x p) nil)
                     ((atom x) t)
                     ((and (eq (car x) 'lane-le) (eq (third x) p)) (walk (fourth x)))
                     (t (every #'walk (cdr x))))))
      (and (mentions-p body (list p)) (walk body))))

  (defun x86-form-lanes (f)
    "-> ((w params body okinds) ...): the lane bodies of xmm form F, one per
     lane width at which its result is a lane map; X86-TILE-VARIANT puts
     them on F's :v128 tile (its :lanes)"
    (let ((ops (isa.x86:x86f-operands f)) (out nil))
      (dolist (w *x86-lane-widths* (nreverse out))
        (multiple-value-bind (params body) (x86-lane-body f w)
          (when params
            (push (list w params body
                        (mapcar (lambda (p)
                                  (let ((o (find p ops :key #'first)))
                                    (cond ((x86-imm-operand-p o) (list :imm (fourth o) :zext))
                                          ;; read only as a whole register, by lane index
                                          ((x86-whole-only-p p body) :v128)
                                          (t (x86-lane-kind w)))))
                                params))
                  out))))))

  ;; ---- float lane tiles: the float forms under MXCSR's reset value ------------------
  ;; A float form's semantics read MXCSR (rounding, DAZ, FTZ) and set its
  ;; flags. The kit never changes MXCSR (docs/float.md: no global float
  ;; state), so a recompiled float form runs under its reset value: round to
  ;; nearest even, no DAZ or FTZ, every exception masked, the flags no value
  ;; depends on. Under it a sum, difference, product,
  ;; fused multiply-add, quotient or square root form is the IEEE primitive
  ;; in :rne where its result is no NaN (where IEEE gives one, from a NaN
  ;; operand or an invalid operation such as an infinity less itself, x86's
  ;; NaN rule and its indefinite NaN may give another). Such a tile is
  ;; :finite: the lane cover binds it only to binary64 operands DOUBLE-FACTS
  ;; shows finite (a pair of infinities makes an invalid operation, which
  ;; the bind of one operand cannot see), and the prover leaves its result
  ;; free where it may be a NaN (prove.lisp's floats). An EVEX form with
  ;; embedded rounding (gen/avx512.lisp: x86-fp's :er) rounds in the mode
  ;; it names, with no flag and no exception (SAE): its tile is the same
  ;; primitive in that mode, a form only a build CPU with AVX-512F has
  ;; (X86-FORM-HOST-P).

  (defun x86-reset-mxcsr-form (x)
    "X, a float form's semantics, with each x86-fp and x86-fp-fma (fp.lisp)
     as its IEEE primitive in round to nearest even, or in the mode an EVEX
     form's embedded rounding (:er) names"
    (cond ((or (atom x) (eq (car x) 'quote)) x)
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP"))
           (destructuring-bind (op fmt args &key (er :rne)) (cdr x)
             `(,op ,fmt ,er ,@(mapcar #'x86-reset-mxcsr-form args))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-FMA"))
           (destructuring-bind (fmt (a b c) &rest opts) (cdr x)
             (let ((a (x86-reset-mxcsr-form a)) (b (x86-reset-mxcsr-form b)) (c (x86-reset-mxcsr-form c))
                   (er (or (second (member :er opts)) :rne)))
               `(ffma ,fmt ,er ,(if (member :negate-product opts) `(fneg ,fmt ,a) a) ,b
                      ,(if (member :negate-addend opts) `(fneg ,fmt ,c) c)))))
          ;; a conversion between formats, and one of an integer: fcvt and int-to-f (a NaN converted is
          ;; x86's quieted one with its payload, which a :finite tile leaves free)
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-CVT"))
           (destructuring-bind (to from (a) &key (er :rne)) (cdr x)
             `(fcvt ,to ,from ,er ,(x86-reset-mxcsr-form a))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-FROM-INT"))
           (destructuring-bind (to (i) &key (er :rne)) (cdr x)
             `(int-to-f ,to ,er ,(x86-reset-mxcsr-form i))))
          ((symbolp (car x)) (cons (car x) (mapcar #'x86-reset-mxcsr-form (cdr x))))
          (t (mapcar #'x86-reset-mxcsr-form x))))

  (defun x86-exact-fma-body (mode a b c fmt)
    "the value of x86's fused A*B + C in MODE of format FMT, NaNs included: the first NaN of A, B, C (the
     expression's order, fp.lisp's X86-FP-FMA) quieted, the indefinite NaN where invalid (a zero times an
     infinity, an infinite product less an infinity of its sign), else the primitive"
    (simp `(if (fnan-p ,fmt ,a) (fquiet ,fmt ,a)
               (if (fnan-p ,fmt ,b) (fquiet ,fmt ,b)
                   (if (fnan-p ,fmt ,c) (fquiet ,fmt ,c)
                       (if (or (and (finf-p ,fmt ,a) (fzero-p ,fmt ,b)) (and (fzero-p ,fmt ,a) (finf-p ,fmt ,b))
                               (and (or (finf-p ,fmt ,a) (finf-p ,fmt ,b)) (finf-p ,fmt ,c)
                                    (/= (logxor (fsign ,fmt ,a) (fsign ,fmt ,b)) (fsign ,fmt ,c))))
                           ,(if (eq fmt :f32) +x86-indefinite-f32+ +x86-indefinite-f64+)
                           (ffma ,fmt ,mode ,a ,b ,c)))))))

  (defun x86-exact-lane-body (body params)
    "BODY, a lane's (OP FMT MODE p1 p2) of PARAMS (fadd fsub fmul fdiv) or (ffma FMT MODE p q r), as x86's
     exact value of that lane (X86-EXACT-FP-BODY, X86-EXACT-FMA-BODY); nil for another body"
    (cond ((and (consp body) (member (car body) '(fadd fsub fmul fdiv)) (= (length body) 5)
                (member (second body) '(:f32 :f64)) (keywordp (third body)) (equal (cdddr body) params))
           (x86-exact-fp-body (first body) (third body) (fourth body) (fifth body) (second body)))
          ((and (consp body) (eq (car body) 'ffma) (= (length body) 6)
                (member (second body) '(:f32 :f64)) (keywordp (third body))
                (every (lambda (x) (member x params)) (cdddr body))
                (= (length (remove-duplicates (cdddr body))) 3))
           (destructuring-bind (fmt mode a b c) (cdr body)
             (x86-exact-fma-body mode a b c fmt)))))

  (defun x86-exact-v128-body (lanes body)
    "a float form's value BODY as the map of its one lane body (LANES, X86-FLOAT-TILES': each lane the same
     function of the operands' same lane, however the SDM writes it, a VMAP or a DPB chain) with each lane
     x86's exact value (X86-EXACT-LANE-BODY); BODY as it is for another form"
    (let ((exact (and (= (length lanes) 1)
                      (destructuring-bind (w params lane okinds) (first lanes)
                        (declare (ignore okinds))
                        (let ((e (x86-exact-lane-body lane params)))
                          (and e `(vmap ,w (lambda ,params ,e) ,@params)))))))
      (or exact body)))

  ;; A packed single comparison (CMPPS, VCMPPS) chooses its predicate by its immediate, which no lane body
  ;; the SDM's text gives a cover can bind (fp.lisp, X86-FP-CMP). Its tile is written from the same table:
  ;; each lane the mask of (bit-at TRUTH (+ (* PREDICATE 4) ORDER)), ORDER 0 unordered, 1 less, 2 equal, 3
  ;; greater (X86-FP-ORDER), exact (a NaN makes the order, no value); a guest's comparison mask is that body
  ;; with the predicate whose truth is its own (X86-LANE-CMP-ALTERNATIVES).

  (defun x86-cmp-truth-table ()
    "fp.lisp's X86-FP-CMP table: predicate k's four truth bits (unordered, less, equal, greater) at 4k"
    (loop for p in isa.x86::*x86-cmp-predicates* for k from 0
          sum (ash (logand (isa.x86::x86-cmp-truth p) 15) (* 4 k))))

  (defun x86-cmp-lane-body (a b imm mask)
    "a binary32 lane's mask of the comparison of A and B by the predicate IMM (its low bits, MASK)"
    `(if (= (bit-at ,(x86-cmp-truth-table)
                    (+ (* (logand ,imm ,mask) 4)
                       (if (= (funord :f32 ,a ,b) 1) 0 (if (= (flt :f32 ,a ,b) 1) 1 (if (= (feq :f32 ,a ,b) 1) 2 3)))))
            1)
         #xFFFFFFFF 0))

  (defvar *x86-cmp-float-tiles* nil)

  (defun x86-cmp-float-tiles ()
    "the :v128 tiles of CMPPS and VCMPPS (above), with their lane body: the forms the build CPU runs and
     the cost model prices"
    (or *x86-cmp-float-tiles*
        (setq *x86-cmp-float-tiles*
              (loop for (name a b imm mask params) in '((isa.x86::cmpps.xmm.xmm/m128.imm8 isa.x86::dest isa.x86::src1 isa.x86::src2 7
                                                          (isa.x86::dest isa.x86::src1 isa.x86::src2))
                                                         (isa.x86::vcmpps.xmm.xmm.xmm/m128.imm8 isa.x86::src1 isa.x86::src2 isa.x86::src3 31
                                                          (isa.x86::src1 isa.x86::src2 isa.x86::src3)))
                    for f = (isa.x86::find-x86-form name)
                    when (and f (isa.x86:x86-form-host-p f) (isa.x86::x86-form-cost-units name))
                      collect (let ((lane (x86-cmp-lane-body a b imm mask))
                                    (okinds '(:v128 :v128 (:imm 8 :zext))))
                                (list :op name :rkind :v128 :params params :okinds okinds
                                      :body `(vmap 32 (lambda (,a ,b) ,lane) ,a ,b)
                                      :lanes (list (list 32 params lane '(:lane32 :lane32 (:imm 8 :zext))))
                                      :exact t))))))

  (defun x86-lane-cmp-alternatives (expr w)
    "a guest's binary32 lane mask of (flt X Y) as each comparison tile's lane body (X86-CMP-FLOAT-TILES) of
     X, Y and the predicate whose truth is the guest's, written as that body is so the tile's unify binds its
     immediate. Only flt: the prover takes flt, fle and feq for unrelated functions, so a plan of fle or feq
     through the table, which reads flt and feq both, is no proof yet"
    (when (and (= w 32) (eq (car expr) 'if) (= (length expr) 4) (eql (fourth expr) 0)
               (member (third expr) (list #xFFFFFFFF '(wrap 32 (ones 32))) :test #'equal)
               (consp (second expr)) (eq (car (second expr)) '=) (eql (third (second expr)) 1)
               (consp (second (second expr))) (eq (car (second (second expr))) 'flt)
               (eq (second (second (second expr))) :f32))
      (destructuring-bind (op fmt x y) (second (second expr))
        (declare (ignore fmt))
        (let* ((nibble (ecase op (flt #b0010) (fle #b0110) (feq #b0100)))
               (p (loop for k from 0 below 8
                        when (= (ldb (byte 4 (* 4 k)) (x86-cmp-truth-table)) nibble) return k)))
          (when p
            (loop for tl in (x86-cmp-float-tiles)
                  collect (destructuring-bind (w params lane okinds) (first (getf tl :lanes))
                            (declare (ignore w okinds))
                            (sublis (list (cons (first params) x) (cons (second params) y) (cons (third params) p))
                                    lane))))))))

  (defvar *x86-float-tiles* nil)

  (defun x86-float-tiles ()
    "the :v128 tiles of the float forms of xmm operands under MXCSR's reset
     value (above), with their lane bodies, each :finite"
    (or *x86-float-tiles*
        (setq *x86-float-tiles*
              (let ((out nil))
                (dolist (f (isa.x86:x86-form-list) (append (nreverse out) (x86-cmp-float-tiles)))
                  (let ((ops (isa.x86:x86f-operands f)))
                    (when (and (isa.x86:x86f-float f) (null (isa.x86:x86f-unread f)) (isa.x86:x86f-body f)
                               (eql (isa.x86:x86f-vlen f) 128)
                               (every (lambda (o) (or (x86-vec-operand-p o) (x86-imm-operand-p o))) ops)
                               (isa.x86:x86-form-host-p f)
                               (isa.x86::x86-form-cost-units (isa.x86:x86f-name f)))
                      (let* ((forms (x86-reset-mxcsr-form (isa.x86:x86f-body f)))
                             (lanes (loop for w in '(32 64)
                                          for (params body) = (multiple-value-list (x86-lane-body f w forms))
                                          when (and params (mentions-p body '(fadd fsub fmul ffma fdiv fsqrt)))
                                            collect (list w params body
                                                          (mapcar (lambda (p) (if (x86-imm-operand-p (find p ops :key #'first))
                                                                                  (list :imm 8 :zext) (x86-lane-kind w)))
                                                                  params)))))
                        (when lanes
                          (let* ((dest (find-if (lambda (o) (member (fifth o) '(:w :rw))) ops))
                                 (env (catch 'not-lanes (x86-dag-run forms (mapcar (lambda (o) (cons (first o) (first o))) ops))))
                                 (params (remove-if-not (lambda (o) (and (x86-vec-operand-p o) (mentions-p (cdr (assoc (first dest) env)) (list (first o))))) ops)))
                            (when env
                              (push (list :op (isa.x86:x86f-name f) :rkind :v128
                                          :params (mapcar #'first params) :okinds (mapcar (constantly :v128) params)
                                          ;; a lane map of a sum, difference, product or quotient: each lane x86's
                                          ;; exact value, NaNs included, which a plan through its lane tiles is
                                          :body (x86-exact-v128-body lanes (cdr (assoc (first dest) env)))
                                          :lanes lanes :finite t)
                                    out))))))))))))

  ;; ---- scalar float tiles ---------------------------------------------------------
  ;; A scalar float form (ADDSD, VFMADD213SS, CVTSD2SS, CVTSI2SD) computes
  ;; the low lane of its xmm result from its sources' low lanes. Its tile is
  ;; of kind :f64 or :f32, a binary64 or binary32 value in the low lane of an
  ;; xmm register (the bits above are not the value's), from operands of the
  ;; same kinds (:i64, a GPR, for an integer source), under MXCSR's reset
  ;; value as the lane tiles are (above): the IEEE primitive in :rne, or in
  ;; the mode an EVEX form's embedded rounding names; :finite as they are. A
  ;; guest's scalar float held in an xmm register (a PPU FPR) is that lane.
  ;; An EVEX form is a tile only where the build CPU has AVX-512F
  ;; (X86-FORM-HOST-P): code made for a CPU without it never holds one.

  (defparameter *x86-scalar-float-ops* '(fadd fsub fmul ffma fdiv fsqrt fcvt int-to-f)
    "the primitives a scalar float tile's body computes")

  (defun x86-float-kind (w)
    "the kind of a W-bit float in an xmm register's low lane, or nil"
    (case w (64 :f64) (32 :f32) (t nil)))

  (defun x86-fp-form-left-p (x)
    "does X still hold one of fp.lisp's forms (x86-fp-to-int: no reset form for it)?"
    (cond ((symbolp x) (let ((n (symbol-name x))) (and (>= (length n) 6) (string= (subseq n 0 6) "X86-FP"))))
          ((consp x) (and (not (eq (car x) 'quote)) (some #'x86-fp-form-left-p x)))
          (t nil)))

  (defun x86-scalar-rename (e vecs)
    "E, a lane's bits whose xmm operands VECS appear as (bit-field v 0 w), with each
     such field the variable V -> E and an alist (v . w); throws NOT-LANES for an
     operand read at another position, or at two widths"
    (let ((widths nil))
      (labels ((walk (x)
                 (cond ((atom x) (if (member x vecs) (throw 'not-lanes nil) x))
                       ((eq (car x) 'quote) x)
                       ((and (eq (car x) 'bit-field) (member (second x) vecs))
                        (unless (and (eql (third x) 0) (x86-float-kind (fourth x))) (throw 'not-lanes nil))
                        (let ((seen (assoc (second x) widths)))
                          (cond ((null seen) (push (cons (second x) (fourth x)) widths))
                                ((/= (cdr seen) (fourth x)) (throw 'not-lanes nil))))
                        (second x))
                       (t (cons (car x) (mapcar #'walk (cdr x)))))))
        (let ((body (walk e)))
          (values body widths)))))

  (defun x86-scalar-float-tile (f)
    "form F's scalar float tile (above), or nil: F a scalar form (an SD or SS
     mnemonic: a packed one computes the other lanes too) of xmm operands of 128
     bits and GPR ones (an integer source), whose result's low 64 or 32 bits are
     a float primitive of its operands' low lanes"
    (let* ((ops (isa.x86:x86f-operands f))
           (m (isa.x86::x86-mnemonic f))
           (dest (find-if (lambda (o) (member (fifth o) '(:w :rw))) ops))
           (vecs (mapcar #'first (remove-if-not #'x86-vec-operand-p ops)))
           (gprs (loop for o in ops when (eq (x86-operand-kind o) :i64) collect (cons (first o) (fourth o)))))
      (when (and dest (x86-vec-operand-p dest) (> (length m) 2)
                 (member (subseq m (- (length m) 2)) '("sd" "ss") :test #'string=)
                 (every (lambda (o) (or (x86-vec-operand-p o) (eq (x86-operand-kind o) :i64))) ops))
        (catch 'not-lanes
          (let* ((*x86-lane-memo* (make-hash-table :test 'eq))
                 (forms (x86-reset-mxcsr-form (isa.x86:x86f-body f)))
                 (env (x86-dag-run forms (mapcar (lambda (o) (cons (first o) (first o))) ops)))
                 (e (cdr (assoc (first dest) env))))
            ;; nothing written but the destination
            (dolist (o ops)
              (unless (or (eq o dest) (eq (cdr (assoc (first o) env)) (first o))) (throw 'not-lanes nil)))
            ;; the result's low 64 bits, else its low 32 (a single's form leaves the next 32 its source's)
            (dolist (w '(64 32))
              (let ((tile
                      (catch 'not-lanes
                        (let ((lane (simp (x86-lane-field e 0 w vecs gprs))))
                          (when (and (mentions-p lane *x86-scalar-float-ops*) (not (x86-fp-form-left-p lane))
                                     (not (free-flags-p lane)) (not (mentions-name-p lane "UNDEFINED")))
                            (multiple-value-bind (body widths) (x86-scalar-rename lane vecs)
                              (let ((params (append (remove-if-not (lambda (v) (assoc v widths)) vecs)
                                                    (remove-if-not (lambda (g) (mentions-p body (list g)))
                                                                   (mapcar #'car gprs)))))
                                (list :op (isa.x86:x86f-name f) :rkind (x86-float-kind w)
                                      :params params
                                      :okinds (mapcar (lambda (p) (if (assoc p widths)
                                                                      (x86-float-kind (cdr (assoc p widths)))
                                                                      :i64))
                                                      params)
                                      ;; a primitive's value has its format's width: no wrap of it
                                      :body (let ((b (simp body)))
                                              (if (and (consp b) (eq (car b) 'wrap) (eql (second b) w) (consp (third b))
                                                       (member (car (third b)) *x86-scalar-float-ops*))
                                                  (third b)
                                                  b))
                                      ;; a NaN x86 makes otherwise (an integer converted makes none)
                                      :finite (and (mentions-p body '(fadd fsub fmul ffma fdiv fsqrt fcvt)) t)))))))))
                (when tile (return tile)))))))))

  (defvar *x86-scalar-float-tiles* nil "((form list . host features) . the tiles): X86-SCALAR-FLOAT-TILES' answer for those")

  (defun x86-scalar-float-tiles ()
    "the scalar float tiles (above) of the forms the build CPU runs and the cost model prices"
    (let ((key (cons isa.x86::*x86-form-list* (isa.x86:x86-host-features))))
      (unless (equal (car *x86-scalar-float-tiles*) key)
        (setq *x86-scalar-float-tiles*
              (cons key
                    (loop for f in (isa.x86:x86-form-list)
                          for tl = (and (isa.x86:x86f-float f) (null (isa.x86:x86f-unread f)) (isa.x86:x86f-body f)
                                        (eql (isa.x86:x86f-vlen f) 128)
                                        (isa.x86:x86-form-host-p f)
                                        (isa.x86::x86-form-cost-units (isa.x86:x86f-name f))
                                        (x86-scalar-float-tile f))
                          when tl collect tl))))
      (cdr *x86-scalar-float-tiles*)))

  ;; ---- scalar floats on general registers ---------------------------------------------
  ;; A guest's float register that is a 64-bit leaf (a PPU FPR, an :i64 the
  ;; state holds between instructions) reaches a scalar float tile through
  ;; general registers: X86-SCALAR-GPR-TILES makes each scalar float tile an
  ;; :i64 one, (:xmm FORM), the same body over the operands' bits (a single's
  ;; operand its low 32), which the emitter computes as VMOVQ (VMOVD for a
  ;; single) of each float operand into a scratch XMM register, the form, and
  ;; VMOVQ (VMOVD) of its result back (src/rec/gen.lisp, XMM-NODE); its price
  ;; is theirs (X86-COST). Values stay in the kinds the cover already has,
  ;; and a float value's tests and choices are integer ones on its bits.

  (defun x86-gpr-float-body (body params widths)
    "BODY of a scalar float tile over PARAMS read from general registers: a
     single's operand (width 32) the low 32 bits of its register"
    (sublis (loop for p in params for w in widths when (eql w 32) collect (cons p `(wrap 32 ,p))) body))

  (defvar *x86-scalar-gpr-tiles* nil "((form list . host features) . the tiles): X86-SCALAR-GPR-TILES' answer")

  (defun x86-scalar-gpr-tiles ()
    "the scalar float tiles on general registers (above): :widths, each operand's
     float width (64, 32) or nil for an integer one, :rwidth the result's"
    (let ((key (cons isa.x86::*x86-form-list* (isa.x86:x86-host-features))))
      (unless (equal (car *x86-scalar-gpr-tiles*) key)
        (setq *x86-scalar-gpr-tiles*
              (cons key
                    (loop for tl in (x86-scalar-float-tiles)
                          for params = (getf tl :params)
                          for widths = (mapcar (lambda (k) (case k (:f64 64) (:f32 32) (t nil))) (getf tl :okinds))
                          for body = (x86-gpr-float-body (getf tl :body) params widths)
                          ;; a double sum, difference, product or quotient: its exact body, NaNs included (below)
                          for exact = (and (consp body) (member (car body) '(fadd fsub fmul fdiv)) (= (length body) 5)
                                           (eq (second body) :f64) (keywordp (third body))
                                           (equal (cdddr body) params) (equal widths '(64 64))
                                           (x86-exact-fp-body (first body) (third body) (fourth body) (fifth body)))
                          collect (list* :op (list :xmm (getf tl :op)) :rkind :i64 :params params
                                         :okinds (mapcar (constantly :i64) params)
                                         :body (or exact body)
                                         :widths widths :rwidth (if (eq (getf tl :rkind) :f64) 64 32)
                                         (if exact '(:exact t) (list :finite (getf tl :finite))))))))
      (cdr *x86-scalar-gpr-tiles*)))

  ;; ---- x86's NaN rule, exact -------------------------------------------------------------
  ;; A :finite tile's body is its form's value only where no NaN goes in or comes out. An SSE/AVX
  ;; double sum, difference, product or quotient (fp.lisp, X86-NAN-FIRST) is exact everywhere as: the
  ;; first NaN operand quieted, else the indefinite NaN #xFFF8000000000000 where the operation is
  ;; invalid, else the IEEE primitive. X86-EXACT-FP-BODY writes it with the invalid cases as tests of
  ;; the operands' bits, so the prover never reads a host result where it is a NaN (prove.lisp,
  ;; BV-FNAN-RESULT). Those forms' tiles on general registers (above) have it as their body: :exact, no :finite.

  (defconstant +x86-indefinite-f64+ #xFFF8000000000000 "x86's default NaN of a binary64 result: the QNaN indefinite")

  (defconstant +x86-indefinite-f32+ #xFFC00000 "x86's default NaN of a binary32 result: the QNaN indefinite")

  (defun x86-fp-invalid (op a b &optional (fmt :f64))
    "the test that OP (fadd fsub fmul fdiv) of A and B of format FMT, neither a NaN, is invalid"
    (ecase op
      (fadd `(and (finf-p ,fmt ,a) (finf-p ,fmt ,b) (/= (fsign ,fmt ,a) (fsign ,fmt ,b))))
      (fsub `(and (finf-p ,fmt ,a) (finf-p ,fmt ,b) (= (fsign ,fmt ,a) (fsign ,fmt ,b))))
      (fmul `(or (and (finf-p ,fmt ,a) (fzero-p ,fmt ,b)) (and (fzero-p ,fmt ,a) (finf-p ,fmt ,b))))
      (fdiv `(or (and (finf-p ,fmt ,a) (finf-p ,fmt ,b)) (and (fzero-p ,fmt ,a) (fzero-p ,fmt ,b))))))

  (defun x86-exact-fp-body (op mode a b &optional (fmt :f64))
    "the value of x86's OP (fadd fsub fmul fdiv) in MODE of A (SRC1) and B of format FMT (:f64, :f32), NaNs
     included (above)"
    (simp `(if (fnan-p ,fmt ,a) (fquiet ,fmt ,a)
               (if (fnan-p ,fmt ,b) (fquiet ,fmt ,b)
                   (if ,(x86-fp-invalid op a b fmt)
                       ,(if (eq fmt :f32) +x86-indefinite-f32+ +x86-indefinite-f64+)
                       (,op ,fmt ,mode ,a ,b))))))

  (defun x86-exact-gpr-tiles ()
    "the scalar float tiles on general registers whose body is exact (X86-SCALAR-GPR-TILES)"
    (remove-if-not (lambda (tl) (getf tl :exact)) (x86-scalar-gpr-tiles)))

  (defun x86-nan-rule-alternatives (expr kind)
    "a guest's binary64 OP of A and B with a NaN rule of its own (the PowerPC's: the first NaN quieted,
     invalid giving the default NaN Q, else the primitive) as x86's exact value X (X86-EXACT-FP-BODY)
     and Q where X is the indefinite NaN and neither operand is: the only place they differ"
    (when (and (eq kind :i64) (consp expr) (eq (car expr) 'if) (= (length expr) 4))
      (destructuring-bind (test nan rest) (cdr expr)
        (let ((q nil) (tail rest))
          ;; REST: invalid cases giving one constant Q, then the primitive
          (loop while (and (consp tail) (eq (car tail) 'if) (= (length tail) 4) (static-p (third tail))
                           (or (null q) (equal q (third tail))))
                do (setq q (third tail) tail (fourth tail)))
          (when (and q (consp tail) (member (car tail) '(fadd fsub fmul fdiv)) (= (length tail) 5)
                     (eq (second tail) :f64) (keywordp (third tail)))
            (destructuring-bind (op fmt mode a b) tail
              (declare (ignore fmt))
              (let ((nan-any (simp `(if (fnan-p :f64 ,a) (fnan-p :f64 ,a) (fnan-p :f64 ,b))))
                    (first-nan (simp `(fquiet :f64 (if (fnan-p :f64 ,a) ,a ,b)))))
                (when (and (equal (simp test) nan-any)
                           (member (simp nan) (list first-nan (simp `(wrap 64 ,first-nan))) :test #'equal))
                  ;; each test an equality of 64-bit values, which a compare and a CMOV cover
                  (let ((x (x86-exact-fp-body op mode a b)) (ind +x86-indefinite-f64+))
                    ;; X is the indefinite NaN where the operation is invalid (neither operand a NaN) or the
                    ;; first NaN operand is that NaN itself (the only NaN its quieting makes it); an operand
                    ;; that is no NaN never has its bits
                    (list (simp `(if (= ,x ,ind) (if (= ,a ,ind) ,x (if (= ,b ,ind) ,x ,q)) ,x))))))))))))

  (defun x86-funnel-alternatives (expr kind)
    "a 128-bit value X rotated or shifted by N bits, N known below 64, as one map of 64-bit lanes: each lane
     is X's lane and the 64 bits below it shifted together, those bits a lane of X rotated by 64 (a rotate),
     moved up a lane (a left shift) or down one (a right shift). An identity of the vocabulary on any host,
     which the tiling may take or leave; every plan that takes it is proved"
    (when (and (eq kind :v128) (consp expr))
      (flet ((small (n) (multiple-value-bind (lo hi) (const-range n) (and lo (>= lo 0) (<= hi 63))))
             (wide (x) (let ((u (uwidth x))) (and u (<= u 128)))))
        (cond ((and (eq (car expr) 'rotl) (eql (second expr) 128) (small (fourth expr)))
               (let ((x (third expr)) (n (fourth expr)))
                 (list `(vmap 64 (lambda (a b) (logior (wrap 64 (ash a ,n)) (ash b (- (- 64 ,n)))))
                              ,x (rotl 128 ,x 64)))))
              ((and (eq (car expr) 'wrap) (eql (second expr) 128) (consp (third expr))
                    (eq (car (third expr)) 'ash) (wide (second (third expr))) (small (third (third expr))))
               (let ((x (second (third expr))) (n (third (third expr))))
                 (list `(vmap 64 (lambda (a b) (logior (wrap 64 (ash a ,n)) (ash b (- (- 64 ,n)))))
                              ,x (wrap 128 (ash ,x 64))))))
              ((and (eq (car expr) 'ash) (wide (second expr)) (consp (third expr)) (eq (car (third expr)) '-)
                    (= (length (third expr)) 2) (small (second (third expr))))
               (let ((x (second expr)) (k (second (third expr))))
                 (list `(vmap 64 (lambda (a b) (logior (ash a (- ,k)) (wrap 64 (ash b (- 64 ,k)))))
                              ,x (ash ,x -64)))))))))

  (defun x86-scalar-alternatives (expr kind)
    "the x86 host's alternatives for the scalar cover: the core's (VOCABULARY-ALTERNATIVES), a guest
     NaN rule as x86's (X86-NAN-RULE-ALTERNATIVES) and a 128-bit shift by under 64 bits in 64-bit lanes
     (X86-FUNNEL-ALTERNATIVES)"
    (append (vocabulary-alternatives expr kind) (x86-nan-rule-alternatives expr kind)
            (x86-funnel-alternatives expr kind)))

  (defun x86-finite-p (x)
    "is X, a binary64 lane, known finite (DOUBLE-FACTS: its exponent never 2047)?"
    (multiple-value-bind (z lo hi) (double-facts x)
      (declare (ignore lo))
      (and z (or (null hi) (< hi 2047)))))

  (defvar *x86-vec-tiles* nil "(x86 tiles . their lane tiles)")

  (defun x86-vec-tiles ()
    "the lane views of the :v128 tiles (X86-TILES): one tile per lane body,
     the same form, its result and operands lanes of that width"
    (let ((tiles (x86-tiles)))
      (unless (eq (car *x86-vec-tiles*) tiles)
        (setq *x86-vec-tiles*
              (cons tiles
                    (append
                     (loop for tl in tiles
                           append (loop for (w params body okinds) in (getf tl :lanes)
                                        for exact = (x86-exact-lane-body body params)
                                        collect (list :op (getf tl :op) :rkind (x86-lane-kind w)
                                                      :params params :okinds okinds :body body
                                                      :finite (getf tl :finite))
                                        ;; beside it, a sum's, a difference's, a product's or a quotient's exact
                                        ;; lane (x86's NaN rule), no :finite; a plan of either is proved by the
                                        ;; :v128 tile's body, exact (X86-FLOAT-TILES)
                                        when exact
                                          collect (list :op (getf tl :op) :rkind (x86-lane-kind w)
                                                        :params params :okinds okinds :body exact :exact t)))))))
      (cdr *x86-vec-tiles*)))

  (defun x86-vec-width-tiles (w)
    "the lane tiles of width W"
    (remove-if-not (lambda (tl) (eq (getf tl :rkind) (x86-lane-kind w))) (x86-vec-tiles)))

  ;; ---- the cover's hooks --------------------------------------------------------------

  (defvar *x86-constant-lanes* nil
    "((param . constant vector) ...): the lane variables of the map being
     covered whose operand is a constant (an index vector)")

  (defun x86-constant-lane-p (expr)
    "is EXPR, a lane's value, a function of constant lanes and values known at
     translation only (so a constant vector, X86-LANE-CONSTANT)?"
    (and *x86-constant-lanes* (mentions-p expr (mapcar #'car *x86-constant-lanes*))
         (static-p (sublis (mapcar (lambda (c) (cons (car c) 0)) *x86-constant-lanes*) expr))))

  (defun x86-lane-constant (expr w)
    "the 128-bit vector whose every w-bit lane is EXPR of the constant lanes'
     lanes (a value known at translation as an expression of the fields)"
    (let* ((cs *x86-constant-lanes*)
           (lanes (loop for k below (floor 128 w)
                        collect (sublis (mapcar (lambda (c) (cons (car c) (ldb (byte w (* w k)) (cdr c)))) cs) expr))))
      (if (every (lambda (l) (not (free-symbols-p l))) lanes)
          (let ((v 0))
            (loop for l in lanes for k from 0 do (setq v (logior v (ash (ldb (byte w 0) (eval l)) (* w k)))))
            v)
          (cons 'logior (loop for l in lanes for k from 0 collect `(ash (wrap ,w ,l) ,(* w k)))))))

  (defun x86-lane-range (expr w)
    "the least and greatest value of EXPR, a lane's: over its lanes where it is a constant vector
     (X86-CONSTANT-LANE-P: an index the index vectors give), else CONST-RANGE's"
    (if (x86-constant-lane-p expr)
        (let ((v (x86-lane-constant expr w)))
          (if (integerp v)
              (let ((ls (loop for k below (floor 128 w) collect (ldb (byte w (* w k)) v))))
                (values (reduce #'min ls) (reduce #'max ls)))
              (const-range expr)))
        (const-range expr)))

  (defun x86-vec-leaf-p (expr kind leaves)
    "a free operand of KIND: a lane variable or a value known at
     translation for a lane, a known value that fits for an immediate"
    (cond ((x86-lane-kind-width kind)
           (or (and (member expr leaves) t) (static-p expr) (x86-constant-lane-p expr)))
          ;; a whole register a lane reads by index (X86-LANE-REGISTERS)
          ((eq kind :v128) (and (member expr *x86-whole-leaves*) t))
          ((and (consp kind) (eq (car kind) :imm))
           (and (static-p expr)
                (multiple-value-bind (lo hi) (const-range expr)
                  (and lo (>= lo 0) (< hi (ash 1 (second kind)))))))
          (t nil)))

  (defun x86-vec-leaf-cost (expr kind)
    "a lane known at translation is a constant vector loaded from memory
     (MOVDQA xmm, m128); a lane variable and an immediate are free"
    (if (and (x86-lane-kind-width kind) (static-p expr))
        (or (isa.x86::x86-form-cost-units 'isa.x86::movdqa.xmm.xmm/m128) 1)
        0))

  ;; ---- other spellings of a lane body ----------------------------------------------------

  (defvar *x86-lane-leaves* nil "the lane variables of the body being covered (each a w-bit value)")

  (defun x86-finite-bind (outer)
    "a bind target that refuses a float tile's (:finite) operand of 64 bits
     not known finite (X86-FINITE-P), and one of 32 (no facts of a single
     yet), a lane's or a scalar's (:f64, :f32); OUTER otherwise"
    (lambda (tile var kind sub)
      (cond ((and (getf tile :finite) (member kind '(:lane64 :f64)) (not (x86-finite-p sub))) :reject)
            ((and (getf tile :finite) (member kind '(:lane32 :f32))) :reject)
            (outer (funcall outer tile var kind sub))
            (t sub))))

  (defun x86-lane-uwidth (x)
    "UWIDTH of a lane value, a choice the wider of its outcomes (simp moves a
     narrowing into the branches of a choice)"
    (if (and (consp x) (eq (car x) 'if) (= (length x) 4))
        (let ((a (x86-lane-uwidth (third x))) (b (x86-lane-uwidth (fourth x)))) (and a b (max a b)))
        (uwidth x)))

  (defun x86-lane-flush-alternatives (expr w)
    "a binary32 or binary64 lane's flush of a denormal (fdaz, fftz: VMX's NJ, the SPU's double operands)
     as a test of its exponent's bits: the zero of its sign where the exponent is 0, else the value"
    (when (and (member (car expr) '(fdaz fftz fquiet)) (= (length expr) 3)
               (eq (second expr) (case w (32 :f32) (64 :f64) (t nil))))
      (let ((v (third expr))
            (exponent (if (= w 32) #x7F800000 #x7FF0000000000000))
            (sign (ash 1 (1- w))))
        (if (eq (car expr) 'fquiet)
            ;; a NaN's quiet bit set (FQUIET of any value: the bit, as the prover spells it)
            (list `(logior ,v ,(if (= w 32) #x00400000 (ash 1 51))))
            (list `(if (= (logand ,v ,exponent) 0) (logand ,v ,sign) ,v))))))

  (defun x86-lane-fma-rule-alternatives (expr w)
    "a guest's binary32 lane A*C + B (VMX's vmaddfp: (ffma A C B), the first NaN of A, B, C quieted, the
     primitive's invalid NaN #x7FC00000, the result flushed or not) as x86's fused A*C + B, whose NaN rule
     takes A, C, B (X86-EXACT-FMA-BODY): its value where A is a NaN or B is none, B quieted where B and C are
     NaNs and A is none, and #x7FC00000 where x86's is the indefinite NaN and no operand is"
    (when (and (= w 32) (eq (car expr) 'if) (= (length expr) 4))
      (destructuring-bind (test nan rest) (cdr expr)
        (let* ((tail (if (and (consp rest) (eq (car rest) 'wrap) (eql (second rest) 32)) (third rest) rest))
               (flush (and (consp tail) (eq (car tail) 'fftz)))
               (op-form (if flush (third tail) tail)))
          (when (and (consp op-form) (eq (car op-form) 'ffma) (= (length op-form) 6)
                     (eq (second op-form) :f32) (keywordp (third op-form)))
            (destructuring-bind (fmt mode a c b) (cdr op-form)
              (declare (ignore fmt))
              (when (and (equal test `(or (fnan-p :f32 ,a) (fnan-p :f32 ,b) (fnan-p :f32 ,c)))
                         (equal nan `(fquiet :f32 (if (fnan-p :f32 ,a) ,a (if (fnan-p :f32 ,b) ,b ,c)))))
                (let* ((x (x86-exact-fma-body mode a c b :f32)) (ind +x86-indefinite-f32+)
                       (nanp (lambda (v) `(> (logand ,v #x7FFFFFFF) #x7F800000)))
                       (out (if flush `(if (= (logand ,x #x7F800000) 0) (logand ,x #x80000000) ,x) x))
                       (x1 `(if (= ,x ,ind) (if (= ,a ,ind) ,x (if (= ,c ,ind) ,x (if (= ,b ,ind) ,x #x7FC00000))) ,out)))
                  (list `(if ,(funcall nanp a) ,x1
                             (if ,(funcall nanp b) (if ,(funcall nanp c) (logior ,b #x00400000) ,x1) ,x1)))))))))))

  (defun x86-lane-nan-rule-alternatives (expr w)
    "a guest's binary32 lane OP of A and B with VMX's NaN rule (the first NaN quieted, else the primitive,
     whose invalid NaN is #x7FC00000), its result flushed or not, as x86's exact value X (X86-EXACT-FP-BODY)
     flushed, and #x7FC00000 where X is x86's indefinite NaN and neither operand is: the only place they
     differ"
    (when (and (= w 32) (eq (car expr) 'if) (= (length expr) 4))
      (destructuring-bind (test nan rest) (cdr expr)
        (let* ((tail (if (and (consp rest) (eq (car rest) 'wrap) (eql (second rest) 32)) (third rest) rest))
               (flush (and (consp tail) (eq (car tail) 'fftz)))
               (op-form (if flush (third tail) tail)))
          (when (and (consp op-form) (member (car op-form) '(fadd fsub fmul fdiv)) (= (length op-form) 5)
                     (eq (second op-form) :f32) (keywordp (third op-form))
                     (consp test) (eq (car test) 'or) (= (length test) 3)
                     (equal (second test) `(fnan-p :f32 ,(fourth op-form)))
                     (equal (third test) `(fnan-p :f32 ,(fifth op-form)))
                     (consp nan) (eq (car nan) 'fquiet) (eq (second nan) :f32))
            (destructuring-bind (op fmt mode a b) op-form
              (declare (ignore fmt))
              ;; the NaN arm: the first NaN of A, B quieted, however its tests are written
              (let ((first-nan (simp (third nan))))
                (when (equal (simp (static-fold (simp `(if (fnan-p :f32 ,a) ,a ,b))))
                             (simp (static-fold (simp (cond-as-if first-nan)))))
                  (let* ((x (x86-exact-fp-body op mode a b :f32)) (ind +x86-indefinite-f32+)
                         (out (if flush `(if (= (logand ,x #x7F800000) 0) (logand ,x #x80000000) ,x) x)))
                    (list `(if (= ,x ,ind) (if (= ,a ,ind) ,x (if (= ,b ,ind) ,x #x7FC00000)) ,out)))))))))))

  (defun x86-lane-default-nan-alternatives (expr w)
    "a guest's binary64 lane (OP :f64 MODE A B) of fadd fsub fmul fdiv, or (ffma :f64 MODE A B C), whose
     NaN results are the primitive's own, the kit's default NaN (the SPU's doubles), as x86's exact value
     X (X86-EXACT-FP-BODY, X86-EXACT-FMA-BODY) where the result is no NaN, and that NaN where an operand is
     one or the operation is invalid: the two differ only in which NaN a NaN result is. The test reads the
     operands, as X's own tests do, so the prover never reads a host result where it is a NaN"
    (when (and (= w 64) (consp expr) (eq (second expr) :f64) (keywordp (third expr)))
      (let* ((ops (cdddr expr))
             (x (case (car expr)
                  ((fadd fsub fmul fdiv)
                   (and (= (length ops) 2) (x86-exact-fp-body (car expr) (third expr) (first ops) (second ops) :f64)))
                  (ffma (and (= (length ops) 3)
                             (x86-exact-fma-body (third expr) (first ops) (second ops) (third ops) :f64)))))
             ;; the invalid cases (X86-FP-INVALID's, X86-EXACT-FMA-BODY's), signs compared by their bits
             (sign-differs (lambda (&rest vs) `(/= (logand (logxor ,@vs) ,(ash 1 63)) 0)))
             (invalid (and x (destructuring-bind (a b &optional c) ops
                               (case (car expr)
                                 (fadd `(and (finf-p :f64 ,a) (finf-p :f64 ,b) ,(funcall sign-differs a b)))
                                 (fsub `(and (finf-p :f64 ,a) (finf-p :f64 ,b) (not ,(funcall sign-differs a b))))
                                 (fmul `(or (and (finf-p :f64 ,a) (fzero-p :f64 ,b)) (and (fzero-p :f64 ,a) (finf-p :f64 ,b))))
                                 (fdiv `(or (and (finf-p :f64 ,a) (finf-p :f64 ,b)) (and (fzero-p :f64 ,a) (fzero-p :f64 ,b))))
                                 (t `(or (and (finf-p :f64 ,a) (fzero-p :f64 ,b)) (and (fzero-p :f64 ,a) (finf-p :f64 ,b))
                                         (and (or (finf-p :f64 ,a) (finf-p :f64 ,b)) (finf-p :f64 ,c)
                                              ,(funcall sign-differs a b c)))))))))
        (when x
          (list `(if (or ,@(mapcar (lambda (v) `(fnan-p :f64 ,v)) ops) ,invalid) #x7FF8000000000000 ,x))))))

  (defun x86-lane-alternatives (expr kind)
    "other spellings of EXPR as a lane of KIND (of width w): identities of the
     core vocabulary, true on any host, over w-bit lane values (proved in
     tests/isel/spux86.lisp):
       a count n >= 0 known at translation: (wrap w (ash x n)) is 0 past
       the lane, (ash x (- n)) of a w-bit x too, and (ash (sext w x) (- n))
       is the sign past it;
       (> x y) of w-bit x, y is the signed comparison of x and y with their
       sign bits flipped, (< x y) likewise;
       (sext k x) of a lane is x shifted left by w - k, then arithmetically
       right by as much;
       (rotl w x n) is (logior (ash x n) (ash x (- n w))) cut to the lane"
    (when (and (x86-lane-kind-width kind) (consp expr))
      (let* ((w (x86-lane-kind-width kind)) (top (ash 1 (1- w)))
             ;; the float exact cases (fexact.lisp)
             (out (append (and (= w 64) (reverse (fexact-alternatives expr)))
                          (x86-lane-flush-alternatives expr w)
                          (x86-lane-default-nan-alternatives expr w)
                          (x86-lane-nan-rule-alternatives expr w)
                          (x86-lane-fma-rule-alternatives expr w)
                          (x86-lane-cmp-alternatives expr w))))
        ;; a reader of single precision off the quotient to nearest even
        ;; (fexact.lisp): its value is no binary64, so a lane of any width,
        ;; and in a choice's test as well
        (let ((read (fexact-single-read expr)))
          (when read (push read out)))
        (when (and (eq (car expr) 'if) (= (length expr) 4))
          (let ((test (fexact-single-read-test (second expr))))
            (when test (push `(if ,test ,(third expr) ,(fourth expr)) out))))
        (labels ((fits (x)
                   ;; a value of at most w bits
                   (cond ((member x *x86-lane-leaves*) t)
                         ((integerp x) (<= 0 x (1- (ash 1 w))))
                         ((and (consp x) (eq (car x) 'if) (= (length x) 4)) (and (fits (third x)) (fits (fourth x))))
                         (t (let ((u (uwidth x))) (and u (<= u w))))))
                 (count-p (n) (or (fits n) (multiple-value-bind (lo) (const-range n) (and lo (>= lo 0)))))
                 (neg-count (y) (cond ((and (integerp y) (< y 0)) (- y))
                                      ((and (consp y) (eq (car y) '-) (= (length y) 2) (count-p (second y)))
                                       (second y)))))
          ;; left shift
          (when (and (eq (car expr) 'wrap) (eql (second expr) w) (consp (third expr))
                     (eq (car (third expr)) 'ash) (count-p (third (third expr))))
            (let ((x (second (third expr))) (n (third (third expr))))
              (push `(if (> ,n ,(1- w)) 0 (wrap ,w (ash ,x ,n))) out)))
          ;; logical right shift of a lane
          (when (and (eq (car expr) 'ash) (neg-count (third expr)) (fits (second expr)))
            (let ((n (neg-count (third expr))))
              (push `(if (> ,n ,(1- w)) 0 (wrap ,w (ash ,(second expr) (- ,n)))) out)
              (push `(wrap ,w (ash ,(second expr) (- ,n))) out)))
          ;; arithmetic right shift of a lane: the count clamped to w, once (a
          ;; count already clamped is not again: an if of known values is
          ;; itself known, and the clamp of a clamp would nest without end)
          (when (and (eq (car expr) 'wrap) (eql (second expr) w) (consp (third expr))
                     (eq (car (third expr)) 'ash) (neg-count (third (third expr)))
                     (consp (second (third expr))) (eq (car (second (third expr))) 'sext)
                     (eql (second (second (third expr))) w))
            (let ((x (second (third expr))) (n (neg-count (third (third expr)))))
              (unless (and (consp n) (eq (car n) 'if) (= (length n) 4) (equal (second n) `(> ,(fourth n) ,(1- w)))
                           (eql (third n) w))
                (push `(wrap ,w (ash ,x (- (if (> ,n ,(1- w)) ,w ,n)))) out))))
          ;; unsigned comparisons of w-bit values as signed ones of the
          ;; values with their sign bits flipped
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                     (member (car (second expr)) '(> <)) (= (length (second expr)) 3))
            (destructuring-bind (op a b) (second expr)
              (flet ((lane-p (v) (or (member v *x86-lane-leaves*)
                                     (and (consp v) (eq (car v) 'wrap) (integerp (second v)) (<= (second v) w))))
                     (flip (v) `(sext ,w (logxor ,v ,top))))
                (when (and (lane-p a) (lane-p b))
                  (push `(if (,op ,(flip a) ,(flip b)) ,(third expr) ,(fourth expr)) out)))))
          ;; a negation: a difference from 0
          (when (and (eq (car expr) '-) (= (length expr) 2))
            (push `(- 0 ,(second expr)) out))
          ;; an associative operation of more than two operands: nested pairs
          (when (and (member (car expr) '(logand logior logxor + * -)) (> (length expr) 3))
            (push (reduce (lambda (a b) (list (car expr) a b)) (cdr expr)) out))
          ;; a commutative operation's two operands the other way round
          (when (and (member (car expr) '(logand logior logxor + *)) (= (length expr) 3))
            (push (list (car expr) (third expr) (second expr)) out))
          (when (and (eq (car expr) 'wrap) (eql (second expr) w) (consp (third expr))
                     (member (car (third expr)) '(+ *)) (= (length (third expr)) 3))
            (push `(wrap ,w (,(car (third expr)) ,(third (third expr)) ,(second (third expr)))) out))
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                     (eq (car (second expr)) '=) (= (length (second expr)) 3))
            (push `(if (= ,(third (second expr)) ,(second (second expr))) ,(third expr) ,(fourth expr)) out))
          ;; a complement is an exclusive or with all ones
          (when (and (eq (car expr) 'wrap) (eql (second expr) w) (consp (third expr))
                     (eq (car (third expr)) 'lognot))
            (push `(logxor ,(second (third expr)) ,(1- (ash 1 w))) out))
          ;; a bit field of a lane: a right shift, then a mask
          (when (and (eq (car expr) 'bit-field) (integerp (third expr)) (integerp (fourth expr))
                     (<= (+ (third expr) (fourth expr)) w))
            (let ((x (second expr)) (k (third expr)) (m (fourth expr)))
              (cond ((= (+ k m) w) (push `(wrap ,w (ash ,x (- ,k))) out))
                    ((= k 0) (push `(logand ,x ,(1- (ash 1 m))) out))
                    (t (push `(logand (wrap ,w (ash ,x (- ,k))) ,(1- (ash 1 m))) out)))))
          (when (and (eq (car expr) 'wrap) (integerp (second expr)) (< (second expr) w))
            (push `(logand ,(third expr) ,(1- (ash 1 (second expr)))) out))
          ;; a signed comparison read the other way round
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                     (eq (car (second expr)) '<) (= (length (second expr)) 3))
            (push `(if (> ,(third (second expr)) ,(second (second expr))) ,(third expr) ,(fourth expr)) out))
          ;; the sign extension of a lane's top k bits: an arithmetic right shift
          (let ((se (if (and (eq (car expr) 'wrap) (eql (second expr) w)) (third expr) expr)))
            (when (and (consp se) (eq (car se) 'sext) (integerp (second se)) (< (second se) w)
                       (consp (third se)) (eq (car (third se)) 'bit-field)
                       (eql (third (third se)) (- w (second se))) (eql (fourth (third se)) (second se)))
              (push `(wrap ,w (ash (sext ,w ,(second (third se))) (- ,(- w (second se))))) out)))
          ;; a narrow sign extension
          (let ((se (if (and (eq (car expr) 'wrap) (eql (second expr) w)) (third expr) expr)))
            (when (and (consp se) (eq (car se) 'sext) (integerp (second se)) (< (second se) w))
              (let ((k (second se)) (x (third se)))
                (push `(wrap ,w (ash (sext ,w (wrap ,w (ash ,x ,(- w k)))) (- ,(- w k)))) out)
                (when (= w 64)
                  (push `(wrap ,w (- (logxor (logand ,x ,(1- (ash 1 k))) ,(ash 1 (1- k))) ,(ash 1 (1- k)))) out)))))
          ;; absolute difference of two unsigned lanes: max - min (pmaxub/pminub + psubb)
          (when (and (eq (car expr) 'abs) (= (length expr) 2) (consp (second expr))
                     (eq (car (second expr)) '-) (= (length (second expr)) 3)
                     (fits (second (second expr))) (fits (third (second expr))))
            (let ((a (second (second expr))) (b (third (second expr))))
              (push `(wrap ,w (- (if (> ,a ,b) ,a ,b) (if (< ,a ,b) ,a ,b))) out)))
          ;; arithmetic right shift of a signed product that fits in signed w bits (e.g. mpys)
          (when (and (eq (car expr) 'wrap) (eql (second expr) w) (consp (third expr))
                     (eq (car (third expr)) 'ash) (neg-count (third (third expr)))
                     (consp (second (third expr))) (eq (car (second (third expr))) '*)
                     (= (length (second (third expr))) 3))
            (destructuring-bind (a b) (cdr (second (third expr)))
              (when (and (consp a) (eq (car a) 'sext) (integerp (second a))
                         (consp b) (eq (car b) 'sext) (integerp (second b))
                         (<= (+ (second a) (second b)) w))
                (push `(wrap ,w (ash (sext ,w (wrap ,w (* ,a ,b))) (- ,(neg-count (third (third expr)))))) out))))
          ;; carry-out of x + y + ci (ci in {0, 1}): (x > wrap(x+y)) or (wrap(x+y) > wrap(x+y+ci))
          (when (and (eq (car expr) 'carry-out) (= (length expr) 5) (eql (second expr) w)
                     (fits (third expr)) (fits (fourth expr)))
            (let* ((x (third expr)) (y (fourth expr)) (ci (fifth expr))
                   (s `(wrap ,w (+ ,x ,y))))
              (push `(b2i (or (> ,x ,s) (> ,s (wrap ,w (+ ,s ,ci))))) out)))
          ;; borrow-generate y >= x + (1 - ci) (ci in {0, 1}): ci=1 -> not(x > y), ci=0 -> y > x
          (when (and (eq (car expr) 'b2i) (= (length expr) 2) (consp (second expr))
                     (eq (car (second expr)) '>=) (= (length (second expr)) 3)
                     (fits (second (second expr)))
                     (consp (third (second expr))) (eq (car (third (second expr))) '+)
                     (= (length (third (second expr))) 3) (fits (second (third (second expr))))
                     (consp (third (third (second expr)))) (eq (car (third (third (second expr)))) '-)
                     (eql (second (third (third (second expr)))) 1))
            (let ((y (second (second expr)))
                  (x (second (third (second expr))))
                  (ci (third (third (third (second expr))))))
              (push `(if (= ,ci 0) (if (> ,y ,x) 1 0) (if (> ,x ,y) 0 1)) out)))
          ;; a lane holds its value modulo 2^w, as every lane operand is read
          (cond ((and (eq (car expr) 'wrap) (eql (second expr) w)) (push (third expr) out))
                ((not (member (car expr) '(if bit-field))) (push `(wrap ,w ,expr) out)))
          ;; a 0/1 lane: the all-ones lane of the test shifted down
          (when (eq (car expr) 'b2i)
            (push `(wrap ,w (ash (if ,(second expr) ,(1- (ash 1 w)) 0) (- ,(1- w)))) out))
          ;; >= and <= are the other comparison with the outcomes swapped,
          ;; and a choice of 0 or all ones the other way round an exclusive or
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                     (member (car (second expr)) '(>= <=)) (= (length (second expr)) 3))
            (destructuring-bind (op a b) (second expr)
              (push `(if (,(if (eq op '>=) '< '>) ,a ,b) ,(fourth expr) ,(third expr)) out)))
          (when (and (eq (car expr) 'if) (= (length expr) 4) (eql (third expr) 0) (eql (fourth expr) (1- (ash 1 w))))
            (push `(logxor (if ,(second expr) ,(1- (ash 1 w)) 0) ,(1- (ash 1 w))) out))
          ;; a lane of a whole register at an index below the lane count: the
          ;; index with its top bit clear, a gather's spelling (PSHUFB's lane)
          (when (and (eq (car expr) 'lane-le) (eql (second expr) w) (= w 8)
                     (not (and (consp (fourth expr)) (eq (car (fourth expr)) 'logand) (eql (third (fourth expr)) 15))))
            (multiple-value-bind (lo hi) (x86-lane-range (fourth expr) w)
              (when (and lo (>= lo 0) (<= hi 15))
                (push `(if (= (logand ,(fourth expr) 128) 128) 0 (lane-le 8 ,(third expr) (logand ,(fourth expr) 15))) out))))
          ;; a two-table byte gather selected by bit 4 of an index (e.g. big-endian
          ;; lane-be via idx = 15 - (x & 15) -> k = x ^ 15 preserves bit 4 and flips 0..3)
          (when (and (= w 8) (eq (car expr) 'if) (= (length expr) 4)
                     (consp (second expr)) (eq (car (second expr)) 'logbitp) (eql (second (second expr)) 4)
                     (consp (third expr)) (eq (car (third expr)) 'lane-le) (eql (second (third expr)) 8)
                     (consp (fourth expr)) (eq (car (fourth expr)) 'lane-le) (eql (second (fourth expr)) 8)
                     (equal (fourth (third expr)) (fourth (fourth expr))))
            (let* ((x (third (second expr)))
                   (hi-tbl (third (third expr)))
                   (lo-tbl (third (fourth expr)))
                   (idx (fourth (third expr)))
                   (u (if (and (consp idx) (eq (car idx) 'wrap) (eql (second idx) 8)) (third idx) idx)))
              (cond ((or (equal u `(bit-field ,x 0 4)) (equal u `(logand ,x 15)))
                     (push `(if (= (logand ,x 16) 16) (lane-le 8 ,hi-tbl (logand ,x 15)) (lane-le 8 ,lo-tbl (logand ,x 15))) out))
                    ((and (consp u) (eq (car u) '-) (eql (second u) 15)
                          (or (equal (third u) `(bit-field ,x 0 4)) (equal (third u) `(logand ,x 15))))
                     (let ((k `(logxor ,x 15)))
                       (push `(if (= (logand ,k 16) 16) (lane-le 8 ,hi-tbl (logand ,k 15)) (lane-le 8 ,lo-tbl (logand ,k 15))) out))))))
          ;; a bit field compared with a constant: the masked lane compared
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                     (eq (car (second expr)) '=) (consp (second (second expr)))
                     (eq (car (second (second expr))) 'bit-field) (integerp (third (second expr)))
                     (integerp (third (second (second expr)))) (integerp (fourth (second (second expr)))))
            (destructuring-bind (x k m) (cdr (second (second expr)))
              (push `(if (= (logand ,x ,(ash (1- (ash 1 m)) k)) ,(ash (third (second expr)) k)) ,(third expr) ,(fourth expr)) out)))
          ;; a bit tested: the masked lane against 0; a bit index the index vectors give, a constant
          ;; vector of masks (fsm)
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                     (eq (car (second expr)) 'logbitp)
                     (or (integerp (second (second expr))) (x86-constant-lane-p (second (second expr)))))
            (let ((k (second (second expr))))
              (push `(if (= (logand ,(third (second expr)) ,(if (integerp k) (ash 1 k) `(ash 1 ,k))) 0)
                         ,(fourth expr) ,(third expr))
                    out)))
          ;; a bit of a lane: shifted down and masked
          (when (and (eq (car expr) 'bit-at) (integerp (third expr)) (< (third expr) w))
            (push `(logand (wrap ,w (ash ,(second expr) (- ,(third expr)))) 1) out))
          ;; a choice on a negation or an inequality: the outcomes swapped
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr)))
            (cond ((and (eq (car (second expr)) 'not) (= (length (second expr)) 2))
                   (push `(if ,(second (second expr)) ,(fourth expr) ,(third expr)) out))
                  ((and (eq (car (second expr)) '/=) (= (length (second expr)) 3))
                   (push `(if (= ,@(cdr (second expr))) ,(fourth expr) ,(third expr)) out))))
          ;; a choice on a float zero test or comparison: on its bits (fexact.lisp)
          (when (and (eq (car expr) 'if) (= (length expr) 4))
            (let ((spelled (fexact-spell-test (second expr))))
              (when spelled (push `(if ,spelled ,(third expr) ,(fourth expr)) out))))
          ;; a choice on a disjunction or a conjunction: two choices
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                     (member (car (second expr)) '(or and)) (>= (length (second expr)) 3))
            ;; the first operand, then the rest as one (of two, itself)
            (destructuring-bind (op p &rest qs) (second expr)
              (let ((q (if (cdr qs) (cons op qs) (car qs))))
                (push (if (eq op 'or)
                          `(if ,p ,(third expr) (if ,q ,(third expr) ,(fourth expr)))
                          `(if ,p (if ,q ,(third expr) ,(fourth expr)) ,(fourth expr)))
                      out))))
          ;; an unsigned comparison of values below 2^(w-1): the signed one
          (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                     (member (car (second expr)) '(< >)) (= (length (second expr)) 3))
            (destructuring-bind (op a b) (second expr)
              (flet ((small (v) (let ((u (x86-lane-uwidth v))) (and u (< u w)))))
                (when (and (small a) (small b) (not (and (consp a) (eq (car a) 'sext))))
                  (push `(if (,op (sext ,w ,a) (sext ,w ,b)) ,(third expr) ,(fourth expr)) out)))))
          ;; a choice between two lanes: each masked by the test's all-ones lane
          (when (and (eq (car expr) 'if) (= (length expr) 4)
                     (not (and (member (third expr) (list 0 (1- (ash 1 w))))
                               (member (fourth expr) (list 0 (1- (ash 1 w)))))))
            (let ((m `(if ,(second expr) ,(1- (ash 1 w)) 0)))
              (push `(logior (logand ,m ,(third expr)) (logand (wrap ,w (lognot ,m)) ,(fourth expr))) out)))
          ;; two lanes A and B shifted together by N below w, A the high half (left) or the low one (right): the
          ;; pair as one 2w-bit value shifted and cut to a lane, as VPSHLD and VPSHRD spell it
          (when (and (eq (car expr) 'logior) (= (length expr) 3))
            (destructuring-bind (p q) (cdr expr)
              (flet ((shl-of (e) (and (consp e) (eq (car e) 'wrap) (eql (second e) w) (consp (third e))
                                      (eq (car (third e)) 'ash) (fits (second (third e)))
                                      (list (second (third e)) (third (third e)))))
                     (shr-of (e) (and (consp e) (eq (car e) 'ash) (fits (second e)) (neg-count (third e))
                                      (list (second e) (neg-count (third e))))))
                (dolist (pair (list (list p q) (list q p)))
                  (let ((l (shl-of (first pair))) (r (shr-of (second pair))))
                    (when (and l r)
                      (destructuring-bind (a n) l
                        (destructuring-bind (b m) r
                          (multiple-value-bind (lo hi) (const-range n)
                            (when (and lo (>= lo 0) (< hi w))
                              ;; left: N and M = w - N
                              (when (equal (simp m) (simp `(- ,w ,n)))
                                (push `(bit-field (ash (logior (ash ,a ,w) ,b) (logand ,n ,(1- w))) ,w ,w) out))))
                          (multiple-value-bind (lo hi) (const-range m)
                            (when (and lo (>= lo 0) (< hi w))
                              ;; right: B shifted down by M, A's low bits above it, N = w - M
                              (when (equal (simp n) (simp `(- ,w ,m)))
                                (push `(wrap ,w (ash (logior (ash ,a ,w) ,b) (- (logand ,m ,(1- w))))) out))))))))))))
          ;; a rotate
          (when (and (eq (car expr) 'rotl) (eql (second expr) w))
            (let ((x (third expr)) (n (fourth expr)))
              (when (and (consp n) (eq (car n) 'bit-field) (eql (third n) 0) (integerp (fourth n)))
                (push `(rotl ,w ,x (logand ,(second n) ,(1- (ash 1 (fourth n))))) out))
              (push `(logior (wrap ,w (ash ,x ,n)) (ash ,x (- (- ,w ,n)))) out)
              (let ((u (uwidth n)))
                (when (and u (<= (ash 1 u) w))
                  (push `(logior (wrap ,w (ash ,x ,n)) (ash ,x (- (wrap ,w (- ,w ,n))))) out))))))
        (nreverse out))))

  ;; ---- a lane map covered lane by lane (the :x86 table's :lane-cover) ------------------

  (defvar *x86-v128-memo* nil
    "an EQ table: a lane plan node -> its :v128 plan, so a subplan the lane
     plan repeats is one list in the :v128 plan too (the tree, as equal as
     before, is built and compared in time of its distinct nodes)")

  (defun x86-lane-plan-v128 (plan kind w args)
    "a lane PLAN of width W as the :v128 plan doing it on whole registers:
     each form the same, a lane variable the plan of its operand (ARGS,
     alist), a lane known at translation its value splatted, an immediate
     itself"
    (if (and *x86-v128-memo* (consp plan) (eq (car plan) :op))
        (or (gethash plan *x86-v128-memo*)
            (setf (gethash plan *x86-v128-memo*) (x86-lane-plan-v128-1 plan kind w args)))
        (x86-lane-plan-v128-1 plan kind w args)))

  (defun x86-lane-plan-v128-1 (plan kind w args)
    (cond ((null plan) nil)
          ((eq (car plan) :leaf)
           (let ((x (second plan)))
             (cond ((and (eq kind :v128) (assoc x args)) (cdr (assoc x args)))
                   ((not (x86-lane-kind-width kind)) plan)
                   ((assoc x args) (cdr (assoc x args)))
                   ((x86-constant-lane-p x) (list :leaf (x86-lane-constant x w)))
                   (t (list :leaf `(vsplat ,w ,x))))))
          ((eq (car plan) :static)
           (list :static (second plan) (x86-lane-plan-v128 (third plan) kind w args)
                 (x86-lane-plan-v128 (fourth plan) kind w args)))
          (t (list* :op (second plan) :v128
                    (mapcar (lambda (k) (if (x86-lane-kind-width k) :v128 k)) (fourth plan))
                    (loop for c in (cddddr plan) for k in (fourth plan)
                          collect (x86-lane-plan-v128 c k w args))))))

  ;; ---- a byte gather by a constant control (the :lane-cover too) ----------------------
  ;; A 128-bit value each of whose bytes is a byte of one other value or 0, by
  ;; a map known when the guest instruction is translated (a byte swap, a
  ;; rotate or shift by whole bytes of a known count), is that value through a
  ;; tile that gathers bytes by a constant control: a :v128 tile each of whose
  ;; result bytes reads the same byte of its control operand and any byte of
  ;; its data operand (PSHUFB, as its SDM body says); the control is found byte
  ;; by byte by running the tile's body on candidate bytes, not written.

  (defvar *x86-opaque* nil "((subexpression . symbol) ...): the operands X86-GATHER-MAP read as opaque")

  (defun x86-opaque-operands (x)
    "X with every subexpression that is not a byte-level form (a register, a
     load ...) as a symbol of *X86-OPAQUE*"
    (cond ((integerp x) x)
          ((and (consp x) (member (car x) '(dpb bit-field wrap ldb logand logior logxor lognot if bswap byte))
                (not (eq (car x) 'quote)))
           (cons (car x) (mapcar #'x86-opaque-operands (cdr x))))
          ((and (consp x) (eq (car x) 'ash) (not (free-symbols-p (third x))))
           (list 'ash (x86-opaque-operands (second x)) (third x)))
          ((and (consp x) (eq (car x) 'rotl) (not (free-symbols-p (fourth x))))
           (list 'rotl (second x) (x86-opaque-operands (third x)) (fourth x)))
          (t (or (cdr (assoc x *x86-opaque* :test #'equal))
                 (let ((v (intern (format nil "OPQ~D" (length *x86-opaque*)) :isel)))
                   (push (cons x v) *x86-opaque*)
                   v)))))

  (defun x86-gather-map (expr)
    "-> the 16 source bytes of EXPR (byte k from byte j of the one operand: j,
     or nil for a byte 0) and that operand, when EXPR is such a byte gather"
    (let* ((*x86-opaque* nil)
           (e (x86-opaque-operands expr))
           (ops (mapcar #'cdr *x86-opaque*)))
      (when (= (length ops) 1)
        (catch 'not-lanes
          (let ((*x86-lane-memo* (make-hash-table :test 'eq)) (map nil)
                ;; the operand's bits from its width up are 0 (a quadword shifted right)
                (u (uwidth (car (first *x86-opaque*)))))
            (dotimes (k 16)
              (let ((b (simp (x86-lane-field e (* 8 k) 8 ops nil))))
                (cond ((eql b 0) (push nil map))
                      ((and (consp b) (eq (car b) 'bit-field) (eq (second b) (car ops))
                            (integerp (third b)) (eql (fourth b) 8) (= (mod (third b) 8) 0))
                       (cond ((and u (>= (third b) u)) (push nil map))
                             ((< (third b) 128) (push (floor (third b) 8) map))
                             (t (throw 'not-lanes nil))))
                      (t (throw 'not-lanes nil)))))
            (values (nreverse map) (car (first *x86-opaque*))))))))

  (defvar *x86-gather-tiles* nil "(tiles . ((tile data control) ...))")

  (defun x86-gather-tiles ()
    "((tile data-param control-param) ...): the :v128 tiles of two :v128
     operands each of whose result bytes k reads byte k of the control and
     bytes of the data only"
    (let ((tiles (x86-tiles)))
      (unless (eq (car *x86-gather-tiles*) tiles)
        (setq *x86-gather-tiles*
              (cons tiles
                    (loop for tl in tiles
                          for f = (and (symbolp (getf tl :op)) (eq (getf tl :rkind) :v128)
                                       (equal (getf tl :okinds) '(:v128 :v128))
                                       (not (getf tl :finite)) (isa.x86:find-x86-form (getf tl :op)))
                          for g = (and f (loop for (d c) in (list (getf tl :params) (reverse (getf tl :params)))
                                               when (x86-gather-tile-p f d c) return (list tl d c)))
                          when g collect g))))
      (cdr *x86-gather-tiles*)))

  (defun x86-form-bytes (f binds &optional only)
    "the 16 result bytes of form F with the operands of BINDS ((name . value) ...)
     put in, each read by X86-LANE-FIELD (with ONLY, that byte alone, the
     others nil); nil when they cannot be read"
    (let* ((ops (isa.x86:x86f-operands f))
           (dest (find-if (lambda (o) (member (fifth o) '(:w :rw))) ops))
           (vecs (remove-if (lambda (v) (assoc v binds)) (mapcar #'first (remove-if-not #'x86-vec-operand-p ops)))))
      (catch 'not-lanes
        (let* ((*x86-lane-memo* (make-hash-table :test 'eq))
               (start (mapcar (lambda (o) (cons (first o) (or (cdr (assoc (first o) binds)) (first o)))) ops))
               (env (x86-dag-run (isa.x86:x86f-body f) start))
               (e (cdr (assoc (first dest) env))))
          (loop for k below 16 collect (and (or (null only) (= k only)) (simp (x86-lane-field e (* 8 k) 8 vecs nil))))))))

  (defun x86-gather-tile-p (f data control)
    "does form F's result byte k read byte k of CONTROL and bytes of DATA only,
     a DATA byte at a position the control gives (a gather, not a lane-wise form)?"
    (let ((bytes (x86-form-bytes f nil)))
      (and bytes
           (some (lambda (b) (labels ((var (x) (cond ((atom x) nil)
                                                       ((and (eq (car x) 'bit-field) (eq (second x) data)
                                                             (not (integerp (third x))))
                                                        t)
                                                       (t (some #'var (cdr x))))))
                               (var b)))
                 bytes)
           (loop for k below 16 for b in bytes
                 always (labels ((ok (x)
                                   (cond ((atom x) t)
                                         ((and (eq (car x) 'bit-field) (eq (second x) control))
                                          (and (integerp (third x)) (<= (* 8 k) (third x)) (< (third x) (* 8 (1+ k)))))
                                         ((and (eq (car x) 'bit-field) (member (second x) (list data))) t)
                                         ((member x (list data control)) nil)
                                         (t (every #'ok (cdr x))))))
                          (ok b))))))

  (defvar *x86-gather-controls* nil "(((tile-op k source) . control byte) ...) found")

  (defun x86-gather-control (gt map)
    "the 128-bit control making gather tile GT, (tile data control), give
     MAP (X86-GATHER-MAP), found byte by byte among the byte values; nil
     when a byte has none"
    (let ((f (isa.x86:find-x86-form (getf (first gt) :op))) (c 0))
      (loop for k below 16 for want in map
            do (let* ((key (list (getf (first gt) :op) k want))
                      (hit (let ((known (assoc key *x86-gather-controls* :test #'equal)))
                             (if known
                                 (cdr known)
                                 (let ((v (loop for v below 256
                                                when (let ((b (nth k (x86-form-bytes f (list (cons (third gt) (ash v (* 8 k)))) k))))
                                                       (if want
                                                           (and (consp b) (eq (car b) 'bit-field) (eq (second b) (second gt))
                                                                (eql (third b) (* 8 want)) (eql (fourth b) 8))
                                                           (eql b 0)))
                                                  return v)))
                                   (push (cons key v) *x86-gather-controls*)
                                   v)))))
                 (unless hit (return-from x86-gather-control nil))
                 (setq c (logior c (ash hit (* 8 k))))))
      c))

  (defun x86-gather-count (expr)
    "the one subexpression of EXPR known at translation, not a constant, of at
     most 32 values (a rotate's or shift's count read off a field), or nil"
    (let ((found nil))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) nil)
                       ((and (static-p x) (free-symbols-p x)
                             (multiple-value-bind (lo hi) (const-range x) (and lo (<= (- hi lo) 31))))
                        (pushnew x found :test #'equal))
                       (t (mapc #'walk (cdr x))))))
        (walk expr))
      (and (= (length found) 1) (first found))))

  (defun x86-vec-gather-plan (maps n operand leaves memo)
    "-> cost and plan of OPERAND through the cheapest gather tile whose
     controls give each map of MAPS ((value . map) ...), the control the
     choice on N among them ((if (= n v) c ...))"
    (multiple-value-bind (oc oplan) (cover operand :v128 leaves memo)
      (when oc
        (let ((best nil) (best-plan nil))
          (dolist (gt (x86-gather-tiles) (values best best-plan))
            (let ((ctls (mapcar (lambda (vm) (x86-gather-control gt (cdr vm))) maps)))
              (when (every #'identity ctls)
                (let* ((tl (first gt))
                       (ctl (reduce (lambda (vc rest) `(if (= ,n ,(car vc)) ,(cdr vc) ,rest))
                                    (butlast (mapcar #'cons (mapcar #'car maps) ctls))
                                    :from-end t :initial-value (car (last ctls))))
                       (c (+ oc (funcall *tile-cost* (getf tl :op) :v128) (x86-leaf-cost 0 :v128))))
                  (when (or (null best) (< c best))
                    (setq best c
                          best-plan (list* :op (getf tl :op) :v128 '(:v128 :v128)
                                           (mapcar (lambda (p) (if (eq p (second gt)) oplan (list :leaf ctl)))
                                                   (getf tl :params)))))))))))))

  (defvar *x86-gather-byte-cache* (make-hash-table :test 'equal)
    "(tile-op k byte-val) -> source byte 0..15, :zero, or :other")

  (defun x86-gather-byte-gives (gt k byte-val want)
    "does gather tile GT, with control byte BYTE-VAL in lane K, produce WANT
     (a source byte index 0..15, or nil for zero)?"
    (let* ((op (getf (first gt) :op))
           (key (list op k byte-val))
           (got (multiple-value-bind (v hit) (gethash key *x86-gather-byte-cache*)
                  (if hit
                      v
                      (let* ((f (isa.x86:find-x86-form op))
                             (b (nth k (x86-form-bytes f (list (cons (third gt) (ash byte-val (* 8 k)))) k)))
                             (res (cond ((eql b 0) :zero)
                                        ((and (consp b) (eq (car b) 'bit-field) (eq (second b) (second gt))
                                              (integerp (third b)) (= (mod (third b) 8) 0) (eql (fourth b) 8))
                                         (floor (third b) 8))
                                        (t :other))))
                        (setf (gethash key *x86-gather-byte-cache*) res))))))
      (if want (eql got want) (eq got :zero))))

  (defun x86-gather-dyn-count (expr)
    "the one dynamic subexpression of EXPR (not static, not EXPR itself) whose
     value lies in 0..31 (a register byte-shift or byte-rotate count), or nil"
    (let ((found nil))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) nil)
                       ((and (not (eq x expr)) (not (static-p x))
                             (multiple-value-bind (lo hi) (const-range x)
                               (and lo (>= lo 0) (<= hi 31))))
                        (pushnew x found :test #'equal))
                       (t (mapc #'walk (cdr x))))))
        (walk expr))
      (and (= (length found) 1) (first found))))

  (defun x86-vec-gather-dyn-plan (maps n operand leaves memo)
    "-> cost and plan of OPERAND through the cheapest gather tile whose
     dynamic control vector (derived from N via byte arithmetic on an iota
     vector and verified against the tile's ISA semantics for every value in
     MAPS) reproduces MAPS; nil when none"
    (multiple-value-bind (oc oplan) (cover operand :v128 leaves memo)
      (when oc
        (let* ((iota #x0F0E0D0C0B0A09080706050403020100)
               (iota70 #x7F7E7D7C7B7A79787776757473727170)
               (candidates
                 (list
                  ;; rotate left by n bytes: ctrl[k] = (k - n) & 15
                  (cons (lambda (k v) (logand (- k v) 15))
                        `(vmap 8 (lambda (i s) (logand (wrap 8 (- i s)) 15)) ,iota (vsplat 8 ,n)))
                  ;; shift left by n bytes: ctrl[k] = wrap8(k - n) (bit 7 set when k < n)
                  (cons (lambda (k v) (logand (- k v) 255))
                        `(vmap 8 (lambda (i s) (wrap 8 (- i s))) ,iota (vsplat 8 ,n)))
                  ;; shift right by n bytes: ctrl[k] = wrap8(0x70 + k + n) (bit 7 set when k + n >= 16)
                  (cons (lambda (k v) (logand (+ #x70 k v) 255))
                        `(vmap 8 (lambda (i s) (wrap 8 (+ i s))) ,iota70 (vsplat 8 ,n)))))
               (best nil) (best-plan nil))
          (dolist (gt (x86-gather-tiles) (values best best-plan))
            (dolist (cand candidates)
              (when (loop for (v . m) in maps
                          always (loop for k below 16 for want in m
                                       always (x86-gather-byte-gives gt k (funcall (car cand) k v) want)))
                (multiple-value-bind (cc cplan) (cover (cdr cand) :v128 leaves memo)
                  (when cc
                    (let* ((tl (first gt))
                           (c (+ oc cc (funcall *tile-cost* (getf tl :op) :v128))))
                      (when (or (null best) (< c best))
                        (setq best c
                              best-plan (list* :op (getf tl :op) :v128 '(:v128 :v128)
                                               (mapcar (lambda (p) (if (eq p (second gt)) oplan cplan))
                                                       (getf tl :params)))))))))))))))

  (defun x86-vec-gather-cover (expr kind leaves memo)
    "-> cost and plan of EXPR, a byte gather of one value by a known map, as
     a gather tile on that value with a constant control; nil otherwise"
    (when (and (eq kind :v128) (consp expr) (member (car expr) '(bswap dpb logior ash ldb bit-field rotl wrap)))
      (multiple-value-bind (map operand) (x86-gather-map expr)
        ;; a map that depends on a count known at translation: one per value
        ;; (the whole expression reads as one opaque operand otherwise)
        (when (x86-gather-count expr)
          (setq map nil operand nil)
          (let ((n (x86-gather-count expr)))
            (when n
              (multiple-value-bind (lo hi) (const-range n)
                (let ((maps (loop for v from lo to hi
                                  collect (multiple-value-bind (m o) (x86-gather-map (simp (subst v n expr :test #'equal)))
                                            (and m (or (null operand) (equal o operand)) (setq operand o) (cons v m))))))
                  (when (every #'identity maps)
                    (return-from x86-vec-gather-cover
                      (x86-vec-gather-plan maps n operand leaves memo))))))))
        ;; a dynamic byte count in 0..31 (register rotate/shift by bytes)
        (when (and (or (null map) (equal map '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)))
                   (x86-gather-dyn-count expr))
          (setq map nil operand nil)
          (let ((n (x86-gather-dyn-count expr)))
            (multiple-value-bind (lo hi) (const-range n)
              (let ((maps (loop for v from lo to hi
                                collect (multiple-value-bind (m o) (x86-gather-map (simp (subst v n expr :test #'equal)))
                                          (and m (or (null operand) (equal o operand)) (setq operand o) (cons v m))))))
                (when (and operand (every #'identity maps))
                  (return-from x86-vec-gather-cover
                    (x86-vec-gather-dyn-plan maps n operand leaves memo)))))))
        (when (and map (not (equal map '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15))))
          (multiple-value-bind (oc oplan) (cover operand :v128 leaves memo)
            (when oc
              (let ((best nil) (best-plan nil))
                (dolist (gt (x86-gather-tiles))
                  (let ((ctl (x86-gather-control gt map)))
                    (when ctl
                      (let* ((tl (first gt))
                             (c (+ oc (funcall *tile-cost* (getf tl :op) :v128) (x86-leaf-cost ctl :v128))))
                        (when (or (null best) (< c best))
                          (setq best c
                                best-plan (list* :op (getf tl :op) :v128 '(:v128 :v128)
                                                 (mapcar (lambda (p) (if (eq p (second gt)) oplan (list :leaf ctl)))
                                                         (getf tl :params)))))))))
                (values best best-plan))))))))

  (defun x86-lane-normal (x)
    "a lane body with its LETs put in and its CONDs as IFs"
    (cond ((or (atom x) (eq (car x) 'quote)) x)
          ((and (member (car x) '(let let*)) (every #'consp (second x)))
           (let ((body (car (last x))))
             (dolist (b (reverse (second x))) (setq body (subst (second b) (first b) body)))
             (x86-lane-normal body)))
          ((eq (car x) 'cond)
           (x86-lane-normal (reduce (lambda (clause rest) (if (eq (car clause) t) (second clause)
                                                               `(if ,(car clause) ,(second clause) ,rest)))
                                    (cdr x) :from-end t :initial-value 0)))
          (t (cons (car x) (mapcar #'x86-lane-normal (cdr x))))))

  (defun x86-iota-p (a w)
    "-> :be or :le when A is the vector of lane indices of width W in that numbering"
    (let ((n (floor 128 w)) (be 0) (le 0))
      (dotimes (k n) (setq be (logior be (ash k (* w (- n 1 k)))) le (logior le (ash k (* w k)))))
      (cond ((eql a be) :be) ((eql a le) :le) (t nil))))

  (defvar *x86-whole-leaves* nil "the symbols standing for whole registers in a lane cover")

  (defun x86-lane-registers (parts)
    "PARTS, (w params body args), with each lane read (lane-le w V idx) at the
     lane's own index (a parameter over the index vector) as a lane of V, a
     parameter of its own; and each other V so read a symbol, -> the parts
     and ((symbol . V) ...) for the whole registers"
    (destructuring-bind (w params body args) parts
      (let* ((n (floor 128 w)) (body (x86-lane-normal body))
             (iotas (loop for p in params for a in args when (x86-iota-p a w) collect (cons p (x86-iota-p a w))))
             (own nil) (whole nil))
        (labels ((own-index-p (idx)
                   (some (lambda (io) (if (eq (cdr io) :le) (eq idx (car io))
                                          (equal idx `(- ,(1- n) ,(car io)))))
                         iotas))
                 (own-lane (r)
                   (or (cdr (assoc r own :test #'equal))
                       (let ((v (intern (format nil "OWN~D" (length own)) :isel)))
                         (push (cons r v) own) v)))
                 (sub-lane-offset (v idx)
                   ;; the bit offset in the lane of the v-bit lane IDX names, the same in every lane (lane k
                   ;; of the result reading inside lane k); nil when it is not
                   (let ((js (and iotas (x86-lane-values idx w params args))))
                     (when (and js (every #'integerp js))
                       (let ((offs (loop for j in js for k from 0
                                         collect (and (= (floor (* j v) w) k) (mod (* j v) w)))))
                         (and (every #'integerp offs) (every (lambda (o) (eql o (first offs))) offs)
                              (first offs))))))
                 (walk (x)
                   (cond ((or (atom x) (eq (car x) 'quote)) x)
                         ;; a lane at an index no lane computes: a scalar every lane reads alike
                         ;; (X86-LIFT-SCALARS splats it)
                         ((and (eq (car x) 'lane-le) (eql (second x) w) (not (member (third x) params))
                               (not (mentions-p (fourth x) params)) (static-p (fourth x)))
                          x)
                         ;; a narrower lane inside the lane's own, at one offset in every lane (sumb's
                         ;; bytes of its word): that bit field of the own lane
                         ((and (eq (car x) 'lane-le) (integerp (second x)) (< (second x) w)
                               (zerop (mod w (second x))) (not (member (third x) params))
                               (sub-lane-offset (second x) (fourth x)))
                          `(bit-field ,(own-lane (third x)) ,(sub-lane-offset (second x) (fourth x)) ,(second x)))
                         ((and (eq (car x) 'lane-le) (eql (second x) w) (not (member (third x) params)))
                          (if (own-index-p (fourth x))
                              (own-lane (third x))
                              (list 'lane-le w
                                    (or (cdr (assoc (third x) whole :test #'equal))
                                        (let ((v (intern (format nil "WHOLE~D" (length whole)) :isel)))
                                          (push (cons (third x) v) whole) v))
                                    (walk (fourth x)))))
                         (t (cons (car x) (mapcar #'walk (cdr x)))))))
          (let ((b (walk body)))
            (setq own (reverse own) whole (reverse whole))
            (values (list w (append params (mapcar #'cdr own)) b (append args (mapcar #'car own)))
                    (mapcar (lambda (c) (cons (cdr c) (car c))) whole)))))))

  (defun x86-lane-values (expr w params args)
    "the value of EXPR in each w-bit lane, lane 0 first, when it reads only
     the lane variables whose operand is a constant vector (an index vector);
     nil otherwise"
    (let ((consts (loop for p in params for a in args when (integerp a) collect (cons p a))))
      (when (and consts (not (mentions-p expr (set-difference params (mapcar #'car consts)))))
        (loop for k below (floor 128 w)
              for v = (sublis (mapcar (lambda (c) (cons (car c) (ldb (byte w (* w k)) (cdr c)))) consts) expr)
              unless (and (not (free-symbols-p v)) (static-p v)) return nil
              collect (eval v)))))

  (defun x86-lane-as-field (x)
    "X, a lane at a constant index ((lane-le 32 R 3)), as the bit field it is, which a byte
     gather reads as a value of R's bytes; X itself otherwise"
    (if (and (consp x) (eq (car x) 'lane-le) (integerp (second x)) (integerp (fourth x)))
        `(bit-field ,(third x) ,(* (second x) (fourth x)) ,(second x))
        x))

  (defun x86-narrow-bit-tests (w params body args)
    "BODY with each (logbitp K X) of a scalar X wider than the lane, K a
     function of the index vectors: where K stays below W in every lane, a
     test of (wrap W X), the bits it reads being a lane's (fsmh's preferred
     slot, which splats); where it stays below 128, a test of bit K mod W of
     X's lane K div W, a lane read by index (fsmb's mask, a gather)"
    (labels ((walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) x)
                     ((and (eq (car x) 'logbitp) (= (length x) 3) (not (mentions-p (third x) params))
                           ;; a value known at translation leaves the lanes constant (fsmbi's mask)
                           (not (static-p (third x)))
                           (let ((u (uwidth (third x)))) (and u (> u w))))
                      (let ((ks (x86-lane-values (second x) w params args)))
                        (cond ((and ks (every (lambda (k) (and (integerp k) (<= 0 k) (< k w))) ks))
                               (list 'logbitp (second x) (list 'wrap w (third x))))
                              ((and ks (every (lambda (k) (and (integerp k) (<= 0 k) (< k 128))) ks)
                                    (let ((u (uwidth (third x)))) (and u (<= u 128))))
                               (list 'logbitp `(logand ,(second x) ,(1- w))
                                     `(lane-le ,w ,(x86-lane-as-field (third x))
                                               (ash ,(second x) ,(- (integer-length (1- w)))))))
                              (t x))))
                     (t (cons (car x) (mapcar #'walk (cdr x)))))))
      ;; its LETs put in first: a LET's variable is no scalar, its value may read the lane (vperm's control)
      (walk (x86-lane-normal body))))

  (defun x86-lift-scalars (parts &optional (share t))
    "PARTS, (w params body args), with each value of the body that reads no
     lane and is not known at translation (a scalar of the registers, at
     most w bits) a lane variable of its own, its operand that value
     splatted: what every lane reads alike -> those parts, ((variable . its
     value's width) ...), and whether SHARE wrote a lifted value over another's
     variable (the lane cover tries both: one splat serves a shift of a pair,
     two serve two shifts by counts a lane cannot work out)"
    (destructuring-bind (w params body args) parts
      (let ((lifted nil) (body (x86-narrow-bit-tests w params body args)))
        (labels ((holds-p (x y)
                   ;; is Y a subform of X?
                   (or (equal x y) (and (consp x) (not (eq (car x) 'quote)) (some (lambda (e) (holds-p e y)) (cdr x)))))
                 (walk (x)
                   (cond ((or (atom x) (eq (car x) 'quote)) x)
                         ((and (not (mentions-p x params)) (not (static-p x))
                               (not (mentions-p x *x86-whole-leaves*))
                               (let ((u (uwidth x))) (and u (<= u w))))
                          (or (cdr (assoc x lifted :test #'equal))
                              (let ((v (intern (format nil "S~D" (length lifted)) :isel)))
                                (push (cons x v) lifted)
                                v)))
                         (t (cons (car x) (mapcar #'walk (cdr x)))))))
          (let ((b (walk body)) (shared nil))
            (setq lifted (reverse lifted))
            ;; a value that holds another lifted one (64 - n beside n) is written over that one's variable,
            ;; one splat for both, so the lane body keeps how they relate
            (loop
              (unless share (return))
              (let ((pair (loop for outer in lifted
                                thereis (loop for inner in lifted
                                              when (and (not (eq inner outer)) (not (equal (car inner) (car outer)))
                                                        (holds-p (car outer) (car inner)))
                                                return (cons outer inner)))))
                (unless pair (return))
                (destructuring-bind ((x . v) . (y . u)) pair
                  (setq b (subst (subst u y x :test #'equal) v b)
                        lifted (remove v lifted :key #'cdr)
                        shared t))))
            ;; and each lane variable's width, its value's: a splat's lane is the value itself
            (values (list w (append params (mapcar #'cdr lifted)) b
                          (append args (mapcar (lambda (l) `(vsplat ,w ,(car l))) lifted)))
                    (mapcar (lambda (l) (cons (cdr l) (uwidth (car l)))) lifted)
                    shared))))))

  ;; ---- a splat of a value the registers give (the :lane-cover too) ------------------
  ;; (vsplat w X), X not known at translation, is X in a register's low lane
  ;; through a tile that copies its operand's lane 0 into every lane of width
  ;; w (VPBROADCASTB ..., as their SDM bodies say)

  (defvar *x86-splat-tiles* nil "(tiles . ((tile width) ...))")

  (defun x86-splat-tiles ()
    "((tile w) ...): the :v128 tiles of one :v128 operand each of whose
     w-bit lanes is that operand's lane 0"
    (let ((tiles (x86-tiles)))
      (unless (eq (car *x86-splat-tiles*) tiles)
        (setq *x86-splat-tiles*
              (cons tiles
                    (loop for tl in tiles
                          for f = (and (symbolp (getf tl :op)) (eq (getf tl :rkind) :v128)
                                       (equal (getf tl :okinds) '(:v128)) (null (getf tl :lanes))
                                       (isa.x86:find-x86-form (getf tl :op)))
                          for bytes = (and f (x86-form-bytes f nil))
                          for src = (first (getf tl :params))
                          for w = (and bytes
                                       (loop for w in *x86-lane-widths*
                                             when (loop for k below 16 for b in bytes
                                                        always (equal b `(bit-field ,src ,(* 8 (mod k (floor w 8))) 8)))
                                               return w))
                          when w collect (list tl w)))))
      (cdr *x86-splat-tiles*)))

  (defun x86-vec-splat-cover (expr kind leaves memo)
    "-> cost and plan of EXPR, (vsplat w X) with X not known at translation,
     as a splat tile of width w on X held in a register's low lane"
    (when (and (eq kind :v128) (consp expr) (eq (car expr) 'vsplat) (integerp (second expr))
               (not (static-p (third expr))))
      (let ((w (second expr)) (best nil) (best-plan nil))
        (multiple-value-bind (xc xplan) (cover (simp `(wrap ,w ,(third expr))) :v128 leaves memo)
          (when xc
            (dolist (st (x86-splat-tiles) (values best best-plan))
              (when (= (second st) w)
                (let ((c (+ xc (funcall *tile-cost* (getf (first st) :op) :v128))))
                  (when (or (null best) (< c best))
                    (setq best c best-plan (list :op (getf (first st) :op) :v128 '(:v128) xplan)))))))))))

  (defun x86-binary64-p (x)
    "does X compute a binary64 operation (fadd fsub fmul fdiv ffma fsqrt of :f64)?"
    (and (consp x) (not (eq (car x) 'quote))
         (or (and (member (car x) '(fadd fsub fmul fdiv ffma fsqrt)) (eq (second x) :f64))
             (some #'x86-binary64-p (cdr x)))))

  (defun x86-gather-plan (plan map)
    "PLAN's value through the cheapest gather tile whose control gives MAP; nil when none"
    (let ((best nil) (best-plan nil))
      (dolist (gt (x86-gather-tiles) best-plan)
        (let ((ctl (x86-gather-control gt map)))
          (when ctl
            (let ((c (funcall *tile-cost* (getf (first gt) :op) :v128)))
              (when (or (null best) (< c best))
                (setq best c best-plan
                      (list* :op (getf (first gt) :op) :v128 '(:v128 :v128)
                             (mapcar (lambda (p) (if (eq p (second gt)) plan (list :leaf ctl)))
                                     (getf (first gt) :params)))))))))))

  (defun x86-vec-widened-cover (params body arg-plans)
    "-> cost and plan of BODY, a 32-bit lane over PARAMS (their operands'
     plans ARG-PLANS), computed in 64-bit lanes: each half of the operands'
     lanes zero-extended (a gather), the body covered at 64 bits on each, the
     low words of both packed (two gathers and an or); the cost counts a
     repeated subplan once (WRITES-SHARED-COST)"
    (let* ((tiles (x86-vec-width-tiles 64))
           (outer-uwidth *uwidth-leaf*)
           (lane-uwidth (lambda (x) (if (member x params) 32 (and outer-uwidth (funcall outer-uwidth x)))))
           (lane (let ((*tile-source* (lambda () tiles))
                       (*leaf-p* #'x86-vec-leaf-p) (*leaf-cost* #'x86-vec-leaf-cost)
                       (*alternatives* #'x86-lane-alternatives) (*lane-cover* nil) (*static-p* nil)
                       (*x86-lane-leaves* params) (*x86-constant-lanes* nil)
                       (*bind-target* (x86-finite-bind *bind-target*))
                       (*uwidth-leaf* lane-uwidth) (*range-leaf* lane-uwidth))
                   (multiple-value-list (cover body :lane64 params (make-hash-table :test 'equal)))))
           (por (find-if (lambda (tl) (equal (getf tl :body) (list 'logior (first (getf tl :params)) (second (getf tl :params)))))
                         (x86-vec-width-tiles 64))))
      (when (and (first lane) por)
        (flet ((half (k) (let ((m (make-list 16)))
                           (dotimes (j 4) (setf (nth j m) (+ (* 8 k) j) (nth (+ 8 j) m) (+ (* 8 k) 4 j)))
                           m)))
          (let* ((halves (loop for k below 2
                               collect (let ((args (mapcar (lambda (ap) (cons (car ap) (x86-gather-plan (cdr ap) (half k))))
                                                           arg-plans))
                                             (*x86-v128-memo* (make-hash-table :test 'eq)))
                                         (and (every #'cdr args)
                                              (x86-lane-plan-v128 (second lane) :lane64 64 args)))))
                 (lo-map (append '(0 1 2 3 8 9 10 11) (make-list 8)))
                 (hi-map (append (make-list 8) '(0 1 2 3 8 9 10 11)))
                 (lo (and (first halves) (x86-gather-plan (first halves) lo-map)))
                 (hi (and (second halves) (x86-gather-plan (second halves) hi-map))))
            (when (and lo hi)
              (let ((plan (list :op (getf por :op) :v128 '(:v128 :v128) lo hi)))
                ;; its subplans priced once each, as a variant's are (tile.lisp's WALK-SHARED)
                (values (writes-shared-cost (list (cons '(:v128) plan)) (lambda (target) (declare (ignore target)) :v128))
                        plan))))))))

  (defun x86-vec-host-tile (op)
    "the tile of form OP in the active tile source, or nil when absent on this host"
    (find op (funcall *tile-source*) :key (lambda (tl) (getf tl :op))))

  (defun x86-flatten-logior (expr)
    "all non-LOGIOR operands of a nested LOGIOR tree"
    (if (and (consp expr) (eq (car expr) 'logior))
        (mapcan #'x86-flatten-logior (cdr expr))
        (list expr)))

  (defun x86-bitgather-byte-src (x pos)
    "if X reads LE byte POS (0..15) of a 128-bit value SRC, -> SRC"
    (let ((u (if (and (consp x) (eq (car x) 'wrap) (eql (second x) 8)) (third x) x)))
      (cond ((and (consp x) (eq (car x) 'lane-le) (eql (second x) 8) (eql (fourth x) pos))
             (third x))
            ((and (consp u) (eq (car u) 'ash) (eql (third u) (- (* 8 pos))))
             (second u))
            ((and (= pos 0) (not (and (consp u) (eq (car u) 'ash))))
             u)
            (t nil))))

  (defun x86-bitgather-term (tm)
    "if TM extracts bit B (0..7) of byte J (0..15) of SRC placed at bit J, -> (values J SRC B)"
    (let ((pos 0) (val tm))
      (when (and (consp tm) (eq (car tm) 'ash) (= (length tm) 3) (integerp (third tm)) (<= 0 (third tm) 15))
        (setq pos (third tm) val (second tm)))
      (flet ((lane-bit (x)
               (cond ((and (consp x) (eq (car x) 'bit-at) (= (length x) 3) (integerp (third x)))
                      (values (second x) (third x)))
                     ((and (consp x) (eq (car x) 'bit-field) (= (length x) 4)
                           (integerp (third x)) (eql (fourth x) 1))
                      (values (second x) (third x)))
                     (t (values nil nil)))))
        (multiple-value-bind (inner b) (lane-bit val)
          (let ((s (and inner (<= 0 b 7) (x86-bitgather-byte-src inner pos))))
            (cond (s (values pos s b))
                  ((and inner (>= b (* 8 pos)) (< b (+ (* 8 pos) 8)))
                   (values pos inner (- b (* 8 pos))))
                  (t (values nil nil nil))))))))

  (defun x86-vec-bitgather-cover (expr kind leaves memo)
    "-> cost and plan of EXPR gathering the same bit (0..7) of all 16 LE bytes
     of one 128-bit value into bits 0..15 of KIND (:k64 or :i64); nil otherwise"
    (when (and (member kind '(:k64 :i64)) (consp expr) (member (car expr) '(logior wrap)))
      (let ((inner (if (and (eq (car expr) 'wrap) (integerp (second expr)) (>= (second expr) 16))
                       (third expr)
                       expr)))
        (when (and (consp inner) (eq (car inner) 'logior))
          (let ((terms (x86-flatten-logior inner)))
            (when (= (length terms) 16)
              (let ((src nil) (bit nil) (seen 0) (ok t))
                (dolist (tm terms)
                  (multiple-value-bind (pos s b) (x86-bitgather-term tm)
                    (unless (and pos (not (logbitp pos seen)) (or (null src) (equal s src)) (or (null bit) (= b bit)))
                      (setq ok nil)
                      (return))
                    (setq src s bit b seen (logior seen (ash 1 pos)))))
                (when (and ok (= seen #xFFFF))
                  (multiple-value-bind (sc splan) (cover src :v128 leaves memo)
                    (when sc
                      (let ((vcost sc) (vplan splan))
                        (when (< bit 7)
                          (let ((sh (or (x86-vec-host-tile 'isa.x86::vpsllw.xmm.xmm.imm8)
                                        (x86-vec-host-tile 'isa.x86::psllw.xmm.imm8))))
                            (unless sh (return-from x86-vec-bitgather-cover (values nil nil)))
                            (incf vcost (funcall *tile-cost* (getf sh :op) :v128))
                            (setq vplan (list :op (getf sh :op) :v128 '(:v128 (:imm 8 :zext))
                                              vplan (list :leaf (- 7 bit))))))
                        (cond ((eq kind :k64)
                               (let ((bm (x86-vec-host-tile 'isa.x86::vpmovb2m.k.xmm)))
                                 (when bm
                                   (values (+ vcost (funcall *tile-cost* (getf bm :op) :k64))
                                           (list :op (getf bm :op) :k64 '(:v128) vplan)))))
                              (t
                               (let ((best nil) (best-plan nil)
                                     (msk (or (x86-vec-host-tile 'isa.x86::vpmovmskb.reg.xmm)
                                              (x86-vec-host-tile 'isa.x86::pmovmskb.reg.xmm)))
                                     (bm (x86-vec-host-tile 'isa.x86::vpmovb2m.k.xmm))
                                     (km (x86-vec-host-tile 'isa.x86::kmovw.r32.k)))
                                 (when msk
                                   (let ((c (+ vcost (funcall *tile-cost* (getf msk :op) :i64))))
                                     (setq best c best-plan (list :op (getf msk :op) :i64 '(:v128) vplan))))
                                 (when (and bm km)
                                   (let ((c (+ vcost (funcall *tile-cost* (getf bm :op) :k64)
                                               (funcall *tile-cost* (getf km :op) :i64))))
                                     (when (or (null best) (< c best))
                                       (setq best c best-plan (list :op (getf km :op) :i64 '(:k64)
                                                                    (list :op (getf bm :op) :k64 '(:v128) vplan))))))
                                 (values best best-plan)))))))))))))))

  (defun x86-vec-bitexpand-cover (parts leaves memo)
    "-> cost and plan covering an 8-bit lane map whose byte k (0..15) is bit k of
     a 16-bit mask as 0xFF or 0 via VPMOVM2B when AVX-512BW+VL is present"
    (destructuring-bind (w params body args) parts
      (when (and (= w 8) (x86-vec-host-tile 'isa.x86::vpmovm2b.xmm.k))
        (let ((b (x86-lane-normal body)))
          (when (and (consp b) (eq (car b) 'if) (= (length b) 4) (eql (third b) 255) (eql (fourth b) 0))
            (let ((test (second b)) (idx nil) (mask nil))
              (cond ((and (consp test) (eq (car test) 'logbitp) (= (length test) 3))
                     (setq idx (second test) mask (third test)))
                    ((and (consp test) (eq (car test) '=) (= (length test) 3) (eql (third test) 1)
                          (consp (second test)) (eq (car (second test)) 'bit-at))
                     (setq idx (third (second test)) mask (second (second test)))))
              (when (and idx mask (not (mentions-p mask params))
                         (equal (x86-lane-values idx 8 params args)
                                '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)))
                (multiple-value-bind (mc mplan) (cover (simp `(wrap 16 ,mask)) :k64 leaves memo)
                  (when mc
                    (values (+ mc (funcall *tile-cost* 'isa.x86::vpmovm2b.xmm.k :v128))
                            (list :op 'isa.x86::vpmovm2b.xmm.k :v128 '(:k64) mplan)))))))))))

  (defun x86-unary-byte-pure-p (expr param)
    "true when EXPR is a pure core expression referencing at most PARAM (and constants),
     safe to evaluate over all 256 byte values without side effects or division"
    (labels ((walk (x bound)
               (cond ((integerp x) t)
                     ((null x) t)
                     ((eq x t) t)
                     ((symbolp x)
                      (or (member x bound)
                          (and (not (keywordp x)) (boundp x) (constantp x))))
                     ((not (consp x)) nil)
                     ((eq (car x) 'quote) t)
                     ((eq (car x) 'byte)
                      (and (= (length x) 3) (walk (second x) bound) (walk (third x) bound)))
                     ((member (car x) '(let let*))
                      (and (listp (second x))
                           (let ((cur bound))
                             (and (every (lambda (b)
                                           (and (consp b) (= (length b) 2) (symbolp (car b))
                                                (prog1 (walk (second b) (if (eq (car x) 'let*) cur bound))
                                                  (push (car b) cur))))
                                         (second x))
                                  (= (length (cddr x)) 1)
                                  (walk (third x) cur)))))
                     ((member (car x) '(:reg :slot :rf :fpr :mem :smem :unknown setq psetq setf
                                        / floor ceiling truncate round mod rem))
                      nil)
                     ((member (car x) *never-static*) nil)
                     ((symbolp (car x))
                      (and (or (fboundp (car x)) (macro-function (car x)))
                           (every (lambda (a) (walk a bound)) (cdr x))))
                     (t nil))))
      (walk expr (list param))))

  (defun x86-vec-gf2-cover (parts leaves memo)
    "-> cost and plan covering a unary 8-bit lane map whose byte transform is
     GF(2)-affine over 0..255 via VGF2P8AFFINEQB (:avx :gfni) or
     GF2P8AFFINEQB (:gfni), using HOLES-GF2-AFFINE"
    (destructuring-bind (w params body args) parts
      (let ((tl (or (x86-vec-host-tile 'isa.x86::vgf2p8affineqb.xmm.xmm.xmm/m128.imm8)
                    (x86-vec-host-tile 'isa.x86::gf2p8affineqb.xmm.xmm/m128.imm8))))
        (when (and tl (= w 8) (= (length params) 1) (= (length args) 1)
                   (not (integerp (first args)))
                   (mentions-p body params)
                   (x86-unary-byte-pure-p body (first params)))
          (let* ((p (first params))
                 (fn (eval `(function (lambda (,p) ,body))))
                 (lut (make-array 256 :initial-element 0)))
            (dotimes (x 256)
              (let ((v (funcall fn x)))
                (unless (integerp v) (return-from x86-vec-gf2-cover (values nil nil)))
                (setf (svref lut x) (logand v 255))))
            (let ((fit (holes-gf2-affine lut)))
              (when fit
                (let* ((mat64 (car fit))
                       (imm8 (cdr fit))
                       (mat128 (logior (ash mat64 64) mat64))
                       (op (getf tl :op)))
                  (multiple-value-bind (ac aplan) (cover (first args) :v128 leaves memo)
                    (when ac
                      (let* ((mat-leaf (list :leaf mat128))
                             (imm-leaf (list :leaf imm8))
                             (plan (list :op op :v128 (getf tl :okinds) aplan mat-leaf imm-leaf))
                             (cost (if *plan-cost*
                                       (funcall *plan-cost* plan :v128)
                                       (+ ac
                                          (funcall *tile-cost* op :v128)
                                          (if *leaf-cost* (funcall *leaf-cost* mat128 :v128) 0)
                                          (if *leaf-cost* (funcall *leaf-cost* imm8 '(:imm 8 :zext)) 0)))))
                        (values cost plan))))))))))))

  (defun x86-vec-lane-cover (expr kind leaves memo)
    "-> cost and plan of EXPR, (vmap w (lambda params body) args...) or a
     whole-register logic form over registers and 32-bit splats (read as a
     32-bit vmap, BITWISE-AS-LANES), as a :v128 value: BODY covered as a lane of width w with the :v128 tiles'
     lane bodies (X86-VEC-TILES) and X86-LANE-ALTERNATIVES, each operand
     covered whole; nil when one of them has no cover"
    (multiple-value-bind (sc splan) (x86-vec-splat-cover expr kind leaves memo)
      (when sc (return-from x86-vec-lane-cover (values sc splan))))
    (multiple-value-bind (gc gplan) (x86-vec-gather-cover expr kind leaves memo)
      (when gc (return-from x86-vec-lane-cover (values gc gplan))))
    (multiple-value-bind (bgc bgplan) (x86-vec-bitgather-cover expr kind leaves memo)
      (when bgc (return-from x86-vec-lane-cover (values bgc bgplan))))
    (let ((parts (and (eq kind :v128)
                      (vmap-parts (if (eq (car expr) 'vmap) expr (bitwise-as-lanes expr))))))
      (when (and parts (member (first parts) *x86-lane-widths*))
        (multiple-value-bind (bc bplan) (x86-vec-bitexpand-cover parts leaves memo)
        (multiple-value-bind (gc gfplan) (x86-vec-gf2-cover parts leaves memo)
        (multiple-value-bind (c p)
          (block lane-try
            (multiple-value-bind (parts whole)
                (x86-lane-registers (destructuring-bind (w params body args) parts
                                      (list w params (x86-narrow-bit-tests w params body args) args)))
            (let ((*x86-whole-leaves* (mapcar #'car whole)) (whole-plans nil))
            ;; the whole registers, covered as such
            (dolist (wv whole)
              (multiple-value-bind (c plan) (cover (cdr wv) :v128 leaves memo)
                (unless c (return-from lane-try (values nil nil)))
                (push (list (car wv) c plan) whole-plans)))
            (flet ((try (share)
            (block try
            (multiple-value-bind (lifted-parts lifted-widths) (x86-lift-scalars parts share)
            (destructuring-bind (w params body args) lifted-parts
              (let ((total (reduce #'+ (mapcar #'second whole-plans)))
                    (arg-plans (mapcar (lambda (wp) (cons (first wp) (third wp))) whole-plans)))
                (loop for p in params for a in args
                      do (multiple-value-bind (c plan) (cover a :v128 leaves memo)
                           (unless c (return-from try (values nil nil)))
                           (incf total c)
                           (push (cons p plan) arg-plans)))
                (let* ((tiles (x86-vec-width-tiles w))
                       (outer-uwidth *uwidth-leaf*)
                       (lane-uwidth (lambda (x) (cond ((cdr (assoc x lifted-widths)))
                                                      ((member x params) w)
                                                      ((member x *x86-whole-leaves*) 128)
                                                      (t (and outer-uwidth (funcall outer-uwidth x))))))
                       (lane-cost
                         ;; a binary64 operation needs 64-bit lanes: no narrower try
                         (if (and (< w 64) (x86-binary64-p body))
                             (list nil nil)
                         (let ((*tile-source* (lambda () tiles))
                               (*leaf-p* #'x86-vec-leaf-p)
                               (*leaf-cost* #'x86-vec-leaf-cost)
                               (*alternatives* #'x86-lane-alternatives)
                               (*lane-cover* nil)
                               ;; a choice inside a lane is a tile's (PSLLD's count past the lane)
                               (*static-p* nil)
                               (*x86-lane-leaves* params)
                               (*x86-constant-lanes* (loop for p in params for a in args
                                                           when (integerp a) collect (cons p a)))
                               (*bind-target* (x86-finite-bind *bind-target*))
                               (*uwidth-leaf* lane-uwidth) (*range-leaf* lane-uwidth))
                           ;; a memo of its own: the lane variables are leaves here only
                           (multiple-value-list (cover body (x86-lane-kind w) params (make-hash-table :test 'equal)))))))
                  (cond ((first lane-cost)
                         (values (+ total (first lane-cost))
                                 (let ((*x86-constant-lanes* (loop for p in params for a in args
                                                                   when (integerp a) collect (cons p a))))
                                   (x86-lane-plan-v128 (second lane-cost) (x86-lane-kind w) w arg-plans))))
                        ;; 32-bit lanes computed through 64-bit values (a single through binary64)
                        ((and (= w 32) (notany #'integerp args) (null whole-plans))
                         (multiple-value-bind (c plan) (x86-vec-widened-cover params body arg-plans)
                           (if c (values (+ total c) plan) (values nil nil))))
                        (t (values nil nil))))))))))
              ;; with one splat for values that share one, without, and bitmask expansion: the cheapest
              (multiple-value-bind (c1 p1) (try t)
                (multiple-value-bind (c2 p2) (if (third (multiple-value-list (x86-lift-scalars parts t)))
                                                 (try nil)
                                                 (values nil nil))
                  (let ((c (if (and c1 (or (null c2) (<= c1 c2))) c1 c2))
                        (p (if (and c1 (or (null c2) (<= c1 c2))) p1 p2)))
                    (values c p))))))))
          (let ((best-c c) (best-p p))
            (when (and bc (or (null best-c) (< bc best-c)))
              (setq best-c bc best-p bplan))
            (when (and gc (or (null best-c) (< gc best-c)))
              (setq best-c gc best-p gfplan))
            (if best-c (values best-c best-p) (values nil nil))))))))))
