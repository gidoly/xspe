;;;; sem.lisp - DEFSPV: SPIR-V instruction semantics in the core vocabulary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SPIR-V is never emulated. Its semantics are here so that ctil can match
;;;; an SPU operation's meaning against SPIR-V operations (docs/isel.md). See
;;;; README.md in this directory for the forms; in short:
;;;;
;;;;   (defspv OpIAdd (a b)
;;;;     (:int (w) (wrap w (+ a b))))
;;;;
;;;; gives OpIAdd's meaning per component. (spv-sem-lambda 'OpIAdd 'v4i32)
;;;; instantiates it for a type, here
;;;;   (lambda (a b) ... (vmap 32 (lambda (a b) (wrap 32 (+ a b))) a b))
;;;; and (spv-eval (OpIAdd v4i32) x y) applies it.
;;;;
;;;; Values. Every SPIR-V value is its bit pattern as an integer: an integer
;;;; or float component of width w an (unsigned-byte w), a bool a u1 (1 is
;;;; true). A composite (vector, struct, array) is the concatenation of its
;;;; constituents with constituent 0 in the most significant bits, the core's
;;;; big-endian lane view (lane-be, vec.lisp): a vector of four 32-bit
;;;; components is a v128 whose lane-be i is component i, and componentwise
;;;; operations on it are VMAPs.

;;; ---------------------------------------------------------------------------
;;; Run-time vocabulary: what SPIR-V leaves open. These stay as calls in an
;;; instantiated tree, so that the matcher sees them. The reference evaluator
;;; (ECL, ctil --eval) picks one allowed outcome, deterministically. "The
;;; result is undefined" is core's (undefined w), "behavior is undefined"
;;; (undefined-behavior) (docs/norm.md, topic 6): the reference gives 0 and
;;; records which in core's *undefined*.

(in-package :isa.spirv)

(defun spv-either (x y)
  "Either X or Y, at the implementation's choice. The reference gives X."
  (declare (ignorable y))
  x)

(defun spv-ulp (w tenths x)
  "Any W-bit float within TENTHS/10 ULP of X (bits). The reference gives X."
  (declare (type (unsigned-byte 16) w tenths) (ignorable w tenths))
  x)

(defun spv-inexact (w x)
  "A W-bit float whose error from X (bits) Vulkan bounds only by derivation
   from other operations ('inherited'), or not at all. The reference gives X."
  (declare (type (unsigned-byte 16) w) (ignorable w))
  x)

;;; Floats are written with the kit's IEEE primitives (src/core/float.lisp,
;;; docs/float.md) on bit patterns; W, a component width, names the format.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spv-fmt (w)
    "the primitives' format keyword of a W-bit float"
    (ecase w (16 :f16) (32 :f32) (64 :f64))))

;; x, or for a zero either sign of zero
(defmacro spv-fzsign (w x)
  (let ((v (gensym "V")))
    `(let ((,v ,x))
       (if (fzero-p ,(spv-fmt w) ,v) (spv-either ,v (fneg ,(spv-fmt w) ,v)) ,v))))

;; n-lane map with possibly different widths: lane i of each vector (operand
;; k's lanes VW_k bits wide, lane 0 most significant) is bound to the
;; lambda's parameters; the result has n lanes of RW bits. It is exactly
;; core VMAP when that fits (128 bits, every width RW).
(defmacro spv-vmap (n rw widths fn &rest vectors)
  (if (and (= (* n rw) 128) (every (lambda (w) (= w rw)) widths))
      `(vmap ,rw ,fn ,@vectors)
      (let ((vars (mapcar (lambda (v) (declare (ignore v)) (gensym "V")) vectors)))
        `(let ,(mapcar #'list vars vectors)
           (logior
            ,@(loop for k below n
                    collect `(ash (ldb (byte ,rw 0)
                                       (let ,(mapcar (lambda (p v w) `(,p (ldb (byte ,w ,(* w (- n 1 k))) ,v)))
                                                     (cadr fn) vars widths)
                                         (declare (type (unsigned-byte ,(reduce #'max widths)) ,@(cadr fn))
                                                  (ignorable ,@(cadr fn)))
                                         ,@(cddr fn)))
                                  ,(* rw (- n 1 k)))))))))


;;; ---------------------------------------------------------------------------
;;; Compile time: types, DEFSPV, instantiation.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *spv-vulkan-fenv* '(:denorm :any :nan :fast)
    "Vulkan's floating-point environment with no float-controls execution
     mode: denormals may be flushed; NaNs, infinities and the sign of zero
     may be ignored (an operation on them or making them is undefined).")

  (defvar *spv-fenv* *spv-vulkan-fenv*
    "The environment SPV-SEM-LAMBDA instantiates float semantics for.
     :denorm :any (Vulkan default) | :flush (DenormFlushToZero) | :preserve
     (DenormPreserve); :nan :fast (default) | :preserve
     (SignedZeroInfNanPreserve). Rounding is always to nearest even.")

  ;; ---- types
  (defun spv-type (x)
    "Normalize a type designator: (:int w) (:float w) (:bool) (:vec n T)
     (:struct T...) (:array n T) (N 0: a run-time array), (:ptr class T)
     (mem.lisp), (:void), or the symbols i8..i64 u8..u64 f16..f64 bool,
     void and vN<scalar> (v4i32, v2f64, v3bool)."
    (cond
      ((and (consp x) (eq (car x) :ptr)) (list :ptr (cadr x) (spv-type (caddr x))))
      ((or (equal x '(:void)) (and (symbolp x) (string= (symbol-name x) "VOID"))) '(:void))
      ((and (consp x) (member (car x) '(:int :float)))
       (if (third x) (list (car x) (cadr x) (third x)) (list (car x) (cadr x))))
      ((and (consp x) (eq (car x) :bool)) '(:bool))
      ((and (consp x) (eq (car x) :vec)) (list :vec (cadr x) (spv-type (caddr x))))
      ((and (consp x) (eq (car x) :array)) (list :array (cadr x) (spv-type (caddr x))))
      ((and (consp x) (eq (car x) :struct)) (cons :struct (mapcar #'spv-type (cdr x))))
      ((symbolp x)
       (let ((s (symbol-name x)))
         (cond ((string= s "BOOL") '(:bool))
               ((and (> (length s) 2) (char= (char s 0) #\V) (digit-char-p (char s 1)))
                (let ((e 1))
                  (loop while (and (< e (length s)) (digit-char-p (char s e))) do (incf e))
                  (list :vec (parse-integer s :start 1 :end e)
                        (spv-type (intern (subseq s e))))))
               ((member (char s 0) '(#\I #\U))
                (list :int (parse-integer s :start 1)))
               ((char= (char s 0) #\F)
                (list :float (parse-integer s :start 1)))
               (t (error "bad SPIR-V type ~S" x)))))
      (t (error "bad SPIR-V type ~S" x))))

  (defun spv-type-bits (ty)
    (let ((ty (spv-type ty)))
      (ecase (car ty)
        ((:int :float) (cadr ty))
        (:bool 1)
        (:void 0)
        (:ptr 32)
        ((:vec :array) (* (cadr ty) (spv-type-bits (caddr ty))))
        (:struct (reduce #'+ (mapcar #'spv-type-bits (cdr ty)) :initial-value 0)))))

  (defun spv-comp (ty)
    "For a scalar or vector type: class (:int :float :bool), component
     width, component count (1 for a scalar). NIL otherwise."
    (let ((ty (spv-type ty)))
      (case (car ty)
        ((:int :float) (values (car ty) (cadr ty) 1))
        (:bool (values :bool 1 1))
        (:vec (multiple-value-bind (c w) (spv-comp (caddr ty))
                (values c w (cadr ty))))
        (t nil))))

  (defun spv-elems (ty)
    "The constituent types of a composite type, constituent 0 first"
    (let ((ty (spv-type ty)))
      (ecase (car ty)
        ((:vec :array) (make-list (cadr ty) :initial-element (caddr ty)))
        (:struct (cdr ty)))))

  (defun spv-elem (ty i)
    "-> the type of constituent I of composite TY, its LSB position, its width"
    (let* ((elems (spv-elems ty))
           (pos (reduce #'+ (mapcar #'spv-type-bits (nthcdr (1+ i) elems)) :initial-value 0)))
      (unless (< -1 i (length elems))
        (error "index ~D out of range for ~S" i ty))
      (values (nth i elems) pos (spv-type-bits (nth i elems)))))

  (defun spv-path (ty indexes)
    "Follow INDEXES into TY: -> the type, LSB position and width reached"
    (let ((pos 0) (ty (spv-type ty)))
      (dolist (i indexes)
        (multiple-value-bind (sub p) (spv-elem ty i)
          (setq ty sub pos (+ pos p))))
      (values ty pos (spv-type-bits ty))))

  (defun spv-concat-form (types forms)
    "The form concatenating FORMS (values of TYPES), the first most significant"
    (let ((pos (reduce #'+ (mapcar #'spv-type-bits types) :initial-value 0)) (parts nil))
      (loop for ty in types for f in forms
            do (decf pos (spv-type-bits ty))
               (push (if (= pos 0) f `(ash ,f ,pos)) parts))
      (if (cdr parts) `(logior ,@(nreverse parts)) (car parts))))

  (defun spv-field-form (form pos width)
    `(ldb (byte ,width ,pos) ,form))

  ;; ---- templates: a DEFSPV clause body is a template over its width
  ;; parameters; instantiation substitutes them and expands the float forms.

  (defun spv-fold (form)
    "Fold integer arithmetic on constants left by substitution"
    (if (and (consp form)
             (member (car form) '(+ - * 1+ 1- ash expt floor min max logior logand))
             (every #'integerp (cdr form)))
        (apply (symbol-function (car form)) (cdr form))
        form))

  (defun spv-nonfinite-form (f x)
    "the test that X (format F) is an infinity or a NaN"
    `(or (finf-p ,f ,x) (fnan-p ,f ,x)))

  (defun spv-fop-form (w vars expr options subst)
    "(fop w (vars...) expr options...): a float operation under *SPV-FENV*.
     VARS (operands, W-bit floats as bits) are first given the environment's
     denormal handling; in the :fast environment an infinite or NaN operand
     makes the result undefined. EXPR is written with the IEEE primitives
     on the operands' bits. Options:
       :result :float (default) | :bool | :int   what EXPR makes (bits, 1/0,
                        an integer)
       :rw width        the result's width (default W)
       :ulp tenths      the result is within tenths/10 ULP of EXPR (Vulkan
                        precision)
       :inexact t       the result's precision is only inherited
       :daz :any        under :flush, operands may or may not flush subnormals (default t)
       :guard (test result)  taken instead of EXPR when TEST holds
     A float result gets the output handling: undefined if infinite or NaN
     and either sign for a zero (:fast), denormals maybe flushed (FFTZ)."
    ;; Note: SPV_KHR_float_controls execution modes in shade.lisp target 32-bit floats
    ;; (DenormFlushToZero 32 / DenormPreserve 32); non-32-bit widths do not flush under :flush.
    (let* ((denorm (getf *spv-fenv* :denorm))
           (in-denorm (if (and (eq denorm :flush) (/= w 32)) :preserve denorm))
           (nan (getf *spv-fenv* :nan))
           (f (spv-fmt w))
           (kind (getf options :result :float))
           (rw (cond ((eq kind :bool) 1) ((getf options :rw)) (t w)))
           (out-denorm (if (and (eq denorm :flush) (/= rw 32)) :preserve denorm))
           (rf (if (member kind '(:bool :int)) nil (spv-fmt rw)))
           (core (cond ((getf options :ulp) `(spv-ulp ,rw ,(getf options :ulp) ,expr))
                       ((getf options :inexact) `(spv-inexact ,rw ,expr))
                       (t expr)))
           (r (gensym "R"))
           ;; a float result: denormals maybe flushed, then (:fast) an
           ;; infinite or NaN result undefined, a zero of either sign
           (out (if (null rf)
                    core
                    (let* ((o (ecase out-denorm
                                (:preserve r)
                                (:flush `(fftz ,rf ,r))
                                (:any `(spv-either ,r (fftz ,rf ,r)))))
                           (o (if (eq nan :fast)
                                  `(if ,(spv-nonfinite-form rf r) (undefined ,rw) (spv-fzsign ,rw ,o))
                                  o)))
                      (cond ((eq o r) core)
                            ;; used once: no binding
                            ((= (count r (spv-flatten o)) 1) (subst core r o))
                            (t `(let ((,r ,core)) ,o))))))
           (guard (getf options :guard))
           (body (if guard `(if ,(first guard) ,(second guard) ,out) out))
           (body (if (eq nan :fast)
                     `(if ,(if (cdr vars)
                               `(or ,@(mapcar (lambda (v) (spv-nonfinite-form f v)) vars))
                               (spv-nonfinite-form f (car vars)))
                          (undefined ,rw)
                          ,body)
                     body))
           (body (ecase in-denorm
                   (:preserve body)
                   (:flush `(let ,(mapcar (lambda (v)
                                            `(,v ,(if (eq (getf options :daz t) :any)
                                                      `(spv-either ,v (fdaz ,f ,v))
                                                      `(fdaz ,f ,v))))
                                          vars)
                              ,body))
                   (:any `(let ,(mapcar (lambda (v) `(,v (spv-either ,v (fdaz ,f ,v)))) vars)
                            ,body)))))
      (spv-tmpl body subst)))

  (defun spv-flatten (x)
    (cond ((consp x) (append (spv-flatten (car x)) (spv-flatten (cdr x))))
          (x (list x))))

  (defun spv-tmpl (form subst)
    "Instantiate a template: substitute SUBST ((symbol . value) ...) and
     expand the float forms (ffmt w) (the format keyword of width W),
     (fop w (vars) expr options...) and (fnonfinite w form)."
    (cond
      ((symbolp form) (let ((a (assoc form subst))) (if a (cdr a) form)))
      ((atom form) form)
      ((eq (car form) 'quote) form)
      ((eq (car form) 'fop)
       ;; the vars stay unsubstituted (they name operands)
       (destructuring-bind (w vars expr &rest options) (cdr form)
         (spv-fop-form (spv-tmpl w subst) vars (spv-tmpl expr subst)
                       (mapcar (lambda (f) (spv-tmpl f subst)) options) subst)))
      (t
       (let ((head (if (consp (car form)) (spv-tmpl (car form) subst) (car form)))
             (args (mapcar (lambda (f) (spv-tmpl f subst)) (cdr form))))
         (case head
           (ffmt (spv-fmt (first args)))
           ;; an infinity or a NaN made on purpose: undefined in the fast env
           (fnonfinite (if (eq (getf *spv-fenv* :nan) :fast) `(undefined ,(first args)) (second args)))
           (t (spv-fold (cons head args))))))))

  ;; ---- DEFSPV
  (defun spv-op-designator (op)
    "-> name, set. OP is OpName, \"OpName\", (glsl Name) or (\"Set\" Name)."
    (if (consp op)
        (values (second op)
                (if (and (symbolp (first op)) (string= (symbol-name (first op)) "GLSL"))
                    "GLSL.std.450"
                    (if (symbolp (first op)) (symbol-name (first op)) (first op))))
        (values op nil)))

  (defun spv-value-operands (inst)
    "The grammar operands after the result type and result id"
    (remove-if (lambda (o) (member (first o) '("IdResultType" "IdResult") :test #'string=))
               (spvi-operands inst)))

  (defun spv-check-params (inst params)
    "PARAMS must name the grammar's operands in order (&rest for a * one).
     -> ((name kind) ...), the &rest parameter as (name kind :rest), an
     optional one (? in the grammar) as (name kind :optional)."
    (let* ((ops (spv-value-operands inst))
           (r (position '&rest params))
           (fixed (if r (subseq params 0 r) params))
           (star (find :* ops :key #'third)))
      (unless (and (= (length fixed) (length (remove star ops)))
                   (eq (not r) (not star)))
        (error "DEFSPV ~A: parameters ~S do not match the grammar's operands ~S"
               (spvi-name inst) params ops))
      (append (mapcar (lambda (p o) (if (eq (third o) :?) (list p (first o) :optional) (list p (first o))))
                      fixed (remove star ops))
              (and r (list (list (nth (1+ r) params) (first star) :rest))))))

  (defun spv-literal-kind-p (kind)
    (and (> (length kind) 7) (string= (subseq kind 0 7) "Literal")))

  (defun spv-nonvalue-kind-p (kind)
    "an operand a semantics does not take as a value: a literal, or what a
     memory instruction names at translation (mem.lisp): a storage class,
     memory operands, a scope or memory semantics (an id of a constant)"
    (or (spv-literal-kind-p kind)
        (member kind '("StorageClass" "MemoryAccess" "IdScope" "IdMemorySemantics") :test #'string=)))

  (defstruct (spv-sem (:conc-name spvs-))
    name params doc clauses expander reference)

  (defun spv-componentwise-form (vals otypes rtype params body)
    "Instantiate the componentwise BODY (a template over PARAMS (w rw n),
     the operands' component width, the result's, the component count) for
     the operands VALS of OTYPES, all named in BODY, giving RTYPE."
    (multiple-value-bind (rc rw n) (spv-comp rtype)
      (declare (ignore rc))
      (let* ((w (nth-value 1 (spv-comp (first otypes))))
             (subst (mapcar #'cons params (list w rw n)))
             (body (spv-tmpl body subst))
             (counts (mapcar (lambda (ty) (nth-value 2 (spv-comp ty))) otypes))
             (lanes (loop for v in vals for c in counts when (= c n) collect v))
             (widths (loop for ty in otypes for c in counts
                           when (= c n) collect (nth-value 1 (spv-comp ty)))))
        (dolist (c counts)
          (unless (or (= c n) (= c 1))
            (error "operand of ~D components for a result of ~D" c n)))
        (if (= n 1)
            body
            ;; operands that are scalars while the result is a vector (the
            ;; Offset and Count of OpBitField*) are the same for every lane
            (if (and (= (* n rw) 128) (every (lambda (x) (= x rw)) widths))
                `(vmap ,rw (lambda ,lanes ,body) ,@lanes)
                `(spv-vmap ,n ,rw ,widths (lambda ,lanes ,body) ,@lanes))))))

  (defun spv-members-form (vals otypes rtype params body)
    "BODY is (spv-members m0 m1 ...): RTYPE is a struct of one member per
     form, each a componentwise result"
    (let ((members (spv-elems rtype)))
      (unless (= (length members) (length (cdr body)))
        (error "~D members for ~S" (length (cdr body)) rtype))
      (spv-concat-form members
                       (mapcar (lambda (mt mb) (spv-componentwise-form vals otypes mt params mb))
                               members (cdr body)))))

  (defun spv-find-sem (op)
    (multiple-value-bind (name set) (spv-op-designator op)
      (let ((i (spv-find-inst name set)))
        (or (spvi-sem i) (error "no semantics for ~A" (spvi-name i))))))

  ;; Reference clauses also take the non-value operands, in grammar order.
  ;; Keep opaque objects and the environment out of the scalar tile language.
  (defun spv-reference (op rt ts &rest args)
    (let ((fn (spvs-reference (spv-find-sem op))))
      (unless fn (error "~S needs a value instance" op))
      (apply fn (spv-type rt) (mapcar #'spv-type ts) args)))

  (defun spv-immediate-p (kind)
    (not (member kind '("IdRef" "PairIdRefIdRef") :test #'string=)))

  (defun spv-reference-form (op rt ts vals params lits)
    (let ((args nil))
      (loop for (name kind q) in params do
        (let* ((imm (spv-immediate-p kind))
               (xs (if imm lits vals)))
          (when (and (null xs) (null q))
            (error "~S lacks operand ~S" op name))
          (dotimes (i (if (eq q :rest) (length xs) (if xs 1 0)))
            (push (if imm `',(pop lits) (pop vals)) args))))
      (when (or vals lits) (error "~S has excess operands" op))
      `(spv-reference ',op ',rt ',ts ,@(nreverse args))))

  (defun spv-sem-lambda (op rtype &key ops lits (fenv *spv-fenv*))
    "The semantics of OP producing RTYPE from value operands of types OPS
     (default: RTYPE for each) and literal operands LITS, as a lambda over
     the value operands, under the float environment FENV."
    (let* ((*spv-fenv* fenv)
           (sem (spv-find-sem op))
           (nonvalue (if (spvs-reference sem) #'spv-immediate-p #'spv-nonvalue-kind-p))
           ;; an optional value operand (OpVariable's initializer) is one only when OPS gives its type
           (vals (let ((all (loop for (p kind) in (spvs-params sem)
                                  unless (funcall nonvalue kind) collect p))
                       (optional (loop for (p kind o) in (spvs-params sem)
                                       when (and (eq o :optional) (not (funcall nonvalue kind))) collect p)))
                   (if (> (length all) (length ops))
                       (remove-if (lambda (p) (member p optional)) all)
                       all)))
           (restp (find-if (lambda (p) (and (eq (third p) :rest) (not (funcall nonvalue (second p)))))
                           (spvs-params sem)))
           (rtype (spv-type rtype))
           (otypes (if ops (mapcar #'spv-type ops) (make-list (length vals) :initial-element rtype)))
           ;; a * value operand (OpCompositeConstruct): X0, X1 ... for its values
           (vals (if restp
                     (append (butlast vals)
                             (loop for i from (1- (length vals)) below (length otypes)
                                   collect (spv-operand-var (- i (1- (length vals))))))
                     vals))
           (body
             (cond
               ((spvs-reference sem)
                (spv-reference-form op rtype otypes vals (spvs-params sem) lits))
               ((spvs-expander sem) (funcall (spvs-expander sem) rtype otypes lits))
               (t (let* ((class (spv-comp (first otypes)))
                        (clause (or (assoc class (spvs-clauses sem))
                                    (error "~A has no ~S semantics" (spvs-name sem) class)))
                        (params (second clause))
                        (body (cddr clause))
                        (require (and (eq (car body) :require) (cadr body)))
                        (body (if require (cddr body) body))
                        (body (if (cdr body) `(progn ,@body) (car body))))
                   (when (and require
                              (not (eval (spv-tmpl require
                                                   (mapcar #'cons params
                                                           (list (nth-value 1 (spv-comp (first otypes)))
                                                                 (nth-value 1 (spv-comp rtype))
                                                                 (nth-value 2 (spv-comp rtype))))))))
                     (error "~A: ~S does not hold for ~S" (spvs-name sem) require otypes))
                   (if (and (consp body) (eq (car body) 'spv-members))
                       (spv-members-form vals otypes rtype params body)
                       (spv-componentwise-form vals otypes rtype params body)))))))
      (unless (= (length otypes) (length vals))
        (error "~A takes ~D value operands, given types ~S" (spvs-name sem) (length vals) otypes))
      `(lambda ,vals
         (declare ,@(mapcar (lambda (v ty) `(type (unsigned-byte ,(spv-type-bits ty)) ,v)) vals otypes)
                  (ignorable ,@vals))
         ,body)))

  (defun spv-operand-var (i)
    (intern (format nil "X~D" i))))

;; (defspv OpName (operand...) [doc] clause...)
;; clause: (:int (w rw n) [:require test] body...)   componentwise, integers
;;         (:float (w rw n) [:require test] body...) componentwise, floats
;;         (:bool (w rw n) body...)                  componentwise, bools
;;         (:expand (rtype otypes lits) body...)     compile-time code
;;                                                    returning the form
(defmacro defspv (op params &rest clauses)
  (multiple-value-bind (name set) (spv-op-designator op)
    (let* ((inst (spv-find-inst name set))
           (named (spv-check-params inst params))
           (doc (and (stringp (car clauses)) (pop clauses)))
           (expand (assoc :expand clauses))
           (ref (assoc :reference clauses))
           (args (loop for (p kind q) in named
                       append (case q
                                (:rest (list '&rest p))
                                (:optional (list '&optional p))
                                (t (list p))))))
      (when ref
        (let ((seen nil))
          (setq args (remove-if (lambda (x) (and (eq x '&optional)
                                                 (if seen t (progn (setq seen t) nil)))) args))))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (spvi-sem (spv-find-inst ',name ,set))
               (make-spv-sem :name ,(spvi-name inst) :params ',named :doc ,doc
                             :clauses ',(remove :expand clauses :key #'car)
                              :reference ,(and ref
                                              `(lambda (rt ts ,@args)
                                                 (declare (ignorable rt ts ,@(mapcar #'first named)))
                                                 ,@(cdr ref)))
                             :expander ,(and expand `(lambda ,@(cdr expand)))))
         ',name))))

;; (spv-eval (op rtype &key ops lits fenv) args...): apply OP's semantics
(defmacro spv-eval ((op rtype &rest keys) &rest args)
  `(,(apply #'spv-sem-lambda op rtype keys) ,@args))

;; (define-spv-fn name (op rtype &key ops lits fenv)): a function of it
(defmacro define-spv-fn (name (op rtype &rest keys))
  (let ((l (apply #'spv-sem-lambda op rtype keys)))
    `(defun ,name ,@(cdr l))))
