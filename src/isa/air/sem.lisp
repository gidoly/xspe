;;;; sem.lisp - DEFAIR: Metal IR (AIR 2.9) instruction semantics in the core vocabulary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/sem.lisp so generic matching works identically in
;;;; both host and guest directions over src/core/shade.lisp's 4-lane VMAP
;;;; and src/core/float.lisp's IEEE 754 primitives:
;;;;
;;;;   (defair add (a b)
;;;;     (:int (w) (wrap w (+ a b))))
;;;;
;;;; Values. Every AIR scalar value is its bit pattern as (unsigned-byte w).
;;;; A bool (i1) is a u1 (1 is true). A vector is the concatenation of its
;;;; components with component 0 in the most significant bits, core's
;;;; big-endian lane view (lane-be, vec.lisp): float4/v4f32 is a v128 whose
;;;; lane 0 is x, matching src/core/shade.lisp and src/isa/spirv.

(in-package :isa.air)

;;; ---- Run-time vocabulary for AIR precision bounds -----------------------------------------

(defun air-either (x y)
  "Either X or Y, at the implementation's choice. The reference gives X."
  (declare (ignorable y))
  x)

(defun air-ulp (w tenths x)
  "Any W-bit float within TENTHS/10 ULP of X (bits). The reference gives X."
  (declare (type (unsigned-byte 16) w tenths) (ignorable w tenths))
  x)

(defun air-inexact (w x)
  "A W-bit float whose error from X (bits) is bounded by Metal's inherited
   precision rules. The reference gives X."
  (declare (type (unsigned-byte 16) w) (ignorable w))
  x)

;; n-lane map with possibly different widths; delegates directly to core VMAP
;; for 128-bit 4x32 vectors so generic matching sees identical trees.
(defmacro air-vmap (n rw widths fn &rest vectors)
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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun air-fmt (w)
    "the IEEE primitives' format keyword of a W-bit float"
    (ecase w (16 :f16) (32 :f32) (64 :f64))))

(defmacro air-fzsign (w x)
  (let ((v (gensym "V")))
    `(let ((,v ,x))
       (if (fzero-p ,(air-fmt w) ,v) (air-either ,v (fneg ,(air-fmt w) ,v)) ,v))))

;;; ---- Compile-time: float environments, types, DEFAIR, instantiation -----------------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; Measured on Apple M5 (applegpu_g17g) under -fno-fast-math -ffp-contract=off
  ;; ([AIRSPEC]): f32 subnormals flush to zero even when denorms_disable is
  ;; omitted, whereas f16 subnormals, NaNs, infinities, signed zeros, and
  ;; non-contracted arithmetic are preserved.
  (defvar *air-strict-fenv* '(:denorm :flush :denorm-f16 :preserve :nan :preserve :contract :off)
    "Strict Metal 4 / Apple GPU floating-point environment (-fno-fast-math -ffp-contract=off).")

  (defvar *air-ieee-fenv* '(:denorm :preserve :denorm-f16 :preserve :nan :preserve :contract :off)
    "Full IEEE 754 floating-point environment with f32 denormals preserved.")

  (defvar *air-fast-fenv* '(:denorm :flush :denorm-f16 :any :nan :fast :contract :on)
    "Metal fast-math floating-point environment.")

  (defvar *air-fenv* *air-strict-fenv*
    "The active environment AIR-SEM-LAMBDA instantiates float semantics for.")

  (defun air-fenv-denorm (w)
    (if (= w 16)
        (getf *air-fenv* :denorm-f16 (getf *air-fenv* :denorm :preserve))
        (getf *air-fenv* :denorm :flush)))

  ;; ---- types
  (defun air-type (x)
    "Normalize an AIR/Metal type designator: (:int w), (:float w), (:bool),
     (:vec n T), (:struct T...), (:array n T), (:ptr as T), (:void), or
     symbols i1/bool, i8..i64, u8..u64, f16..f64, half/float/double, void,
     float2..float4, int2..int4, uint2..uint4, bool2..bool4, half2..half4,
     vN<scalar> (v4f32, v4i32, v4u32, v4bool, v4f16)."
    (cond
      ((and (consp x) (eq (car x) :ptr)) (list :ptr (cadr x) (air-type (caddr x))))
      ((or (equal x '(:void)) (and (symbolp x) (string= (symbol-name x) "VOID"))) '(:void))
      ((and (consp x) (member (car x) '(:int :float))) (list (car x) (cadr x)))
      ((and (consp x) (eq (car x) :bool)) '(:bool))
      ((and (consp x) (eq (car x) :vec)) (list :vec (cadr x) (air-type (caddr x))))
      ((and (consp x) (eq (car x) :array)) (list :array (cadr x) (air-type (caddr x))))
      ((and (consp x) (eq (car x) :struct)) (cons :struct (mapcar #'air-type (cdr x))))
      ((symbolp x)
       (let ((s (symbol-name x)))
         (cond ((or (string= s "BOOL") (string= s "I1")) '(:bool))
               ((string= s "HALF") '(:float 16))
               ((string= s "FLOAT") '(:float 32))
               ((string= s "DOUBLE") '(:float 64))
               ;; Metal vector shorthands: float4, int4, uint4, bool4, half4
               ((and (>= (length s) 4)
                     (member (subseq s 0 (1- (length s))) '("FLOAT" "INT" "UINT" "BOOL" "HALF") :test #'string=)
                     (digit-char-p (char s (1- (length s)))))
                (let ((n (digit-char-p (char s (1- (length s)))))
                      (base (subseq s 0 (1- (length s)))))
                  (list :vec n
                        (cond ((string= base "FLOAT") '(:float 32))
                              ((string= base "HALF") '(:float 16))
                              ((string= base "BOOL") '(:bool))
                              (t '(:int 32))))))
               ;; vN<scalar> shorthands: v4f32, v4i32, v4u32, v4bool, v4f16
               ((and (> (length s) 2) (char= (char s 0) #\V) (digit-char-p (char s 1)))
                (let ((e 1))
                  (loop while (and (< e (length s)) (digit-char-p (char s e))) do (incf e))
                  (list :vec (parse-integer s :start 1 :end e)
                        (air-type (intern (subseq s e) :isa.air)))))
               ((member (char s 0) '(#\I #\U))
                (let ((w (parse-integer s :start 1)))
                  (if (= w 1) '(:bool) (list :int w))))
               ((char= (char s 0) #\F)
                (list :float (parse-integer s :start 1)))
               (t (error "bad AIR type ~S" x)))))
      (t (error "bad AIR type ~S" x))))

  (defun air-type-bits (ty)
    (let ((ty (air-type ty)))
      (ecase (car ty)
        ((:int :float) (cadr ty))
        (:bool 1)
        (:void 0)
        (:ptr 64)
        ((:vec :array) (* (cadr ty) (air-type-bits (caddr ty))))
        (:struct (reduce #'+ (mapcar #'air-type-bits (cdr ty)) :initial-value 0)))))

  (defun air-comp (ty)
    "For a scalar or vector type: class (:int :float :bool), component
     width, component count (1 for a scalar). NIL otherwise."
    (let ((ty (air-type ty)))
      (case (car ty)
        ((:int :float) (values (car ty) (cadr ty) 1))
        (:bool (values :bool 1 1))
        (:vec (multiple-value-bind (c w) (air-comp (caddr ty))
                (values c w (cadr ty))))
        (t nil))))

  (defun air-fold (form)
    (if (and (consp form)
             (member (car form) '(+ - * 1+ 1- ash expt floor min max logior logand))
             (every #'integerp (cdr form)))
        (apply (symbol-function (car form)) (cdr form))
        form))

  (defun air-flatten (x)
    (cond ((consp x) (append (air-flatten (car x)) (air-flatten (cdr x))))
          (x (list x))))

  (defun air-nonfinite-form (f x)
    `(or (finf-p ,f ,x) (fnan-p ,f ,x)))

  (defun air-fop-form (w vars expr options subst)
    (let* ((denorm-in (air-fenv-denorm w))
           (nan (getf *air-fenv* :nan :preserve))
           (f (air-fmt w))
           (kind (getf options :result :float))
           (rw (cond ((eq kind :bool) 1) ((getf options :rw)) (t w)))
           (denorm-out (if (member kind '(:bool :int)) :preserve (air-fenv-denorm rw)))
           (rf (if (member kind '(:bool :int)) nil (air-fmt rw)))
           (core (cond ((getf options :ulp) `(air-ulp ,rw ,(getf options :ulp) ,expr))
                       ((getf options :inexact) `(air-inexact ,rw ,expr))
                       (t expr)))
           (r (gensym "R"))
           (out (if (null rf)
                    core
                    (let* ((o (ecase denorm-out
                                (:preserve r)
                                (:flush `(fftz ,rf ,r))
                                (:any `(air-either ,r (fftz ,rf ,r)))))
                           (o (if (eq nan :fast)
                                  `(if ,(air-nonfinite-form rf r) (undefined ,rw) (air-fzsign ,rw ,o))
                                  o)))
                      (cond ((eq o r) core)
                            ((= (count r (air-flatten o)) 1) (subst core r o))
                            (t `(let ((,r ,core)) ,o))))))
           (guard (getf options :guard))
           (body (if guard `(if ,(first guard) ,(second guard) ,out) out))
           (body (if (and (eq nan :fast) vars)
                     `(if ,(if (cdr vars)
                               `(or ,@(mapcar (lambda (v) (air-nonfinite-form f v)) vars))
                               (air-nonfinite-form f (car vars)))
                          (undefined ,rw)
                          ,body)
                     body))
           (body (if (null vars)
                     body
                     (ecase denorm-in
                       (:preserve body)
                       (:flush `(let ,(mapcar (lambda (v) `(,v (fdaz ,f ,v))) vars) ,body))
                       (:any `(let ,(mapcar (lambda (v) `(,v (air-either ,v (fdaz ,f ,v)))) vars)
                                ,body))))))
      (air-tmpl body subst)))

  (defun air-tmpl (form subst)
    (cond
      ((symbolp form) (let ((a (assoc form subst))) (if a (cdr a) form)))
      ((atom form) form)
      ((eq (car form) 'quote) form)
      ((eq (car form) 'fop)
       (destructuring-bind (w vars expr &rest options) (cdr form)
         (air-fop-form (air-tmpl w subst) vars (air-tmpl expr subst)
                       (mapcar (lambda (f) (air-tmpl f subst)) options) subst)))
      (t
       (let ((head (if (consp (car form)) (air-tmpl (car form) subst) (car form)))
             (args (mapcar (lambda (f) (air-tmpl f subst)) (cdr form))))
         (case head
           (ffmt (air-fmt (first args)))
           (fnonfinite (if (eq (getf *air-fenv* :nan) :fast) `(undefined ,(first args)) (second args)))
           (t (air-fold (cons head args))))))))

  (defstruct (air-sem (:conc-name airs-))
    name params doc clauses expander)

  (defun air-componentwise-form (vals otypes rtype params body)
    (multiple-value-bind (rc rw n) (air-comp rtype)
      (declare (ignore rc))
      (let* ((w (nth-value 1 (air-comp (first otypes))))
             (subst (mapcar #'cons params (list w rw n)))
             (body (air-tmpl body subst))
             (counts (mapcar (lambda (ty) (nth-value 2 (air-comp ty))) otypes))
             (lanes (loop for v in vals for c in counts when (= c n) collect v))
             (widths (loop for ty in otypes for c in counts
                           when (= c n) collect (nth-value 1 (air-comp ty)))))
        (dolist (c counts)
          (unless (or (= c n) (= c 1))
            (error "operand of ~D components for a result of ~D" c n)))
        (if (= n 1)
            body
            (if (and (= (* n rw) 128) (every (lambda (x) (= x rw)) widths))
                `(vmap ,rw (lambda ,lanes ,body) ,@lanes)
                `(air-vmap ,n ,rw ,widths (lambda ,lanes ,body) ,@lanes))))))

  (defun air-find-sem (op)
    (let ((o (air-find-op op)))
      (or (airo-sem o) (error "no semantics for ~A" (airo-name o)))))

  (defun air-sem-lambda (op rtype &key ops lits (fenv *air-fenv*))
    "The semantics of OP producing RTYPE from value operands of types OPS
     (default: RTYPE for each) and literal operands LITS, under FENV."
    (let* ((*air-fenv* (if (symbolp fenv) (symbol-value fenv) fenv))
           (sem (air-find-sem op))
           (vals (airs-params sem))
           (rtype (air-type rtype))
           (otypes (if ops (mapcar #'air-type ops) (make-list (length vals) :initial-element rtype)))
           (body
             (if (airs-expander sem)
                 (funcall (airs-expander sem) vals rtype otypes lits)
                 (let* ((class (air-comp (first otypes)))
                        (clause (or (assoc class (airs-clauses sem))
                                    (error "~A has no ~S semantics" (airs-name sem) class)))
                        (params (second clause))
                        (body (cddr clause))
                        (require (and (eq (car body) :require) (cadr body)))
                        (body (if require (cddr body) body))
                        (body (if (cdr body) `(progn ,@body) (car body))))
                   (when (and require
                              (not (eval (air-tmpl require
                                                   (mapcar #'cons params
                                                           (list (nth-value 1 (air-comp (first otypes)))
                                                                 (nth-value 1 (air-comp rtype))
                                                                 (nth-value 2 (air-comp rtype))))))))
                     (error "~A: ~S does not hold for ~S" (airs-name sem) require otypes))
                   (air-componentwise-form vals otypes rtype params body)))))
      (unless (= (length otypes) (length vals))
        (error "~A takes ~D operands, given types ~S" (airs-name sem) (length vals) otypes))
      `(lambda ,vals
         (declare ,@(mapcar (lambda (v ty) `(type (unsigned-byte ,(air-type-bits ty)) ,v)) vals otypes)
                  (ignorable ,@vals))
         ,body))))

(defmacro defair (op params &rest clauses)
  (let* ((o (air-find-op op))
         (doc (and (stringp (car clauses)) (pop clauses)))
         (expand (assoc :expand clauses)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setf (airo-sem (air-find-op ',op))
             (make-air-sem :name ,(airo-name o) :params ',params :doc ,doc
                           :clauses ',(remove :expand clauses :key #'car)
                           :expander ,(and expand `(lambda ,@(cdr expand)))))
       ',op)))

(defmacro air-eval ((op rtype &rest keys) &rest args)
  `(,(apply #'air-sem-lambda op rtype keys) ,@args))
