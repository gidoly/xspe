;;;; sem.lisp - DEFDXIL: DXIL instruction semantics in the core vocabulary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled on src/isa/spirv/sem.lisp and src/isa/cuda/sem.lisp so DXIL
;;;; and SPIR-V share the exact same core vocabulary and value representation:
;;;;
;;;;   (defdxil add (a b)
;;;;     (:int (w) (wrap w (+ a b))))
;;;;
;;;;   (dxil-sem-lambda 'add 'i32)
;;;;   ;; => (lambda (a b) (declare ...) (wrap 32 (+ a b)))
;;;;   (dxil-eval (add i32) x y)
;;;;
;;;; Values: an integer or float component of width w is an (unsigned-byte w);
;;;; floats are IEEE 754 bit patterns; a predicate (i1 / bool) is a u1 (1 true,
;;;; 0 false); a vector composite concatenates constituents with constituent 0
;;;; most significant (core's lane-be / vmap).

(in-package :isa.dxil)

(defun dxil-either (x y)
  "Either X or Y, at the implementation's choice. The reference gives X."
  (declare (ignorable y))
  x)

(defun dxil-ulp (w tenths x)
  "Any W-bit float within TENTHS/10 ULP of X (bits). The reference gives X."
  (declare (type (unsigned-byte 16) w tenths) (ignorable w tenths))
  x)

(defun dxil-inexact (w x)
  "A W-bit float whose error from X (bits) is bounded by DXIL precision rules.
   The reference gives X."
  (declare (type (unsigned-byte 16) w) (ignorable w))
  x)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dxil-fmt (w)
    "The core float format keyword for a W-bit float."
    (ecase w (16 :f16) (32 :f32) (64 :f64))))

(defmacro dxil-fzsign (w x)
  (let ((v (gensym "V")))
    `(let ((,v ,x))
       (if (fzero-p ,(dxil-fmt w) ,v) (dxil-either ,v (fneg ,(dxil-fmt w) ,v)) ,v))))

(defmacro dxil-vmap (n rw widths fn &rest vectors)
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

  (defvar *dxil-default-fenv* '(:denorm :preserve :nan :preserve)
    "DXIL float environment with denormals and NaNs/infinities/signed zeros
     preserved ([DXILSPEC] SM 6.0+).")

  (defvar *dxil-fenv* *dxil-default-fenv*
    "The float environment DXIL-SEM-LAMBDA instantiates float semantics for:
     :denorm :preserve (default) | :flush | :any;
     :nan :preserve (default) | :fast.")

  ;; ---- types ----

  (defun dxil-type (x)
    "Normalize a DXIL/LLVM type designator: (:int w) (:float w) (:bool)
     (:vec n T) (:ptr space T) (:handle) (:void), or symbols i1/bool,
     i8..i64, u8..u64, f16/f32/f64, half/float/double, void, handle, and
     vN<scalar> (v4i32, v4f32, v4bool)."
    (cond
      ((and (consp x) (eq (car x) :ptr)) (list :ptr (cadr x) (dxil-type (caddr x))))
      ((or (equal x '(:void)) (and (symbolp x) (string= (symbol-name x) "VOID"))) '(:void))
      ((or (equal x '(:handle)) (and (symbolp x) (string= (symbol-name x) "HANDLE"))) '(:handle))
      ((and (consp x) (member (car x) '(:int :float))) (list (car x) (cadr x)))
      ((and (consp x) (eq (car x) :bool)) '(:bool))
      ((and (consp x) (eq (car x) :vec)) (list :vec (cadr x) (dxil-type (caddr x))))
      ((symbolp x)
       (let ((s (symbol-name x)))
         (cond ((or (string= s "BOOL") (string= s "I1")) '(:bool))
               ((string= s "HALF") '(:float 16))
               ((string= s "FLOAT") '(:float 32))
               ((string= s "DOUBLE") '(:float 64))
               ((and (> (length s) 2) (char= (char s 0) #\V) (digit-char-p (char s 1)))
                (let ((e 1))
                  (loop while (and (< e (length s)) (digit-char-p (char s e))) do (incf e))
                  (list :vec (parse-integer s :start 1 :end e)
                        (dxil-type (intern (subseq s e))))))
               ((member (char s 0) '(#\I #\U))
                (let ((w (parse-integer s :start 1)))
                  (if (= w 1) '(:bool) (list :int w))))
               ((char= (char s 0) #\F)
                (list :float (parse-integer s :start 1)))
               (t (error "bad DXIL type ~S" x)))))
      (t (error "bad DXIL type ~S" x))))

  (defun dxil-type-bits (ty)
    (let ((ty (dxil-type ty)))
      (ecase (car ty)
        ((:int :float) (cadr ty))
        (:bool 1)
        (:void 0)
        (:handle 32)
        (:ptr 32)
        (:vec (* (cadr ty) (dxil-type-bits (caddr ty)))))))

  (defun dxil-comp (ty)
    "For a scalar or vector type: class (:int :float :bool), component width,
     component count (1 for scalar). NIL otherwise."
    (let ((ty (dxil-type ty)))
      (case (car ty)
        ((:int :float) (values (car ty) (cadr ty) 1))
        (:bool (values :bool 1 1))
        (:vec (multiple-value-bind (c w) (dxil-comp (caddr ty))
                (values c w (cadr ty))))
        (t nil))))

  (defun dxil-llvm-type (ty)
    "The LLVM 3.7 IR type name for TY (e.g. \"i32\", \"i1\", \"float\", \"double\")."
    (let ((ty (dxil-type ty)))
      (ecase (car ty)
        (:bool "i1")
        (:int (format nil "i~D" (cadr ty)))
        (:float (ecase (cadr ty) (16 "half") (32 "float") (64 "double")))
        (:vec (format nil "<~D x ~A>" (cadr ty) (dxil-llvm-type (caddr ty))))
        (:handle "%dx.types.Handle")
        (:ptr (format nil "~A*" (dxil-llvm-type (caddr ty))))
        (:void "void"))))

  ;; ---- templates ----

  (defun dxil-fold (form)
    (if (and (consp form)
             (member (car form) '(+ - * 1+ 1- ash expt floor min max logior logand))
             (every #'integerp (cdr form)))
        (apply (symbol-function (car form)) (cdr form))
        form))

  (defun dxil-flatten (x)
    (cond ((consp x) (append (dxil-flatten (car x)) (dxil-flatten (cdr x))))
          (x (list x))))

  (defun dxil-nonfinite-form (f x)
    `(or (finf-p ,f ,x) (fnan-p ,f ,x)))

  (defun dxil-fop-form (w vars expr options subst)
    "Float operation template under *DXIL-FENV*, matching SPV-FOP-FORM."
    (let* ((denorm (getf *dxil-fenv* :denorm :preserve))
           (nan (getf *dxil-fenv* :nan :preserve))
           (f (dxil-fmt w))
           (kind (getf options :result :float))
           (rw (cond ((eq kind :bool) 1) ((getf options :rw)) (t w)))
           (rf (if (member kind '(:bool :int)) nil (dxil-fmt rw)))
           (core (cond ((getf options :ulp) `(dxil-ulp ,rw ,(getf options :ulp) ,expr))
                       ((getf options :inexact) `(dxil-inexact ,rw ,expr))
                       (t expr)))
           (r (gensym "R"))
           (out (if (null rf)
                    core
                    (let* ((o (ecase denorm
                                (:preserve r)
                                (:flush `(fftz ,rf ,r))
                                (:any `(dxil-either ,r (fftz ,rf ,r)))))
                           (o (if (eq nan :fast)
                                  `(if ,(dxil-nonfinite-form rf r) (undefined ,rw) (dxil-fzsign ,rw ,o))
                                  o)))
                      (cond ((eq o r) core)
                            ((= (count r (dxil-flatten o)) 1) (subst core r o))
                            (t `(let ((,r ,core)) ,o))))))
           (guard (getf options :guard))
           (body (if guard `(if ,(first guard) ,(second guard) ,out) out))
           (body (if (eq nan :fast)
                     `(if ,(if (cdr vars)
                               `(or ,@(mapcar (lambda (v) (dxil-nonfinite-form f v)) vars))
                               (dxil-nonfinite-form f (car vars)))
                          (undefined ,rw)
                          ,body)
                     body))
           (body (ecase denorm
                   (:preserve body)
                   (:flush `(let ,(mapcar (lambda (v) `(,v (fdaz ,f ,v))) vars) ,body))
                   (:any `(let ,(mapcar (lambda (v) `(,v (dxil-either ,v (fdaz ,f ,v)))) vars) ,body)))))
      (dxil-tmpl body subst)))

  (defun dxil-tmpl (form subst)
    (cond
      ((symbolp form) (let ((a (assoc form subst))) (if a (cdr a) form)))
      ((atom form) form)
      ((eq (car form) 'quote) form)
      ((eq (car form) 'fop)
       (destructuring-bind (w vars expr &rest options) (cdr form)
         (dxil-fop-form (dxil-tmpl w subst) vars (dxil-tmpl expr subst)
                        (mapcar (lambda (f) (dxil-tmpl f subst)) options) subst)))
      (t
       (let ((head (if (consp (car form)) (dxil-tmpl (car form) subst) (car form)))
             (args (mapcar (lambda (f) (dxil-tmpl f subst)) (cdr form))))
         (case head
           (ffmt (dxil-fmt (first args)))
           (fnonfinite (if (eq (getf *dxil-fenv* :nan) :fast) `(undefined ,(first args)) (second args)))
           (t (dxil-fold (cons head args))))))))

  ;; ---- DEFDXIL ----

  (defstruct (dxil-sem (:conc-name dxils-))
    params
    doc
    clauses
    expander)

  (defun dxil-parse-clause (clause)
    (let* ((kind (first clause))
           (vars (second clause))
           (rest (cddr clause))
           (req t))
      (when (eq (first rest) :require)
        (setq req (second rest) rest (cddr rest)))
      (list kind vars req (if (cdr rest) (cons 'progn rest) (car rest)))))

  (defmacro defdxil (op params &body clauses)
    "Define the semantics of DXIL instruction OP in the core vocabulary."
    (let* ((doc (when (stringp (first clauses)) (pop clauses)))
           (expand (find :expand clauses :key #'car))
           (comp (remove :expand clauses :key #'car)))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (let ((inst (dxil-find-inst ',op)))
           (unless (= (length ',params) (length (dxili-params inst)))
             (error "DEFDXIL ~A: parameter count ~D differs from grammar ~S"
                    (dxili-name inst) (length ',params) (dxili-params inst)))
           (setf (dxili-sem inst)
                 (make-dxil-sem
                  :params ',params
                  :doc ,doc
                  :clauses ',(mapcar #'dxil-parse-clause comp)
                  :expander ,(when expand
                               `(lambda ,(second expand) ,@(cddr expand))))))
         ',op)))

  ;; ---- instantiation ----

  (defun dxil-sem-lambda (op rtype &key ops lits (fenv *dxil-fenv*))
    "Instantiate DXIL instruction OP for result type RTYPE (and operand types
     OPS, default RTYPE for each), under float environment FENV.
     Returns a canonical lambda (lambda (params...) (declare ...) body)."
    (let* ((*dxil-fenv* fenv)
           (inst (dxil-find-inst op))
           (sem (or (dxili-sem inst) (error "no semantics for DXIL instruction ~A" (dxili-name inst))))
           (rt (dxil-type rtype))
           (params (dxils-params sem))
           (ts (mapcar #'dxil-type (or ops (make-list (length params) :initial-element rt))))
           (body (if (dxils-expander sem)
                     (funcall (dxils-expander sem) rt ts lits)
                     (dxil-instantiate-comp inst sem rt ts))))
      `(lambda ,params
         (declare ,@(mapcar (lambda (p ty)
                              (let ((bits (dxil-type-bits ty)))
                                (if (> bits 0) `(type (unsigned-byte ,bits) ,p) `(ignorable ,p))))
                            params ts)
                  (ignorable ,@params))
         ,body)))

  (defun dxil-instantiate-comp (inst sem rt ts)
    (let* ((first-t (or (first ts) rt))
           (params (dxils-params sem)))
      (multiple-value-bind (c w n) (dxil-comp first-t)
        (multiple-value-bind (rc rw rn) (dxil-comp rt)
          (declare (ignore rc))
          (let ((clause (assoc c (dxils-clauses sem))))
            (unless clause
              (error "DXIL ~A: no ~S clause for ~S" (dxili-name inst) c first-t))
            (destructuring-bind (kind vars req tmpl) clause
              (declare (ignore kind))
              (let* ((subst (loop for v in vars
                                  for val in (list w rw n)
                                  collect (cons v val)))
                     (req-val (eval (dxil-tmpl req subst))))
                (unless req-val
                  (error "DXIL ~A: type requirement ~S failed for ~S -> ~S"
                         (dxili-name inst) req first-t rt))
                (let ((lane-body (dxil-tmpl tmpl subst)))
                  (if (or (= n 1) (= rn 1))
                      lane-body
                      (let* ((widths (mapcar (lambda (ty) (nth-value 1 (dxil-comp ty))) ts))
                             (vec-ps (loop for p in params for ty in ts
                                           when (> (nth-value 2 (dxil-comp ty)) 1) collect p))
                             (vec-ws (loop for ty in ts
                                           for w1 in widths
                                           when (> (nth-value 2 (dxil-comp ty)) 1) collect w1)))
                        `(dxil-vmap ,n ,rw ,vec-ws (lambda ,vec-ps ,lane-body) ,@vec-ps)))))))))))

  (defmacro dxil-eval ((op rtype &key ops lits fenv) &rest args)
    "Evaluate DXIL instruction OP instantiated at RTYPE on ARGS."
    (let ((l (if fenv
                 (dxil-sem-lambda op rtype :ops ops :lits lits :fenv fenv)
                 (dxil-sem-lambda op rtype :ops ops :lits lits))))
      `(,l ,@args)))

  (defmacro define-dxil-fn (name (op rtype &key ops lits fenv))
    "Define a named function NAME from DXIL instruction OP at RTYPE."
    (let ((l (if fenv
                 (dxil-sem-lambda op rtype :ops ops :lits lits :fenv fenv)
                 (dxil-sem-lambda op rtype :ops ops :lits lits))))
      `(defun ,name ,(second l) ,@(cddr l)))))
