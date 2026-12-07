;;;; sem.lisp - DEFCUDA: CUDA/PTX instruction semantics in the core vocabulary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled on src/isa/spirv/sem.lisp so that CUDA/PTX and SPIR-V share
;;;; the exact same core vocabulary and value representation:
;;;;
;;;;   (defcuda add (a b)
;;;;     (:int (w) (wrap w (+ a b))))
;;;;
;;;;   (cuda-sem-lambda 'add 'i32)
;;;;   ;; => (lambda (a b) (declare ...) (wrap 32 (+ a b)))
;;;;   (cuda-sem-lambda 'add 'v4i32)
;;;;   ;; => (lambda (a b) (declare ...) (vmap 32 (lambda (a b) (wrap 32 (+ a b))) a b))
;;;;   (cuda-eval (add i32) x y)
;;;;
;;;; Values: an integer or float component of width w is an (unsigned-byte w);
;;;; floats are IEEE 754 bit patterns; a predicate (.pred / bool) is a u1
;;;; (1 true, 0 false); a vector composite concatenates constituents with
;;;; constituent 0 most significant (core's lane-be / vmap).

(in-package :isa.cuda)

(defun cuda-either (x y)
  "Either X or Y, at the implementation's choice. The reference gives X."
  (declare (ignorable y))
  x)

(defun cuda-ulp (w tenths x)
  "Any W-bit float within TENTHS/10 ULP of X (bits). The reference gives X."
  (declare (type (unsigned-byte 16) w tenths) (ignorable w tenths))
  x)

(defun cuda-inexact (w x)
  "A W-bit float whose error from X (bits) is bounded by PTX's .approx rules.
   The reference gives X."
  (declare (type (unsigned-byte 16) w) (ignorable w))
  x)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cuda-fmt (w)
    "The core float format keyword for a W-bit float."
    (ecase w (16 :f16) (32 :f32) (64 :f64))))

(defmacro cuda-fzsign (w x)
  (let ((v (gensym "V")))
    `(let ((,v ,x))
       (if (fzero-p ,(cuda-fmt w) ,v) (cuda-either ,v (fneg ,(cuda-fmt w) ,v)) ,v))))

(defmacro cuda-vmap (n rw widths fn &rest vectors)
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

  (defvar *cuda-default-fenv* '(:denorm :preserve :nan :preserve)
    "PTX's default IEEE 754 float environment (without .ftz): denormals and
     NaNs/infinities/signed zeros are preserved ([PTXISA] 9.7.3).")

  (defvar *cuda-fenv* *cuda-default-fenv*
    "The float environment CUDA-SEM-LAMBDA instantiates float semantics for:
     :denorm :preserve (default) | :flush (.ftz);
     :nan :preserve (default) | :fast.")

  ;; ---- types ----

  (defun cuda-type (x)
    "Normalize a CUDA/PTX type designator: (:int w) (:float w) (:bool)
     (:vec n T) (:ptr space T) (:void), or symbols i8..i64, u8..u64, b8..b64,
     s8..s64, f16..f64, pred/bool, void, and vN<scalar> (v4i32, v2f32, v4bool)."
    (cond
      ((and (consp x) (eq (car x) :ptr)) (list :ptr (cadr x) (cuda-type (caddr x))))
      ((or (equal x '(:void)) (and (symbolp x) (string= (symbol-name x) "VOID"))) '(:void))
      ((and (consp x) (member (car x) '(:int :float))) (list (car x) (cadr x)))
      ((and (consp x) (eq (car x) :bool)) '(:bool))
      ((and (consp x) (eq (car x) :vec)) (list :vec (cadr x) (cuda-type (caddr x))))
      ((symbolp x)
       (let ((s (symbol-name x)))
         (cond ((or (string= s "BOOL") (string= s "PRED")) '(:bool))
               ((and (> (length s) 2) (char= (char s 0) #\V) (digit-char-p (char s 1)))
                (let ((e 1))
                  (loop while (and (< e (length s)) (digit-char-p (char s e))) do (incf e))
                  (list :vec (parse-integer s :start 1 :end e)
                        (cuda-type (intern (subseq s e))))))
               ((member (char s 0) '(#\I #\U #\S #\B))
                (list :int (parse-integer s :start 1)))
               ((char= (char s 0) #\F)
                (list :float (parse-integer s :start 1)))
               (t (error "bad CUDA/PTX type ~S" x)))))
      (t (error "bad CUDA/PTX type ~S" x))))

  (defun cuda-type-bits (ty)
    (let ((ty (cuda-type ty)))
      (ecase (car ty)
        ((:int :float) (cadr ty))
        (:bool 1)
        (:void 0)
        (:ptr 64)
        (:vec (* (cadr ty) (cuda-type-bits (caddr ty)))))))

  (defun cuda-comp (ty)
    "For a scalar or vector type: class (:int :float :bool), component width,
     component count (1 for scalar). NIL otherwise."
    (let ((ty (cuda-type ty)))
      (case (car ty)
        ((:int :float) (values (car ty) (cadr ty) 1))
        (:bool (values :bool 1 1))
        (:vec (multiple-value-bind (c w) (cuda-comp (caddr ty))
                (values c w (cadr ty))))
        (t nil))))

  (defun cuda-ptx-type (ty &key signed bit)
    "The PTX type suffix string for TY (e.g. \".u32\", \".s32\", \".b32\", \".f32\", \".pred\")."
    (let ((ty (cuda-type ty)))
      (ecase (car ty)
        (:bool ".pred")
        (:float (format nil ".f~D" (cadr ty)))
        (:int (format nil ".~A~D" (cond (bit "b") (signed "s") (t "u")) (cadr ty)))
        (:vec (format nil ".v~D~A" (cadr ty) (cuda-ptx-type (caddr ty) :signed signed :bit bit)))
        (:ptr ".u64")
        (:void ""))))

  ;; ---- templates ----

  (defun cuda-fold (form)
    (if (and (consp form)
             (member (car form) '(+ - * 1+ 1- ash expt floor min max logior logand))
             (every #'integerp (cdr form)))
        (apply (symbol-function (car form)) (cdr form))
        form))

  (defun cuda-flatten (x)
    (cond ((consp x) (append (cuda-flatten (car x)) (cuda-flatten (cdr x))))
          (x (list x))))

  (defun cuda-nonfinite-form (f x)
    `(or (finf-p ,f ,x) (fnan-p ,f ,x)))

  (defun cuda-fop-form (w vars expr options subst)
    "Float operation template under *CUDA-FENV*, matching SPV-FOP-FORM."
    (let* ((denorm (getf *cuda-fenv* :denorm :preserve))
           (nan (getf *cuda-fenv* :nan :preserve))
           (f (cuda-fmt w))
           (kind (getf options :result :float))
           (rw (cond ((eq kind :bool) 1) ((getf options :rw)) (t w)))
           (rf (if (member kind '(:bool :int)) nil (cuda-fmt rw)))
           (core (cond ((getf options :ulp) `(cuda-ulp ,rw ,(getf options :ulp) ,expr))
                       ((getf options :inexact) `(cuda-inexact ,rw ,expr))
                       (t expr)))
           (r (gensym "R"))
           (out (if (null rf)
                    core
                    (let* ((o (ecase denorm
                                (:preserve r)
                                (:flush `(fftz ,rf ,r))))
                           (o (if (eq nan :fast)
                                  `(if ,(cuda-nonfinite-form rf r) (undefined ,rw) (cuda-fzsign ,rw ,o))
                                  o)))
                      (cond ((eq o r) core)
                            ((= (count r (cuda-flatten o)) 1) (subst core r o))
                            (t `(let ((,r ,core)) ,o))))))
           (guard (getf options :guard))
           (body (if guard `(if ,(first guard) ,(second guard) ,out) out))
           (body (if (eq nan :fast)
                     `(if ,(if (cdr vars)
                               `(or ,@(mapcar (lambda (v) (cuda-nonfinite-form f v)) vars))
                               (cuda-nonfinite-form f (car vars)))
                          (undefined ,rw)
                          ,body)
                     body))
           (body (ecase denorm
                   (:preserve body)
                   (:flush `(let ,(mapcar (lambda (v) `(,v (fdaz ,f ,v))) vars) ,body)))))
      (cuda-tmpl body subst)))

  (defun cuda-tmpl (form subst)
    (cond
      ((symbolp form) (let ((a (assoc form subst))) (if a (cdr a) form)))
      ((atom form) form)
      ((eq (car form) 'quote) form)
      ((eq (car form) 'fop)
       (destructuring-bind (w vars expr &rest options) (cdr form)
         (cuda-fop-form (cuda-tmpl w subst) vars (cuda-tmpl expr subst)
                        (mapcar (lambda (f) (cuda-tmpl f subst)) options) subst)))
      (t
       (let ((head (if (consp (car form)) (cuda-tmpl (car form) subst) (car form)))
             (args (mapcar (lambda (f) (cuda-tmpl f subst)) (cdr form))))
         (case head
           (ffmt (cuda-fmt (first args)))
           (fnonfinite (if (eq (getf *cuda-fenv* :nan) :fast) `(undefined ,(first args)) (second args)))
           (t (cuda-fold (cons head args))))))))

  ;; ---- DEFCUDA ----

  (defstruct (cuda-sem (:conc-name cuds-))
    params        ; list of operand symbols
    doc           ; optional docstring
    clauses       ; ((class vars require body) ...)
    expander)     ; optional (lambda (rt ts lits) ...)

  (defun cuda-parse-clause (clause)
    (let* ((kind (first clause))
           (vars (second clause))
           (rest (cddr clause))
           (req t))
      (when (eq (first rest) :require)
        (setq req (second rest) rest (cddr rest)))
      (list kind vars req (if (cdr rest) (cons 'progn rest) (car rest)))))

  (defmacro defcuda (op params &body clauses)
    "Define the semantics of CUDA/PTX instruction OP in the core vocabulary."
    (let* ((doc (when (stringp (first clauses)) (pop clauses)))
           (expand (find :expand clauses :key #'car))
           (comp (remove :expand clauses :key #'car)))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (let ((inst (cuda-find-inst ',op)))
           (unless (= (length ',params) (length (cudi-params inst)))
             (error "DEFCUDA ~A: parameter count ~D differs from grammar ~S"
                    (cudi-name inst) (length ',params) (cudi-params inst)))
           (setf (cudi-sem inst)
                 (make-cuda-sem
                  :params ',params
                  :doc ,doc
                  :clauses ',(mapcar #'cuda-parse-clause comp)
                  :expander ,(when expand
                               `(lambda ,(second expand) ,@(cddr expand))))))
         ',op)))

  ;; ---- instantiation ----

  (defun cuda-sem-lambda (op rtype &key ops lits (fenv *cuda-fenv*))
    "Instantiate CUDA/PTX instruction OP for result type RTYPE (and operand
     types OPS, default RTYPE for each), under float environment FENV.
     Returns a canonical lambda (lambda (params...) (declare ...) body)."
    (let* ((*cuda-fenv* fenv)
           (inst (cuda-find-inst op))
           (sem (or (cudi-sem inst) (error "no semantics for CUDA instruction ~A" (cudi-name inst))))
           (rt (cuda-type rtype))
           (params (cuds-params sem))
           (ts (mapcar #'cuda-type (or ops (make-list (length params) :initial-element rt))))
           (body (if (cuds-expander sem)
                     (funcall (cuds-expander sem) rt ts lits)
                     (cuda-instantiate-comp inst sem rt ts))))
      `(lambda ,params
         (declare ,@(mapcar (lambda (p ty)
                              (let ((bits (cuda-type-bits ty)))
                                (if (> bits 0) `(type (unsigned-byte ,bits) ,p) `(ignorable ,p))))
                            params ts)
                  (ignorable ,@params))
         ,body)))

  (defun cuda-instantiate-comp (inst sem rt ts)
    (let* ((first-t (or (first ts) rt))
           (params (cuds-params sem)))
      (multiple-value-bind (c w n) (cuda-comp first-t)
        (multiple-value-bind (rc rw rn) (cuda-comp rt)
          (declare (ignore rc))
          (let ((clause (assoc c (cuds-clauses sem))))
            (unless clause
              (error "CUDA ~A: no ~S clause for ~S" (cudi-name inst) c first-t))
            (destructuring-bind (kind vars req tmpl) clause
              (declare (ignore kind))
              (let* ((subst (loop for v in vars
                                  for val in (list w rw n)
                                  collect (cons v val)))
                     (req-val (eval (cuda-tmpl req subst))))
                (unless req-val
                  (error "CUDA ~A: type requirement ~S failed for ~S -> ~S"
                         (cudi-name inst) req first-t rt))
                (let ((lane-body (cuda-tmpl tmpl subst)))
                  (if (or (= n 1) (= rn 1))
                      lane-body
                      (let* ((widths (mapcar (lambda (ty) (nth-value 1 (cuda-comp ty))) ts))
                             (vec-ps (loop for p in params for ty in ts
                                           when (> (nth-value 2 (cuda-comp ty)) 1) collect p))
                             (vec-ws (loop for ty in ts
                                           for w1 in widths
                                           when (> (nth-value 2 (cuda-comp ty)) 1) collect w1)))
                        `(cuda-vmap ,n ,rw ,vec-ws (lambda ,vec-ps ,lane-body) ,@vec-ps)))))))))))

  (defmacro cuda-eval ((op rtype &key ops lits fenv) &rest args)
    "Evaluate CUDA instruction OP instantiated at RTYPE on ARGS."
    (let ((l (if fenv
                 (cuda-sem-lambda op rtype :ops ops :lits lits :fenv fenv)
                 (cuda-sem-lambda op rtype :ops ops :lits lits))))
      `(,l ,@args)))

  (defmacro define-cuda-fn (name (op rtype &key ops lits fenv))
    "Define a named function NAME from CUDA instruction OP at RTYPE."
    (let ((l (if fenv
                 (cuda-sem-lambda op rtype :ops ops :lits lits :fenv fenv)
                 (cuda-sem-lambda op rtype :ops ops :lits lits))))
      `(defun ,name ,(second l) ,@(cddr l)))))
