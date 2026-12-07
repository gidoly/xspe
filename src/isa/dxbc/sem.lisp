;;;; sem.lisp - DEFDXBC: DXBC SM 5.0/5.1 instruction semantics in the core vocabulary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled on src/isa/spirv/sem.lisp and src/isa/dxil/sem.lisp so DXBC
;;;; and SPIR-V share the exact same core vocabulary and value representation:
;;;;
;;;;   (defdxbc iadd (a b)
;;;;     (:int (w) (wrap w (+ a b))))
;;;;
;;;;   (dxbc-sem-lambda 'iadd 'u32)
;;;;   ;; => (lambda (a b) (declare ...) (wrap 32 (+ a b)))
;;;;   (dxbc-eval (iadd u32) x y)
;;;;
;;;; Values: every SM 5.0/5.1 register component is 32 bits ((unsigned-byte 32));
;;;; floats are IEEE 754 bit patterns; comparison results are #xFFFFFFFF (true)
;;;; or 0 (false); a 4-component vector concatenates lanes with lane 0 most
;;;; significant (core's lane-be / vmap).

(in-package :isa.dxbc)

(defun dxbc-either (x y)
  "Either X or Y, at the implementation's choice. The reference gives X."
  (declare (ignorable y))
  x)

(defun dxbc-ulp (w tenths x)
  "Any W-bit float within TENTHS/10 ULP of X (bits). The reference gives X."
  (declare (type (unsigned-byte 16) w tenths) (ignorable w tenths))
  x)

(defun dxbc-inexact (w x)
  "A W-bit float whose error from X (bits) is bounded by DXBC SM 5.0/5.1
   precision rules. The reference gives X."
  (declare (type (unsigned-byte 16) w) (ignorable w))
  x)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dxbc-fmt (w)
    "The core float format keyword for a W-bit float."
    (ecase w (16 :f16) (32 :f32) (64 :f64))))

(defmacro dxbc-fzsign (w x)
  (let ((v (gensym "V")))
    `(let ((,v ,x))
       (if (fzero-p ,(dxbc-fmt w) ,v) (dxbc-either ,v (fneg ,(dxbc-fmt w) ,v)) ,v))))

(defmacro dxbc-vmap (n rw widths fn &rest vectors)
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

  (defvar *dxbc-default-fenv* '(:denorm :preserve :nan :preserve)
    "DXBC SM 5.0/5.1 float environment (default preserves denorms and NaNs
     for exact IEEE matching; :flush / :fast represent SM 5 hardware flush).")

  (defvar *dxbc-fenv* *dxbc-default-fenv*
    "The float environment DXBC-SEM-LAMBDA instantiates float semantics for:
     :denorm :preserve (default) | :flush | :any;
     :nan :preserve (default) | :fast.")

  ;; ---- types ----

  (defun dxbc-type (x)
    "Normalize a DXBC SM 5.0/5.1 type designator: (:int w) (:float w)
     (:vec n T) (:void), or symbols u32/i32/s32, f32/float, f64/double,
     void, v4u32, v4i32, v4f32."
    (cond
      ((or (equal x '(:void)) (and (symbolp x) (string= (symbol-name x) "VOID"))) '(:void))
      ((and (consp x) (member (car x) '(:int :float))) (list (car x) (cadr x)))
      ((and (consp x) (eq (car x) :vec)) (list :vec (cadr x) (dxbc-type (caddr x))))
      ((symbolp x)
       (let ((s (symbol-name x)))
         (cond ((string= s "FLOAT") '(:float 32))
               ((string= s "DOUBLE") '(:float 64))
               ((and (> (length s) 2) (char= (char s 0) #\V) (digit-char-p (char s 1)))
                (let ((e 1))
                  (loop while (and (< e (length s)) (digit-char-p (char s e))) do (incf e))
                  (list :vec (parse-integer s :start 1 :end e)
                        (dxbc-type (intern (subseq s e))))))
               ((member (char s 0) '(#\I #\U #\S))
                (list :int (parse-integer s :start 1)))
               ((char= (char s 0) #\F)
                (list :float (parse-integer s :start 1)))
               (t (error "bad DXBC type ~S" x)))))
      (t (error "bad DXBC type ~S" x))))

  (defun dxbc-type-bits (ty)
    (let ((ty (dxbc-type ty)))
      (ecase (car ty)
        ((:int :float) (cadr ty))
        (:void 0)
        (:vec (* (cadr ty) (dxbc-type-bits (caddr ty)))))))

  (defun dxbc-comp (ty)
    "For a scalar or vector type: class (:int :float), component width,
     component count (1 for scalar). NIL otherwise."
    (let ((ty (dxbc-type ty)))
      (case (car ty)
        ((:int :float) (values (car ty) (cadr ty) 1))
        (:vec (multiple-value-bind (c w) (dxbc-comp (caddr ty))
                (values c w (cadr ty))))
        (t nil))))

  ;; ---- templates ----

  (defun dxbc-fold (form)
    (if (and (consp form)
             (member (car form) '(+ - * 1+ 1- ash expt floor min max logior logand))
             (every #'integerp (cdr form)))
        (apply (symbol-function (car form)) (cdr form))
        form))

  (defun dxbc-flatten (x)
    (cond ((consp x) (append (dxbc-flatten (car x)) (dxbc-flatten (cdr x))))
          (x (list x))))

  (defun dxbc-nonfinite-form (f x)
    `(or (finf-p ,f ,x) (fnan-p ,f ,x)))

  (defun dxbc-fop-form (w vars expr options subst)
    "Float operation template under *DXBC-FENV*, matching SPV-FOP-FORM."
    (let* ((denorm (getf *dxbc-fenv* :denorm :preserve))
           (nan (getf *dxbc-fenv* :nan :preserve))
           (f (dxbc-fmt w))
           (kind (getf options :result :float))
           (rw (or (getf options :rw) w))
           (rf (if (eq kind :int) nil (dxbc-fmt rw)))
           (core (cond ((getf options :ulp) `(dxbc-ulp ,rw ,(getf options :ulp) ,expr))
                       ((getf options :inexact) `(dxbc-inexact ,rw ,expr))
                       (t expr)))
           (r (gensym "R"))
           (out (if (null rf)
                    core
                    (let* ((o (ecase denorm
                                (:preserve r)
                                (:flush `(fftz ,rf ,r))
                                (:any `(dxbc-either ,r (fftz ,rf ,r)))))
                           (o (if (eq nan :fast)
                                  `(if ,(dxbc-nonfinite-form rf r) (undefined ,rw) (dxbc-fzsign ,rw ,o))
                                  o)))
                      (cond ((eq o r) core)
                            ((= (count r (dxbc-flatten o)) 1) (subst core r o))
                            (t `(let ((,r ,core)) ,o))))))
           (guard (getf options :guard))
           (body (if guard `(if ,(first guard) ,(second guard) ,out) out))
           (body (if (eq nan :fast)
                     `(if ,(if (cdr vars)
                               `(or ,@(mapcar (lambda (v) (dxbc-nonfinite-form f v)) vars))
                               (dxbc-nonfinite-form f (car vars)))
                          (undefined ,rw)
                          ,body)
                     body))
           (body (ecase denorm
                   (:preserve body)
                   (:flush `(let ,(mapcar (lambda (v) `(,v (fdaz ,f ,v))) vars) ,body))
                   (:any `(let ,(mapcar (lambda (v) `(,v (dxbc-either ,v (fdaz ,f ,v)))) vars) ,body)))))
      (dxbc-tmpl body subst)))

  (defun dxbc-tmpl (form subst)
    (cond
      ((symbolp form) (let ((a (assoc form subst))) (if a (cdr a) form)))
      ((atom form) form)
      ((eq (car form) 'quote) form)
      ((eq (car form) 'fop)
       (destructuring-bind (w vars expr &rest options) (cdr form)
         (dxbc-fop-form (dxbc-tmpl w subst) vars (dxbc-tmpl expr subst)
                        (mapcar (lambda (f) (dxbc-tmpl f subst)) options) subst)))
      (t
       (let ((head (if (consp (car form)) (dxbc-tmpl (car form) subst) (car form)))
             (args (mapcar (lambda (f) (dxbc-tmpl f subst)) (cdr form))))
         (case head
           (ffmt (dxbc-fmt (first args)))
           (fnonfinite (if (eq (getf *dxbc-fenv* :nan) :fast) `(undefined ,(first args)) (second args)))
           (t (dxbc-fold (cons head args))))))))

  ;; ---- DEFDXBC ----

  (defstruct (dxbc-sem (:conc-name dxbcs-))
    params
    doc
    clauses
    expander)

  (defun dxbc-parse-clause (clause)
    (let* ((kind (first clause))
           (vars (second clause))
           (rest (cddr clause))
           (req t))
      (when (eq (first rest) :require)
        (setq req (second rest) rest (cddr rest)))
      (list kind vars req (if (cdr rest) (cons 'progn rest) (car rest)))))

  (defmacro defdxbc (op params &body clauses)
    "Define the semantics of DXBC SM 5.0/5.1 instruction OP in the core vocabulary."
    (let* ((doc (when (stringp (first clauses)) (pop clauses)))
           (expand (find :expand clauses :key #'car))
           (comp (remove :expand clauses :key #'car)))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (let ((inst (dxbc-find-inst ',op)))
           (unless (= (length ',params) (length (dxbci-params inst)))
             (error "DEFDXBC ~A: parameter count ~D differs from table ~S"
                    (dxbci-name inst) (length ',params) (dxbci-params inst)))
           (setf (dxbci-sem inst)
                 (make-dxbc-sem
                  :params ',params
                  :doc ,doc
                  :clauses ',(mapcar #'dxbc-parse-clause comp)
                  :expander ,(when expand
                               `(lambda ,(second expand) ,@(cddr expand))))))
         ',op)))

  ;; ---- instantiation ----

  (defun dxbc-sem-lambda (op rtype &key ops lits (fenv *dxbc-fenv*))
    "Instantiate DXBC instruction OP for result type RTYPE (and operand types
     OPS, default RTYPE for each), under float environment FENV.
     Returns a canonical lambda (lambda (params...) (declare ...) body)."
    (let* ((*dxbc-fenv* fenv)
           (inst (dxbc-find-inst op))
           (sem (or (dxbci-sem inst) (error "no semantics for DXBC instruction ~A" (dxbci-name inst))))
           (rt (dxbc-type rtype))
           (params (dxbcs-params sem))
           (ts (mapcar #'dxbc-type (or ops (make-list (length params) :initial-element rt))))
           (body (if (dxbcs-expander sem)
                     (funcall (dxbcs-expander sem) rt ts lits)
                     (dxbc-instantiate-comp inst sem rt ts))))
      `(lambda ,params
         (declare ,@(mapcar (lambda (p ty)
                              (let ((bits (dxbc-type-bits ty)))
                                (if (> bits 0) `(type (unsigned-byte ,bits) ,p) `(ignorable ,p))))
                            params ts)
                  (ignorable ,@params))
         ,body)))

  (defun dxbc-instantiate-comp (inst sem rt ts)
    (let* ((first-t (or (first ts) rt))
           (params (dxbcs-params sem)))
      (multiple-value-bind (c w n) (dxbc-comp first-t)
        (multiple-value-bind (rc rw rn) (dxbc-comp rt)
          (declare (ignore rc))
          (let ((clause (assoc c (dxbcs-clauses sem))))
            (unless clause
              (error "DXBC ~A: no ~S clause for ~S" (dxbci-name inst) c first-t))
            (destructuring-bind (kind vars req tmpl) clause
              (declare (ignore kind))
              (let* ((subst (loop for v in vars
                                  for val in (list w rw n)
                                  collect (cons v val)))
                     (req-val (eval (dxbc-tmpl req subst))))
                (unless req-val
                  (error "DXBC ~A: type requirement ~S failed for ~S -> ~S"
                         (dxbci-name inst) req first-t rt))
                (let ((lane-body (dxbc-tmpl tmpl subst)))
                  (if (or (= n 1) (= rn 1))
                      lane-body
                      (let* ((widths (mapcar (lambda (ty) (nth-value 1 (dxbc-comp ty))) ts))
                             (vec-ps (loop for p in params for ty in ts
                                           when (> (nth-value 2 (dxbc-comp ty)) 1) collect p))
                             (vec-ws (loop for ty in ts
                                           for w1 in widths
                                           when (> (nth-value 2 (dxbc-comp ty)) 1) collect w1)))
                        `(dxbc-vmap ,n ,rw ,vec-ws (lambda ,vec-ps ,lane-body) ,@vec-ps)))))))))))

  (defmacro dxbc-eval ((op rtype &key ops lits fenv) &rest args)
    "Evaluate DXBC instruction OP instantiated at RTYPE on ARGS."
    (let ((l (if fenv
                 (dxbc-sem-lambda op rtype :ops ops :lits lits :fenv fenv)
                 (dxbc-sem-lambda op rtype :ops ops :lits lits))))
      `(,l ,@args)))

  (defmacro define-dxbc-fn (name (op rtype &key ops lits fenv))
    "Define a named function NAME from DXBC instruction OP at RTYPE."
    (let ((l (if fenv
                 (dxbc-sem-lambda op rtype :ops ops :lits lits :fenv fenv)
                 (dxbc-sem-lambda op rtype :ops ops :lits lits))))
      `(defun ,name ,(second l) ,@(cddr l)))))
