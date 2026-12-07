;;;; dxbc.lisp - the DXBC SM 5.0/5.1 host layer: DXBC operations as tiles, for every guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/spv.lisp: builds host tiles directly from DEFDXBC
;;;; semantics (ISA.DXBC:DXBC-INST-LIST / ISA.DXBC:DXBC-SEM-LAMBDA) on
;;;; scalar (:u32, :f32) and 4-lane vector types, priced by
;;;; DXBC-OP-COST-UNITS on core's GPU cost model. Defines the :dxbc-scalar
;;;; and :dxbc-int host tables, DXBC-FLOAT-HOST, and DXBC-EMIT-PLAN.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dxbc-lane-type dxbc-tile dxbc-int-ops dxbc-float-ops
            dxbc-int-tiles dxbc-scalar-int-tiles
            dxbc-float-tiles dxbc-scalar-float-tiles dxbc-tile-cost dxbc-scalar-tile-cost
            dxbc-operand-value *dxbc-float-rules* dxbc-float-body dxbc-float-leaf-p
            dxbc-float-host dxbc-scalar-float-host dxbc-emit-plan
            dxbc-strip-undef dxbc-eval-plan dxbc-prove-eq-sat
            dxbc-synth-derived dxbc-synth-structured)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (pushnew "DXBC-VMAP" *vocabulary-macros* :test #'string=)

  (defun dxbc-lane-type (kind &optional (lanes 1))
    "The DXBC SM 5.0/5.1 type of lane KIND: scalar (LANES 1) or 4-lane vector.
     Every DXBC register component is 32 bits (:u32 or :f32)."
    (if (= lanes 1)
        (ecase kind (:u32 'isa.dxbc::u32) (:f32 'isa.dxbc::f32))
        (ecase kind (:u32 'isa.dxbc::v4u32) (:f32 'isa.dxbc::v4f32))))

  (defun dxbc-lambda-body (l lanes)
    (let ((form (car (last (cddr l)))))
      (if (= lanes 1)
          (values (second l) form)
          (lane-lambda form))))

  (defparameter *dxbc-float-rules*
    `((dxbc-precision (w n x) (isa.dxbc::dxbc-ulp w n x) x)
      (dxbc-inherited (w x) (isa.dxbc::dxbc-inexact w x) x)
      (dxbc-same-result (c x) (if c x x) x)
      (dxbc-square-root (x) (if (and (= (fsign :f32 x) 1) (not (fzero-p :f32 x))) (fdefault-nan :f32) (fsqrt :f32 :rne x))
       (fsqrt :f32 :rne x))
      (dxbc-nan-flushed (f x) (fnan-p f (fdaz f x)) (fnan-p f x))
      (dxbc-inf-flushed (f x) (finf-p f (fdaz f x)) (finf-p f x))
      (dxbc-log2-one (x) (if (= (feq :f32 x (fconst :f32 1.0)) 1) 0 (flog2 :f32 x)) (flog2 :f32 x)))
    "Normalization rules for DXBC float semantics, matching *SPV-FLOAT-RULES*.")

  (defun apply-dxbc-float-rules (x)
    (let ((x (if (and (consp x) (not (eq (car x) 'quote))) (mapcar #'apply-dxbc-float-rules x) x)))
      (dolist (r *dxbc-float-rules* x)
        (destructuring-bind (name vars pattern replacement) r
          (declare (ignore name))
          (let ((b (unify pattern x vars nil)))
            (unless (eq b :fail)
              (return (apply-dxbc-float-rules (sublis b replacement)))))))))

  (defun dxbc-float-body (op rtype ops fenv &optional (lanes 1))
    (let* ((l (isa.dxbc:dxbc-sem-lambda op rtype :ops ops :fenv fenv))
           (l (canon (apply-dxbc-float-rules (if (= lanes 1) (let-inline l) l)))))
      (multiple-value-bind (params body) (dxbc-lambda-body l lanes)
        (and params (values params (float-literals body))))))

  (defun dxbc-tile (op rkind okinds &key fenv (lanes 1) (ops (mapcar (lambda (k) (dxbc-lane-type k lanes)) okinds)))
    "Build a matcher tile from DEFDXBC semantics of OP."
    (multiple-value-bind (params body)
        (if fenv
            (dxbc-float-body op (dxbc-lane-type rkind lanes) ops fenv lanes)
            (dxbc-lambda-body (canon (let-inline (isa.dxbc:dxbc-sem-lambda op (dxbc-lane-type rkind lanes) :ops ops))) lanes))
      (and params (not (and fenv (mentions-p body '(undefined undefined-behavior))))
           (append (list :op op :rkind rkind :params params
                         :okinds (or okinds (mapcar (constantly rkind) params)) :body body)
                   (and (= lanes 1) (list :lanes 1))))))

  (defun dxbc-int-ops ()
    "Derive (op rkind okinds) specs for all DEFDXBC integer instructions."
    (let ((out nil))
      (dolist (inst (isa.dxbc:dxbc-inst-list))
        (let ((sem (isa.dxbc::dxbci-sem inst))
              (cls (isa.dxbc::dxbci-class inst)))
          (when (and sem (null (isa.dxbc::dxbcs-expander sem))
                     (not (string= cls "Conversion")))
            (let ((cl (assoc :int (isa.dxbc::dxbcs-clauses sem))))
              (when (and cl (eq (third cl) t))
                (let ((n (length (isa.dxbc::dxbcs-params sem))))
                  (push (list (isa.dxbc::dxbci-name inst) :u32
                              (make-list n :initial-element :u32))
                        out)))))))
      (sort out #'string< :key #'first)))

  (defun dxbc-float-ops ()
    "Derive (op rkind okinds) specs for all DEFDXBC scalar/lane-wise float instructions."
    (let ((out nil))
      (dolist (inst (isa.dxbc:dxbc-inst-list))
        (let ((sem (isa.dxbc::dxbci-sem inst))
              (cls (isa.dxbc::dxbci-class inst))
              (name (isa.dxbc::dxbci-name inst)))
          (when (and sem (null (isa.dxbc::dxbcs-expander sem))
                     (not (string= cls "Conversion"))
                     (not (member name '("dp2" "dp3" "dp4") :test #'string=)))
            (let ((cl (assoc :float (isa.dxbc::dxbcs-clauses sem))))
              (when (and cl (eq (third cl) t))
                (let* ((n (length (isa.dxbc::dxbcs-params sem)))
                       (rkind (if (string= cls "Comparison") :u32 :f32))
                       (okinds (if (string= name "movc")
                                   '(:u32 :f32 :f32)
                                   (make-list n :initial-element :f32))))
                  (push (list name rkind okinds) out)))))))
      (sort out #'string< :key #'first)))

  (defun dxbc-modifier-tiles (fenv lanes)
    "Source operand modifier variants (:neg / :abs on add and mov) derived from add/mov semantics."
    (let* ((add-tl (dxbc-tile "add" :f32 '(:f32 :f32) :fenv fenv :lanes lanes))
           (mov-tl (dxbc-tile "mov" :f32 '(:f32) :fenv fenv :lanes lanes))
           (out nil))
      (when add-tl
        (let* ((ps (getf add-tl :params))
               (body (canon (float-literals `(fsub :f32 :rne ,(first ps) ,(second ps))))))
          (push (append (list :op "fsub" :rkind :f32 :params ps :okinds '(:f32 :f32) :body body)
                        (and (= lanes 1) (list :lanes 1)))
                out)))
      (when mov-tl
        (let* ((ps (getf mov-tl :params))
               (p (first ps)))
          (push (append (list :op "fneg" :rkind :f32 :params ps :okinds '(:f32)
                              :body (canon (float-literals `(fneg :f32 ,p))))
                        (and (= lanes 1) (list :lanes 1)))
                out)
          (push (append (list :op "fabs" :rkind :f32 :params ps :okinds '(:f32)
                              :body (canon (float-literals `(fabs :f32 ,p))))
                        (and (= lanes 1) (list :lanes 1)))
                out)))
      (nreverse out)))

  (defvar *dxbc-scalar-int-tiles* nil)
  (defvar *dxbc-int-tiles* nil)
  (defvar *dxbc-scalar-float-tiles* nil)
  (defvar *dxbc-float-tiles* nil)

  (defun dxbc-scalar-int-tiles ()
    (or *dxbc-scalar-int-tiles*
        (setq *dxbc-scalar-int-tiles*
              (remove nil (mapcar (lambda (s) (dxbc-tile (first s) (second s) (third s) :lanes 1))
                                  (dxbc-int-ops))))))

  (defun dxbc-int-tiles ()
    (or *dxbc-int-tiles*
        (setq *dxbc-int-tiles*
              (remove nil (mapcar (lambda (s) (dxbc-tile (first s) (second s) (third s) :lanes 4))
                                  (dxbc-int-ops))))))

  (defun dxbc-scalar-float-tiles (fenv)
    (or (cdr (assoc fenv *dxbc-scalar-float-tiles* :test #'equal))
        (let ((tiles (append
                      (remove nil
                              (mapcar (lambda (s)
                                        (dxbc-tile (first s) (second s) (third s) :fenv fenv :lanes 1))
                                      (dxbc-float-ops)))
                      (dxbc-modifier-tiles fenv 1))))
          (push (cons fenv tiles) *dxbc-scalar-float-tiles*)
          tiles)))

  (defun dxbc-float-tiles (fenv)
    (or (cdr (assoc fenv *dxbc-float-tiles* :test #'equal))
        (let ((tiles (append
                      (remove nil
                              (mapcar (lambda (s)
                                        (dxbc-tile (first s) (second s) (third s) :fenv fenv :lanes 4))
                                      (dxbc-float-ops)))
                      (dxbc-modifier-tiles fenv 4))))
          (push (cons fenv tiles) *dxbc-float-tiles*)
          tiles)))

  (defun dxbc-scalar-tile-cost (op kind)
    (let* ((base (cond ((string= op "fsub") "add")
                       ((member op '("fneg" "fabs") :test #'equal) "mov")
                       (t op)))
           (f (find-symbol "DXBC-OP-COST-UNITS" :isa.dxbc)))
      (if (and f (fboundp f))
          (or (funcall f base (dxbc-lane-type kind 1)) 1000000)
          1)))

  (defun dxbc-tile-cost (op kind)
    (let* ((base (cond ((string= op "fsub") "add")
                       ((member op '("fneg" "fabs") :test #'equal) "mov")
                       (t op)))
           (f (find-symbol "DXBC-OP-COST-UNITS" :isa.dxbc)))
      (if (and f (fboundp f))
          (or (funcall f base (dxbc-lane-type kind 4)) 1000000)
          1)))

  (defun dxbc-operand-value (kind x)
    (declare (ignore kind))
    `(wrap 32 ,x))

  (defun dxbc-float-leaf-p (expr kind leaves)
    (or (and (eq kind :f32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :u32) (or (member expr leaves) (integerp expr)))))

  (defun dxbc-scalar-leaf-p (expr kind leaves)
    (declare (ignore kind))
    (or (member expr leaves) (integerp expr)))

  (define-isel-host :dxbc-scalar
    :tiles dxbc-scalar-int-tiles :leaf-p dxbc-scalar-leaf-p
    :cost dxbc-scalar-tile-cost :operand dxbc-operand-value)

  (define-isel-host :dxbc-int
    :tiles dxbc-int-tiles :cost dxbc-tile-cost :operand dxbc-operand-value)

  (defun dxbc-scalar-float-host (fenv)
    (list :tiles (lambda () (dxbc-scalar-float-tiles fenv))
          :leaf-p #'dxbc-float-leaf-p
          :cost #'dxbc-scalar-tile-cost
          :operand #'dxbc-operand-value))

  (defun dxbc-float-host (fenv)
    (list :tiles (lambda () (dxbc-float-tiles fenv))
          :leaf-p #'dxbc-float-leaf-p
          :cost #'dxbc-tile-cost
          :operand #'dxbc-operand-value))

  ;; ---- DXBC SM 5.0/5.1 token plan emitter ----

  (defun dxbc-emit-plan (m plan leaf-map)
    "Emit SM 5.0/5.1 instructions for matcher PLAN into dxbc-module M.
     Supports operand negate/abs modifiers (:fsub / :fneg / :fabs) as well
     as all DEFDXBC ops. Returns resulting vref."
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond
            ((integerp v) (isa.dxbc::dxbc-const-u32 m (ldb (byte 32 0) v)))
            ((cdr (assoc v leaf-map :test #'equal)))
            (t (error "DXBC-EMIT-PLAN: unbound leaf ~S" v))))
        (let* ((op (second plan))
               (rkind (third plan))
               (okinds (fourth plan))
               (sub-plans (cddddr plan))
               (args (mapcar (lambda (sub ok)
                               (if (and (eq (car sub) :leaf) (integerp (second sub)))
                                   (let ((imm (second sub)))
                                     (case ok
                                       (:f32 (isa.dxbc::dxbc-const-f32 m (ldb (byte 32 0) imm)))
                                       (otherwise (isa.dxbc::dxbc-const-u32 m (ldb (byte 32 0) imm)))))
                                   (dxbc-emit-plan m sub leaf-map)))
                             sub-plans okinds)))
          (cond
            ((string= op "fsub")
             (isa.dxbc::dxbc-emit-op2 m isa.dxbc::+dxbc-op-add+
                                      (first args) (second args) 1 0 isa.dxbc::+dxbc-opmod-neg+))
            ((string= op "fneg")
             (isa.dxbc::dxbc-emit-op1 m isa.dxbc::+dxbc-op-mov+
                                      (first args) 1 isa.dxbc::+dxbc-opmod-neg+))
            ((string= op "fabs")
             (isa.dxbc::dxbc-emit-op1 m isa.dxbc::+dxbc-op-mov+
                                      (first args) 1 isa.dxbc::+dxbc-opmod-abs+))
            (t
             (apply #'isa.dxbc::dxbc-emit-inst m op (dxbc-lane-type rkind 1) args))))))

  ;; ---- Shared sample-guided CEGIS + structural LET/IF derivation ----
  ;; Used by both spvdxbc and dxbcspv to derive plans directly from defspirv /
  ;; defdxbc tile semantics and verify integer equivalence with prove-same.

  (defun dxbc-mask32 (v) (ldb (byte 32 0) v))

  (defun dxbc-strip-undef (body)
    "Strip an outer (IF guard UNDEF expr) from BODY; return (values expr assume)."
    (if (and (consp body) (eq (car body) 'if) (= (length body) 4)
             (consp (third body))
             (member (car (third body)) '(core:undefined core:undefined-behavior)))
        (values (fourth body) `(not ,(second body)))
        (values body nil)))

  (defun dxbc-eval-plan (plan tiles)
    "Instantiate a tile PLAN into a core-vocabulary Lisp expression over TILES."
    (if (eq (car plan) :leaf)
        (second plan)
        (let* ((op (second plan)) (rkind (third plan)) (okinds (fourth plan))
               (tl (or (find-if (lambda (x) (and (equal (getf x :op) op)
                                                 (eq (getf x :rkind) rkind)
                                                 (equal (getf x :okinds) okinds)))
                                tiles)
                       (find-if (lambda (x) (and (equal (getf x :op) op)
                                                 (eq (getf x :rkind) rkind)))
                                tiles)))
               (args (mapcar (lambda (sub) (dxbc-eval-plan sub tiles)) (cddddr plan))))
          (sublis (mapcar #'cons (getf tl :params) args) (tile-defined-body tl)))))

  (defun dxbc-unwrap-bool (expr)
    (let ((c (canon expr)))
      (loop
        (cond
          ((and (consp c) (eq (car c) 'core:b2i) (= (length c) 2))
           (setq c (second c)))
          ((and (consp c) (member (car c) '(= equal)) (= (length c) 3)
                (equal (third c) 1) (consp (second c)) (eq (car (second c)) 'core:b2i))
           (setq c (second (second c))))
          ((and (consp c) (eq (car c) '/=) (= (length c) 3)
                (equal (third c) 0) (consp (second c)) (eq (car (second c)) 'core:b2i))
           (setq c (second (second c))))
          ((and (consp c) (eq (car c) '=) (= (length c) 3)
                (equal (third c) 0) (consp (second c)) (eq (car (second c)) 'core:b2i))
           (setq c (list 'not (second (second c)))))
          (t (return c))))))

  (defun dxbc-if-branch-simp (expr cond val)
    (cond
      ((atom expr) expr)
      ((and (eq (car expr) 'if) (= (length expr) 4))
       (let ((u (dxbc-unwrap-bool (second expr))))
         (cond
           ((equal u cond)
            (dxbc-if-branch-simp (if val (third expr) (fourth expr)) cond val))
           ((equal u `(not ,cond))
            (dxbc-if-branch-simp (if val (fourth expr) (third expr)) cond val))
           (t (cons 'if (mapcar (lambda (x) (dxbc-if-branch-simp x cond val)) (cdr expr)))))))
      (t (cons (dxbc-if-branch-simp (car expr) cond val)
               (dxbc-if-branch-simp (cdr expr) cond val)))))

  (defun dxbc-split-prove-if (a b fields assume)
    (let ((ca (canon (let-inline a)))
          (cb (canon (let-inline b))))
      (when (and (consp ca) (eq (car ca) 'if) (= (length ca) 4))
        (let* ((cf (second ca))
               (t-a (third ca)) (f-a (fourth ca))
               (t-b (dxbc-if-branch-simp cb cf t))
               (f-b (dxbc-if-branch-simp cb cf nil))
               (t-asm (if assume `(and ,assume ,cf) cf))
               (f-asm (if assume `(and ,assume (not ,cf)) `(not ,cf)))
               (rt (prove-same t-a t-b :fields fields :assume t-asm))
               (rf (and (eq (car rt) :proved)
                        (prove-same f-a f-b :fields fields :assume f-asm))))
          (when (and (eq (car rt) :proved) (eq (car rf) :proved))
            '(:proved))))))

  (defun dxbc-prove-eq-sat (a b fields assume)
    "Verify equivalence of core expressions A and B via CDCL SAT (PROVE-SAME),
     splitting shared top-level IF guards and enumerating symbolic bitfield bounds."
    (or (dxbc-split-prove-if a b fields assume)
        (let ((res (prove-same a b :fields fields :assume assume)))
          (when (eq (car res) :proved) (return-from dxbc-prove-eq-sat res))
          (when (eq (car res) :unsupported)
            (when (equal (canon (let-inline a)) (canon (let-inline b)))
              (return-from dxbc-prove-eq-sat '(:proved)))
            (let ((wvar (find-if (lambda (fc) (member (symbol-name (car fc)) '("COUNT" "WIDTH") :test #'string=)) fields))
                  (ovar (find-if (lambda (fc) (string= (symbol-name (car fc)) "OFFSET")) fields)))
              (when wvar
                (let ((all-ok t) (rem-fields (remove ovar (remove wvar fields)))
                      (ovals (if ovar '(0 1 7 15 24 31 32) '(nil))))
                  (dolist (wval '(0 1 8 16 31 32))
                    (dolist (oval ovals)
                      (let* ((aw (subst wval (car wvar) a)) (bw (subst wval (car wvar) b))
                             (asw (and assume (subst wval (car wvar) assume)))
                             (awo (if ovar (subst oval (car ovar) aw) aw))
                             (bwo (if ovar (subst oval (car ovar) bw) bw))
                             (aswo (and asw (if ovar (subst oval (car ovar) asw) asw)))
                             (r (prove-same awo bwo :fields rem-fields :assume aswo)))
                        (unless (eq (car r) :proved) (setq all-ok nil) (return))))
                    (unless all-ok (return)))
                  (when all-ok (return-from dxbc-prove-eq-sat '(:proved)))))))
          res)))

  (defun dxbc-eval-compile (params body guard)
    (eval `(function (lambda ,params
                       (declare (ignorable ,@params))
                       ,(if guard `(if ,guard :undef ,body) body)))))

  (defun dxbc-int-samples (params okinds assume)
    (let* ((edges '(#x00000000 #x00000001 #x00000002 #x00000003 #x00000007 #x0000000F
                    #x00000011 #x00000018 #x0000001E #x0000001F #x00000020
                    #x7FFFFFFF #x80000000 #xFFFFFFFF #x12345678 #xDEADBEEF))
           (assume-fn (when assume
                        (eval `(function (lambda ,params (declare (ignorable ,@params)) ,assume)))))
           (out nil))
      (when (= (length params) 2)
        (dolist (pair '((31 1) (31 2) (30 3) (16 17) (16 16) (1 31) (2 31) (0 31) (31 0) (31 31)))
          (when (every (lambda (k) (not (eq k :bool))) okinds)
            (when (or (null assume-fn) (apply assume-fn pair))
              (pushnew pair out :test #'equal)))))
      (when (>= (length params) 3)
        (dolist (pair '((0 32) (0 0) (0 1) (31 1) (31 2) (16 16) (16 17) (8 8) (7 5) (24 16) (31 31) (31 32)))
          (let ((vals (loop for k in okinds for i from 0
                            collect (cond ((eq k :bool) (mod i 2))
                                          ((= i (- (length params) 2)) (first pair))
                                          ((= i (- (length params) 1)) (second pair))
                                          ((= i 0) #x80000001)
                                          (t #xA5A55A5A)))))
            (when (or (null assume-fn) (apply assume-fn vals))
              (pushnew vals out :test #'equal)))))
      (dotimes (try 400)
        (when (>= (length out) 18) (return))
        (let ((vals
               (loop for k in okinds for i from 0
                     collect (cond
                               ((eq k :bool) (if (logbitp (mod i 4) try) 1 0))
                               ((= try 0) 0)
                               ((= try 1) #xFFFFFFFF)
                               ((= try 2) (if (= i 0) #x12345678 7))
                               ((< try 40) (nth (mod (+ (* try 7) (* i 5)) (length edges)) edges))
                               ((< try 90) (mod (+ (* try 13) (* i 11)) 33))
                               (t (rnd 32))))))
          (when (or (null assume-fn) (apply assume-fn vals))
            (unless (member vals out :test #'equal)
              (push vals out)))))
      (nreverse out)))

  (defun dxbc-float-samples (params okinds)
    (let ((fedges '(#x00000000 #x80000000 #x3F800000 #xBF800000
                    #x40000000 #xC0000000 #x40600000 #xC0600000
                    #x3FC00000 #xBFC00000 #x40200000 #x3F000000
                    #x00800000 #x7F800000 #xFF800000 #x7FC00000))
          (out nil))
      (cond
        ((= (length params) 1)
         (dolist (x fedges)
           (push (list (if (eq (first okinds) :bool) (mod x 2) x)) out)))
        ((= (length params) 2)
         (let ((fsub '(#x00000000 #x80000000 #x3F800000 #xBF800000 #x40000000 #x7F800000 #xFF800000 #x7FC00000)))
           (dolist (a fsub)
             (dolist (b fsub)
               (push (list (if (eq (first okinds) :bool) (mod a 2) a)
                           (if (eq (second okinds) :bool) (mod b 2) b))
                     out)))))
        (t
         (dolist (c '(0 1))
           (dolist (a '(#x00000000 #x3F800000 #xBF800000 #x7F800000 #x7FC00000))
             (dolist (b '(#x80000000 #x40000000 #xFF800000))
               (push (list (if (eq (first okinds) :bool) c (if (= c 0) 0 #xFFFFFFFF)) a b) out))))))
      (nreverse out)))

  (defun dxbc-res-compat (tr want &optional strict-types)
    (if strict-types
        (eq tr want)
        (or (eq tr want)
            (and (eq want :bool) (eq tr :u32))
            (and (eq want :u32) (eq tr :bool)))))

  (defun dxbc-s32-eval-all (fn arg-sigs nsamples)
    (loop for i below nsamples
          for v = (apply fn (mapcar (lambda (s) (nth i s)) arg-sigs))
          when (not (integerp v)) do (return nil)
          collect (ldb (byte 32 0) v)))

  (defun dxbc-s32-rest-match (fn arg-sigs target nsamples)
    (loop for i from 1 below nsamples
          for y in (cdr target)
          for v = (apply fn (mapcar (lambda (s) (nth i s)) arg-sigs))
          always (and (integerp v) (= (ldb (byte 32 0) v) y))))

  (defun dxbc-s32-combos (opools acc-c acc-s acc-p)
    (if (null opools)
        (list (list acc-c (reverse acc-s) (reverse acc-p)))
        (let ((head (car opools)))
          (if (eq head :hole)
              (dxbc-s32-combos (cdr opools) acc-c (cons :hole acc-s) (cons :hole acc-p))
              (loop for x in head
                    nconc (dxbc-s32-combos (cdr opools) (+ acc-c (first x))
                                            (cons (third x) acc-s) (cons (second x) acc-p)))))))

  (defun dxbc-s32-diverse-top (sorted-entries limit per-op &optional per-op3)
    (let ((counts (make-hash-table :test 'equal)) (out nil) (n 0))
      (dolist (v sorted-entries)
        (when (>= n limit) (return))
        (let* ((p (second v))
               (sub0 (and (consp p) (eq (car p) :op) (car (cddddr p))))
               (sub1 (and (consp p) (eq (car p) :op) (cadr (cddddr p))))
               (arity (if (and (consp p) (eq (car p) :op)) (length (cddddr p)) 0))
               (cap (if (and per-op3 (>= arity 3)) per-op3 per-op))
               (k (if (eq (car p) :leaf)
                      :leaf
                      (list (second p)
                            (and (consp sub0) (eq (car sub0) :op) (second sub0))
                            (and (consp sub1) (eq (car sub1) :op) (second sub1))
                            (fourth v))))
               (c (gethash k counts 0)))
          (when (or (eq k :leaf) (< c cap))
            (incf (gethash k counts 0))
            (push v out)
            (incf n))))
      (nreverse out)))

  (defun dxbc-s32-match-indices (vals idx target limit)
    (let ((i0 (first idx)) (y0 (nth (first idx) target)))
      (loop for v in vals
            when (and (or (null limit) (< (first v) limit))
                      (= (dxbc-mask32 (nth i0 (third v))) y0)
                      (every (lambda (i) (= (dxbc-mask32 (nth i (third v))) (nth i target))) (cdr idx)))
            do (return v))))

  (defun dxbc-synth-derived (def-body rkind params okinds assume tiles cost-fn prove-fn
                              &key float-p extra-leaves fixed-samples fixed-target strict-types)
    "Sample-guided CEGIS + SAT bottom-up synthesizer over arbitrary host TILES."
    (let* ((samples (or fixed-samples
                        (if float-p
                            (dxbc-float-samples params okinds)
                            (dxbc-int-samples params okinds assume))))
           (spec-params (append params (mapcar #'second extra-leaves)))
           (spec-fn (unless fixed-target
                      (eval `(function (lambda ,spec-params (declare (ignorable ,@spec-params)) ,def-body)))))
           (target (or fixed-target
                       (loop for s in samples for idx from 0
                             collect (let* ((es (append s (mapcar (lambda (el) (nth idx (third el))) extra-leaves)))
                                            (v (apply spec-fn es)))
                                       (cond ((eq v t) 1)
                                             ((null v) 0)
                                             ((integerp v) (dxbc-mask32 v))
                                             (t :undef))))))
           (valid-idx (loop for y in target for i from 0 unless (eq y :undef) collect i)))
      (when (null valid-idx) (return-from dxbc-synth-derived (values nil nil)))
      (setq samples (mapcar (lambda (i) (nth i samples)) valid-idx)
            target (mapcar (lambda (i) (nth i target)) valid-idx))
      (let* ((nsamples (length samples))
             (goal0 (first target))
             (consts (remove-duplicates
                      (append (if float-p
                                  '(0 1 #x3F800000 #x7F800000 #xFFFFFFFF)
                                  '(0 1 31 32 #xFFFFFFFF))
                              (constants-of def-body))))
             (l0 nil) (l1 nil) (l2 nil)
             (seen (make-hash-table :test 'equal))
             (compiled (mapcar (lambda (tl)
                                 (multiple-value-bind (tbody tguard) (tile-defined-body tl)
                                   (list tl (dxbc-eval-compile (getf tl :params) tbody tguard))))
                               tiles))
             (fields (mapcar (lambda (p k) (cons p (if (eq k :bool) 1 32))) params okinds))
             (best-c nil) (best-p nil))
        (flet ((keep-val (cost plan sig tr)
                 (let* ((key (list sig tr)) (old (gethash key seen)))
                   (when (or (null old) (< cost (first old)))
                     (let ((e (list cost plan sig tr nil)))
                       (setf (gethash key seen) e)
                       e))))
               (try-cand (cost plan sig tr)
                 (when (and (dxbc-res-compat tr rkind strict-types)
                            (or (null best-c) (< cost best-c))
                            (loop for x in sig for y in target
                                  always (and (integerp x) (= (ldb (byte 32 0) x) y))))
                   (let ((pr (if prove-fn (funcall prove-fn plan fields) '(:proved))))
                     (when (eq (car pr) :proved)
                       (setq best-c cost best-p plan)))))
               (try-l3 (vals-pool conds-pool)
                 (dolist (sel-op '("movc" "OpSelect"))
                   (dolist (sel-tl (remove-if-not (lambda (tl)
                                                    (and (equal (getf tl :op) sel-op)
                                                         (dxbc-res-compat (getf tl :rkind) rkind strict-types)))
                                                  tiles))
                     (let* ((ck (first (getf sel-tl :okinds)))
                            (vk (second (getf sel-tl :okinds)))
                            (scost (funcall cost-fn sel-op (getf sel-tl :rkind)))
                            (conds (stable-sort
                                    (remove-if-not (lambda (v)
                                                     (and (not (eq (car (second v)) :leaf))
                                                          (eq (fourth v) ck)
                                                          (or (null best-c) (< (+ scost (first v)) best-c))))
                                                   conds-pool)
                                    #'< :key #'first))
                            (vals (remove-if-not (lambda (v)
                                                   (or (eq (fourth v) vk)
                                                       (and (not strict-types) (eq vk :u32) (eq (fourth v) :bool))))
                                                 vals-pool)))
                       (dolist (cv conds)
                         (when (and best-c (>= (+ scost (first cv)) best-c)) (return))
                         (let* ((csig (third cv))
                                (t-idx (loop for x in csig for i from 0 unless (= x 0) collect i))
                                (f-idx (loop for x in csig for i from 0 when (= x 0) collect i)))
                           (when (and t-idx f-idx)
                             (let* ((rem1 (and best-c (- best-c scost (first cv))))
                                    (tv (dxbc-s32-match-indices vals t-idx target rem1))
                                    (rem2 (and tv best-c (- best-c scost (first cv) (first tv))))
                                    (fv (and tv (dxbc-s32-match-indices vals f-idx target rem2))))
                               (when (and tv fv)
                                 (let ((c (+ scost (first cv) (first tv) (first fv)))
                                       (plan (list :op sel-op (getf sel-tl :rkind) (getf sel-tl :okinds)
                                                   (second cv) (second tv) (second fv))))
                                   (when (or (null best-c) (< c best-c))
                                     (let ((pr (if prove-fn (funcall prove-fn plan fields) '(:proved))))
                                       (when (eq (car pr) :proved)
                                         (setq best-c c best-p plan)))))))))))))))
          ;; Identity/copy check before L1
          (when (or (equal def-body (first params))
                    (and (consp def-body) (eq (car def-body) 'wrap) (equal (third def-body) (first params))))
            (let ((copy-tl (find-if (lambda (tl) (and (member (getf tl :op) '("mov" "OpCopyObject") :test #'equal)
                                                      (dxbc-res-compat (getf tl :rkind) rkind strict-types)))
                                    tiles)))
              (when copy-tl
                (let ((plan (list :op (getf copy-tl :op) (getf copy-tl :rkind) (getf copy-tl :okinds)
                                  `(:leaf ,(first params)))))
                  (when (or (null prove-fn) (eq (car (funcall prove-fn plan fields)) :proved))
                    (return-from dxbc-synth-derived (values (funcall cost-fn (getf copy-tl :op) (getf copy-tl :rkind)) plan)))))))
          ;; L0
          (loop for p in params for k in okinds for i from 0
                do (let* ((sig (mapcar (lambda (s) (nth i s)) samples))
                          (e (list 0 `(:leaf ,p) sig k nil)))
                     (push e l0)
                     (setf (gethash (list sig k) seen) e)))
          (dolist (el extra-leaves)
            (let ((e (list (first el) `(:leaf ,(second el)) (third el) (fourth el) nil)))
              (push e l0)
              (setf (gethash (list (third el) (fourth el)) seen) e)))
          (dolist (c consts)
            (let* ((cv (ldb (byte 32 0) c))
                   (ck (if (or strict-types (not (or (= cv 0) (= cv 1)))) :u32 :bool))
                   (sig (make-list nsamples :initial-element cv)))
              (push (list 0 `(:leaf ,c) sig ck t) l0)
              (when (and float-p (/= cv 1))
                (push (list 0 `(:leaf ,c) sig :f32 t) l0))))
          (setq l0 (nreverse l0))
          ;; L1
          (dolist (tc compiled)
            (let* ((tl (first tc)) (fn (second tc))
                   (op (getf tl :op)) (tr (getf tl :rkind)) (toks (getf tl :okinds))
                   (arity (length toks))
                   (tcost (funcall cost-fn op tr)))
              (unless (or (> arity 4)
                          (and (= arity 4) (< (+ (length params) (length extra-leaves)) 3))
                          (equal op "mov") (equal op "OpCopyObject"))
                (let ((cands (mapcar (lambda (ok)
                                       (remove-if-not (lambda (v)
                                                        (and (or (eq (fourth v) ok)
                                                                 (and (not strict-types) (eq ok :u32) (eq (fourth v) :bool)))
                                                             (or (< arity 4) (not (fifth v)))))
                                                      l0))
                                     toks)))
                  (when (every #'identity cands)
                    (labels ((rec1 (pos acc-c acc-p acc-s nconst nonconst)
                               (cond
                                 ((> nconst (if float-p 2 1)))
                                 ((= pos arity)
                                  (when nonconst
                                    (let ((sig (dxbc-s32-eval-all fn (reverse acc-s) nsamples)))
                                      (when sig
                                        (let ((plan (list* :op op tr toks (reverse acc-p))))
                                          (try-cand acc-c plan sig tr)
                                          (let ((e (keep-val acc-c plan sig tr)))
                                            (when e (push e l1))))))))
                                 (t (dolist (v (nth pos cands))
                                      (rec1 (1+ pos) (+ acc-c (first v)) (cons (second v) acc-p)
                                            (cons (third v) acc-s)
                                            (if (fifth v) (1+ nconst) nconst)
                                            (or nonconst (not (fifth v)))))))))
                      (rec1 0 tcost nil nil 0 nil)))))))
          (when best-p (return-from dxbc-synth-derived (values best-c best-p)))
          (setq l1 (nreverse (remove-if-not (lambda (v) (eq (gethash (list (third v) (fourth v)) seen) v)) l1)))
          (let* ((l1-all (stable-sort (copy-list l1) #'< :key #'first))
                 (l1-div (if (>= (+ (length params) (length extra-leaves)) 3)
                             (dxbc-s32-diverse-top l1-all 160 4)
                             (dxbc-s32-diverse-top l1-all 600 20 3))))
            (setq l1 l1-div)
            (flet ((run-l2 (save-l2-p)
                     (dolist (tc (stable-sort (copy-list compiled) #'< :key (lambda (x) (length (getf (first x) :okinds)))))
                       (let* ((tl (first tc)) (fn (second tc))
                              (op (getf tl :op)) (tr (getf tl :rkind)) (toks (getf tl :okinds))
                              (arity (length toks))
                              (tcost (funcall cost-fn op tr))
                              (compat-p (dxbc-res-compat tr rkind strict-types)))
                         (when (and (or save-l2-p compat-p)
                                    (or (<= arity 2) (and (<= (length params) 2) (member op '("imad" "umad") :test #'equal)))
                                    (<= tcost 5000)
                                    (not (member op '("mov" "OpCopyObject") :test #'equal)))
                           (loop for var-pos from 0 below (if (> arity 2) 1 arity)
                                 for vk = (nth var-pos toks)
                                 for vpool = (remove-if-not (lambda (v)
                                                              (or (eq (fourth v) vk)
                                                                  (and (not strict-types) (eq vk :u32) (eq (fourth v) :bool))))
                                                            l1)
                                 when vpool do
                                 (let* ((opools (loop for ok in toks for j from 0
                                                      collect (if (= j var-pos)
                                                                  :hole
                                                                  (remove-if-not (lambda (v)
                                                                                   (and (or (eq (fourth v) ok)
                                                                                            (and (not strict-types) (eq ok :u32) (eq (fourth v) :bool)))
                                                                                        (or (<= arity 2) (fifth v))))
                                                                                 l0))))
                                        (fixed-list (dxbc-s32-combos opools tcost nil nil)))
                                   (dolist (fx fixed-list)
                                     (let ((acc-c (first fx)) (r-s (second fx)) (r-p (third fx)))
                                       (when (or (null best-c) (< acc-c best-c))
                                         (dolist (v vpool)
                                           (let ((c (+ acc-c (first v))))
                                             (when (and best-c (>= c best-c)) (return))
                                             (let* ((args0 (loop for s in r-s collect (if (eq s :hole) (first (third v)) (first s))))
                                                    (y0 (apply fn args0)))
                                               (when (integerp y0)
                                                 (let ((full-s (when (or save-l2-p (and compat-p (= (dxbc-mask32 y0) goal0)))
                                                                 (loop for s in r-s collect (if (eq s :hole) (third v) s)))))
                                                   (when (and compat-p (= (dxbc-mask32 y0) goal0)
                                                              (dxbc-s32-rest-match fn full-s target nsamples))
                                                     (let ((plan (list* :op op tr toks
                                                                        (loop for p in r-p collect (if (eq p :hole) (second v) p))))
                                                           (sig (dxbc-s32-eval-all fn full-s nsamples)))
                                                       (when sig (try-cand c plan sig tr))))
                                                   (when save-l2-p
                                                     (let ((sig (dxbc-s32-eval-all fn full-s nsamples)))
                                                       (when sig
                                                         (let ((plan (list* :op op tr toks
                                                                            (loop for p in r-p collect (if (eq p :hole) (second v) p)))))
                                                           (let ((e (keep-val c plan sig tr)))
                                                             (when e (push e l2))))))))))))))))))))
                     (when save-l2-p
                       (let ((cmps1 (remove-if-not (lambda (v)
                                                     (and (member (fourth v) '(:u32 :bool))
                                                          (not (eq (car (second v)) :leaf))
                                                          (<= (first v) 3500)
                                                          (not (some (lambda (sp) (and (eq (car sp) :leaf) (integerp (second sp))))
                                                                     (cddddr (second v))))))
                                                   l1)))
                         (setq cmps1 (subseq cmps1 0 (min 30 (length cmps1))))
                         (dolist (tc compiled)
                           (let* ((tl (first tc)) (fn (second tc))
                                  (op (getf tl :op)) (tr (getf tl :rkind)) (toks (getf tl :okinds))
                                  (tcost (funcall cost-fn op tr)))
                             (when (and (= (length toks) 2) (<= tcost 1500)
                                        (eq (first toks) :u32) (eq (second toks) :u32))
                               (dolist (a cmps1)
                                 (dolist (b cmps1)
                                   (let ((sig (dxbc-s32-eval-all fn (list (third a) (third b)) nsamples))
                                         (c (+ tcost (first a) (first b))))
                                     (when sig
                                       (let ((plan (list :op op tr toks (second a) (second b))))
                                         (try-cand c plan sig tr)
                                         (let ((e (keep-val c plan sig tr)))
                                           (when e (push e l2)))))))))))))))
              (run-l2 nil)
              (when best-p (return-from dxbc-synth-derived (values best-c best-p)))
              (try-l3 (stable-sort (append l0 l1-all) #'< :key #'first) l1-all)
              (when best-p (return-from dxbc-synth-derived (values best-c best-p)))
              (run-l2 t)
              (when best-p (return-from dxbc-synth-derived (values best-c best-p)))
              (setq l2 (nreverse (remove-if-not (lambda (v) (eq (gethash (list (third v) (fourth v)) seen) v)) l2)))
              (setq l2 (stable-sort l2 #'< :key #'first))
              (let* ((l2-comb (remove-if-not
                               (lambda (v)
                                 (and (member (second (second v))
                                              '("or" "and" "xor" "OpLogicalOr" "OpLogicalAnd" "OpBitwiseOr" "OpBitwiseAnd" "OpBitwiseXor")
                                              :test #'equal)
                                      (not (some (lambda (sp) (and (eq (car sp) :leaf) (integerp (second sp))))
                                                 (cddddr (second v))))))
                               l2))
                     (l2-cmp (remove-if-not
                              (lambda (v)
                                (member (second (second v))
                                        '("ieq" "ine" "ult" "uge" "ilt" "ige" "eq" "ne" "lt" "ge"
                                          "OpIEqual" "OpINotEqual" "OpULessThan" "OpUGreaterThan" "OpUGreaterThanEqual"
                                          "OpSLessThan" "OpSGreaterThan" "OpSGreaterThanEqual"
                                          "OpFOrdEqual" "OpFUnordEqual" "OpFOrdNotEqual" "OpFUnordNotEqual"
                                          "OpFOrdLessThan" "OpFOrdLessThanEqual")
                                        :test #'equal))
                              l2))
                     (l2-cmps (append (subseq l2-comb 0 (min 200 (length l2-comb)))
                                      (subseq l2-cmp 0 (min 250 (length l2-cmp)))))
                     (vals-top (if (<= (length l2) 4000)
                                   (stable-sort (append l0 l1-all l2) #'< :key #'first)
                                   (stable-sort (append l0 l1-all (dxbc-s32-diverse-top l2 3000 12))
                                                #'< :key #'first))))
                (try-l3 vals-top (append l1-all l2-cmps))))))
        (values best-c best-p))))

  (defun dxbc-subst-plan (plan leaf-map)
    (if (eq (car plan) :leaf)
        (or (cdr (assoc (second plan) leaf-map :test #'eq)) plan)
        (list* (first plan) (second plan) (third plan) (fourth plan)
               (mapcar (lambda (s) (dxbc-subst-plan s leaf-map)) (cddddr plan)))))

  (defun dxbc-wrap-lets (vars-rhs expr)
    (if (null vars-rhs)
        expr
        `(let ((,(car (car vars-rhs)) ,(cddr (car vars-rhs))))
           ,(dxbc-wrap-lets (cdr vars-rhs) expr))))

  (defun dxbc-form-mentions (form sym)
    (cond ((eq form sym) t)
          ((atom form) nil)
          (t (or (dxbc-form-mentions (car form) sym) (dxbc-form-mentions (cdr form) sym)))))

  (defun dxbc-synth-subform-direct (form rkind params okinds assume samples extra-leaves tiles cost-fn env &optional strict-types)
    (cond
      ((integerp form) `(:leaf ,(ldb (byte 32 0) form)))
      ((and (consp form) (eq (car form) 'ones) (integerp (second form)))
       `(:leaf ,(1- (ash 1 (second form)))))
      ((member form params) `(:leaf ,form))
      ((find form extra-leaves :key #'second) `(:leaf ,form))
      ((and (consp form) (eq (car form) 'if)) nil)
      (t
       (let* ((el-used (remove-if-not (lambda (el) (dxbc-form-mentions form (second el))) extra-leaves))
              (p-used-idx (loop for p in params for i from 0 when (dxbc-form-mentions form p) collect i)))
         (when (or p-used-idx el-used)
           (let* ((form-inlined (if env (dxbc-wrap-lets (reverse env) form) form))
                  (eval-fn (eval `(function (lambda ,params (declare (ignorable ,@params)) ,form-inlined))))
                  (asm-fn (when assume
                            (let ((ia (if env (dxbc-wrap-lets (reverse env) assume) assume)))
                              (eval `(function (lambda ,params (declare (ignorable ,@params)) ,ia))))))
                  (fixed-target (mapcar (lambda (s)
                                          (if (or (null asm-fn) (apply asm-fn s))
                                              (let ((v (apply eval-fn s)))
                                                (cond ((eq v t) 1)
                                                      ((null v) 0)
                                                      ((integerp v) (dxbc-mask32 v))
                                                      (t :undef)))
                                              :undef))
                                        samples))
                  (use-p (if (and el-used (null p-used-idx))
                             (mapcar #'second el-used)
                             (mapcar (lambda (i) (nth i params)) p-used-idx)))
                  (use-ok (if (and el-used (null p-used-idx))
                              (mapcar #'fourth el-used)
                              (mapcar (lambda (i) (nth i okinds)) p-used-idx)))
                  (use-s (if (and el-used (null p-used-idx))
                             (loop for i below (length samples)
                                   collect (mapcar (lambda (el) (nth i (third el))) el-used))
                             (loop for s in samples
                                   collect (mapcar (lambda (i) (nth i s)) p-used-idx))))
                  (use-el (if (and el-used (null p-used-idx)) nil el-used))
                  (idx-ok (loop for y in fixed-target for i from 0 unless (eq y :undef) collect i)))
             (when idx-ok
               (let* ((f-use-s (mapcar (lambda (i) (nth i use-s)) idx-ok))
                      (f-use-el (mapcar (lambda (el)
                                          (list (first el) (second el)
                                                (mapcar (lambda (i) (nth i (third el))) idx-ok)
                                                (fourth el)))
                                        use-el))
                      (f-target (mapcar (lambda (i) (nth i fixed-target)) idx-ok))
                      (leaf-map (mapcar (lambda (kv) (cons (car kv) (cadr kv))) env))
                      (sub-prove (when (and (consp form) (member (car form) '(if let let*)))
                                   (lambda (vp flds)
                                     (declare (ignore flds))
                                     (let* ((spliced (dxbc-subst-plan vp leaf-map))
                                            (ce (dxbc-eval-plan spliced tiles))
                                            (pf (mapcar (lambda (p k) (cons p (if (eq k :bool) 1 32))) params okinds))
                                            (iasm (and assume (dxbc-wrap-lets (reverse env) assume))))
                                       (dxbc-prove-eq-sat form-inlined ce pf iasm))))))
                 (nth-value 1 (dxbc-synth-derived form rkind use-p use-ok nil tiles cost-fn sub-prove
                                                  :extra-leaves f-use-el
                                                  :fixed-samples f-use-s
                                                  :fixed-target f-target
                                                  :strict-types strict-types))))))))))

  (defun dxbc-synth-subform (form rkind params okinds assume samples extra-leaves tiles cost-fn &optional outer-env strict-types)
    "Recursively decompose LET/LET*/IF blocks and synthesize each component with SAT verification."
    (cond
      ((and (consp form) (member (car form) '(let let*)))
       (let ((env outer-env)
             (new-extra extra-leaves)
             (cur form))
         (loop while (and (consp cur) (member (car cur) '(let let*))) do
           (let ((bs (second cur))
                 (body-rem (car (last (cddr cur)))))
             (loop for rest-b on bs do
               (when (and (> (length rest-b) 0) new-extra (= (length rest-b) 1)
                          (consp body-rem) (eq (car body-rem) 'if))
                 (let* ((rem-form `(,(car cur) ,rest-b ,body-rem))
                        (d (dxbc-synth-subform-direct rem-form rkind params okinds assume samples new-extra tiles cost-fn env strict-types)))
                   (when d
                     (return-from dxbc-synth-subform
                       (dxbc-subst-plan d (mapcar (lambda (kv) (cons (car kv) (cadr kv))) env))))))
               (let* ((b (car rest-b))
                      (var (first b))
                      (rhs (second b))
                      (el-used (remove-if-not (lambda (el) (dxbc-form-mentions rhs (second el))) new-extra))
                      (p-used-idx (loop for p in params for i from 0 when (dxbc-form-mentions rhs p) collect i))
                      (inlined-rhs (dxbc-wrap-lets (reverse env) rhs))
                      (rhs-fn (eval `(function (lambda ,params (declare (ignorable ,@params)) ,inlined-rhs))))
                      (vsig (mapcar (lambda (s) (ldb (byte 32 0) (apply rhs-fn s))) samples))
                      (leaf-map (mapcar (lambda (kv) (cons (car kv) (cadr kv))) env))
                      (sub-prove (lambda (vp flds)
                                   (declare (ignore flds))
                                   (let* ((spliced (dxbc-subst-plan vp leaf-map))
                                          (ce (dxbc-eval-plan spliced tiles))
                                          (pf (mapcar (lambda (p k) (cons p (if (eq k :bool) 1 32))) params okinds))
                                          (iasm (and assume (dxbc-wrap-lets (reverse env) assume))))
                                     (dxbc-prove-eq-sat inlined-rhs ce pf iasm)))))
                 (multiple-value-bind (vc vp)
                     (if (and el-used (null p-used-idx))
                         (let* ((eparams (mapcar #'second el-used))
                                (eokinds (mapcar #'fourth el-used))
                                (efix (loop for i below (length samples)
                                            collect (mapcar (lambda (el) (nth i (third el))) el-used))))
                           (dxbc-synth-derived rhs :u32 eparams eokinds nil tiles cost-fn sub-prove
                                               :fixed-samples efix :strict-types strict-types))
                         (let* ((sub-p (mapcar (lambda (i) (nth i params)) p-used-idx))
                                (sub-ok (mapcar (lambda (i) (nth i okinds)) p-used-idx))
                                (sub-s (loop for s in samples
                                             collect (mapcar (lambda (i) (nth i s)) p-used-idx))))
                           (dxbc-synth-derived rhs :u32 sub-p sub-ok nil tiles cost-fn sub-prove
                                               :extra-leaves el-used :fixed-samples sub-s :strict-types strict-types)))
                   (unless vp (return-from dxbc-synth-subform nil))
                   (let ((spliced-vp (dxbc-subst-plan vp leaf-map)))
                     (push (cons var (cons spliced-vp rhs)) env)
                     (push (list vc var vsig :u32) new-extra)))))
             (setq cur body-rem)))
         (let ((inner (or (dxbc-synth-subform-direct cur rkind params okinds assume samples new-extra tiles cost-fn env strict-types)
                          (dxbc-synth-subform cur rkind params okinds assume samples new-extra tiles cost-fn env strict-types))))
           (and inner (dxbc-subst-plan inner (mapcar (lambda (kv) (cons (car kv) (cadr kv))) env))))))
      ((and (consp form) (eq (car form) 'if) (= (length form) 4))
       (let* ((cond-form (second form))
              (t-assume (if assume `(and ,assume ,cond-form) cond-form))
              (f-assume (if assume `(and ,assume (not ,cond-form)) `(not ,cond-form)))
              (c-plan (dxbc-synth-subform cond-form :bool params okinds assume samples extra-leaves tiles cost-fn outer-env strict-types))
              (t-plan (and c-plan (dxbc-synth-subform (third form) rkind params okinds t-assume samples extra-leaves tiles cost-fn outer-env strict-types)))
              (f-plan (and t-plan (dxbc-synth-subform (fourth form) rkind params okinds f-assume samples extra-leaves tiles cost-fn outer-env strict-types))))
         (when (and c-plan t-plan f-plan)
           (let ((safe-f (if (and (consp f-plan) (member (second f-plan) '("OpUDiv" "OpUMod") :test #'equal))
                             (list :op (second f-plan) (third f-plan) (fourth f-plan)
                                   (fifth f-plan)
                                   `(:op "OpSelect" :u32 (:bool :u32 :u32) ,c-plan (:leaf 1) ,(sixth f-plan)))
                             f-plan)))
             `(:op "OpSelect" ,rkind (:bool ,rkind ,rkind) ,c-plan ,t-plan ,safe-f)))))
      (t (dxbc-synth-subform-direct form rkind params okinds assume samples extra-leaves tiles cost-fn outer-env strict-types))))

  (defun dxbc-synth-structured (lam rkind okinds tiles cost-fn prove-fn &key float-p strict-types)
    "Synthesize a multi-step plan for semantic lambda LAM using flat CEGIS or structural decomposition."
    (let* ((params (second lam))
           (raw-body (car (last (cddr lam))))
           (full-lam (canon (let-inline lam)))
           (full-body (car (last (cddr full-lam)))))
      (multiple-value-bind (def-body assume) (dxbc-strip-undef full-body)
        (unless (and (not float-p) (or (>= (length params) 3) (and (consp def-body) (eq (car def-body) 'if))))
          (multiple-value-bind (c p)
              (dxbc-synth-derived def-body rkind params okinds assume tiles cost-fn
                                  (when prove-fn
                                    (lambda (plan fields) (funcall prove-fn plan def-body fields assume)))
                                  :float-p float-p :strict-types strict-types)
            (when p (return-from dxbc-synth-structured (values c p)))))
        (let* ((samples (if float-p
                            (dxbc-float-samples params okinds)
                            (dxbc-int-samples params okinds assume)))
               (plan (dxbc-synth-subform raw-body rkind params okinds assume samples nil tiles cost-fn nil strict-types))
               (fields (mapcar (lambda (p k) (cons p (if (eq k :bool) 1 32))) params okinds)))
          (when plan
            (let ((pr (if prove-fn (funcall prove-fn plan def-body fields assume) '(:proved))))
              (when (eq (car pr) :proved)
                (labels ((pcost (pl)
                           (if (eq (car pl) :leaf)
                               0
                               (+ (funcall cost-fn (second pl) (third pl))
                                  (reduce #'+ (mapcar #'pcost (cddddr pl)))))))
                  (return-from dxbc-synth-structured (values (pcost plan) plan))))))
          (when (and (not float-p) (or (>= (length params) 3) (and (consp def-body) (eq (car def-body) 'if))))
            (multiple-value-bind (c p)
                (dxbc-synth-derived def-body rkind params okinds assume tiles cost-fn
                                    (when prove-fn
                                      (lambda (pl flds) (funcall prove-fn pl def-body flds assume)))
                                    :float-p float-p :strict-types strict-types)
              (when p (return-from dxbc-synth-structured (values c p)))))))
      (values nil nil))))
