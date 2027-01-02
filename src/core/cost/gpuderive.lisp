;;;; gpuderive.lisp - DEFINSN-derived GPU host cost classification and pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derives a GPU instruction's functional-unit cost class and issue cost
;;;; directly from its declarative semantics (DEFINSN / shader semantics body)
;;;; plus a small per-ISA microarch profile (DEFGPUCOSTPROFILE), instead of
;;;; repeating hand-typed opcode-to-class tables in every GPU ISA.
;;;;
;;;; Architecture-neutral: inspects only core's normalized vocabulary
;;;; (bits.lisp, float.lisp, shade.lisp, mem.lisp, flow.lisp, atomic.lisp) and
;;;; whatever ISA-local helper operator tags a profile supplies via :op-tags.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*gpu-cost-profiles* defgpucostprofile find-gpu-cost-profile
            gpu-sem-classify-form gpu-definsn-class gpu-resolve-class
            gpu-derive-op-cost gpu-expand-kind-costs))

  (defvar *gpu-cost-profiles* nil
    "Registered GPU cost derivation profiles: (isa-keyword . plist) ...")

  (defun register-gpu-cost-profile (isa plist)
    "Register or replace the GPU cost derivation profile for ISA."
    (setq *gpu-cost-profiles*
          (cons (cons isa plist) (remove isa *gpu-cost-profiles* :key #'car)))
    isa)

  (defun find-gpu-cost-profile (isa)
    "Return the plist for GPU cost profile ISA, or NIL."
    (if (consp isa) isa (cdr (assoc isa *gpu-cost-profiles*))))

  (defun gpu-const-expr-p (x)
    "True when X is a compile-time constant expression (number, fconst, or pure arithmetic on constants/width vars)."
    (cond
      ((or (numberp x) (keywordp x) (null x) (eq x t)) t)
      ((symbolp x)
       (member (symbol-name x) '("W" "RW" "N") :test #'string=))
      ((not (consp x)) t)
      ((eq (car x) 'quote) t)
      ((not (symbolp (car x))) nil)
      (t
       (let ((nm (symbol-name (car x))))
         (cond
           ((member nm '("FCONST" "FFMT" "ONES" "GFX-CODE") :test #'string=) t)
           ((member nm '("+" "-" "*" "1+" "1-" "ASH" "FCVT" "WRAP" "SEXT" "ZEXT" "LDB" "BYTE") :test #'string=)
            (every #'gpu-const-expr-p (cdr x)))
           (t nil))))))

  (defun gpu-undef-form-p (x)
    "True when X is an undefined-value / undefined-behavior guard branch."
    (and (consp x) (symbolp (car x))
         (member (symbol-name (car x)) '("UNDEFINED" "UNDEFINED-BEHAVIOR" "NO-CORE-BODY" "UNSOURCED")
                 :test #'string=)))

  (defun gpu-op-tag (op-name profile)
    "Map uppercase operator name OP-NAME to a canonical semantic tag via PROFILE :op-tags or core vocabulary."
    (let* ((tags (and profile (getf profile :op-tags)))
           (hit (and tags (assoc op-name tags :key (lambda (k) (string-upcase (string k))) :test #'string=))))
      (when hit (return-from gpu-op-tag (cdr hit))))
    (cond
      ((member op-name '("SHADE-TEX-FETCH") :test #'string=) :tex-fetch)
      ((member op-name '("SHADE-SAMPLE" "SHADE-TEX-SAMPLE" "SHADE-TEX-SAMPLE4"
                         "SHADE-TEX-GATHER" "SHADE-TEX-QUERY" "SHADE-TEX-LOD" "SHADE-TEX-GRAD")
               :test #'string=)
       :tex-sample)
      ((string= op-name "SHADE-DERIVATIVE") :sg-deriv)
      ((member op-name '("SHADE-WARP-SHFL" "SHADE-QUAD-SWAP" "SHADE-QUAD-BCAST") :test #'string=)
       :sg-shuffle)
      ((string= op-name "HOST-BARRIER") :barrier)
      ((member op-name '("CAS-MEM" "CAS-MEM128" "MEM-CAS" "WMEM-CAS" "WMEM-CAS128" "RMW-MEM") :test #'string=)
       :atomic)
      ((member op-name '("MEM" "MEM-READ" "WMEM-READ" "SMEM-READ") :test #'string=) :mem-read)
      ((member op-name '("SET-MEM" "MEM-WRITE" "WMEM-WRITE" "SMEM-WRITE") :test #'string=) :mem-write)
      ((member op-name '("BRANCH-TO" "SH-NEXT" "SH-DONE") :test #'string=) :branch)
      ((string= op-name "FPOW") :fpow)
      ((member op-name '("FEXP2" "FEXP" "FLOG2" "FSIN" "FCOS") :test #'string=) :ftrans)
      ((string= op-name "FSQRT") :fsqrt)
      ((string= op-name "FDIV") :fdiv)
      ((member op-name '("FFMA" "FFMA-SCALE") :test #'string=) :fma)
      ((string= op-name "FMUL") :fmul)
      ((member op-name '("FADD" "FSUB" "FNEG" "FABS") :test #'string=) :fadd)
      ((member op-name '("FROUND-INT" "FCVT" "FCVT-TO-INT" "INT-TO-F") :test #'string=) :conv)
      ((member op-name '("FMINNUM" "FMAXNUM" "FMIN" "FMAX" "FMIN2" "FMAX2" "FCLAMP") :test #'string=)
       :fminmax)
      ((member op-name '("FEQ" "FLT" "FLE" "FUNORD" "FNAN-P" "FINF-P") :test #'string=) :fcmp)
      ((string= op-name "FLOOR") :idiv)
      ((string= op-name "TRUNCATE") :sdiv)
      ((string= op-name "MOD") :irem)
      ((string= op-name "REM") :srem)
      ((string= op-name "MULH") :mulhi)
      ((string= op-name "*") :imul)
      ((string= op-name "BITREV") :brev)
      ((string= op-name "DPB") :bfi)
      ((string= op-name "BIT-FIELD") :bfe)
      ((member op-name '("POPCNT" "CLZ" "CTZ" "CLS") :test #'string=) :bitcnt)
      ((string= op-name "ASH") :shift)
      ((member op-name '("LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "LOGANDC1" "LOGANDC2" "LOGEQV" "LOGNAND" "LOGNOR")
               :test #'string=)
       :logic)
      ((member op-name '("+" "-" "1+" "1-" "ABS" "SIGNUM" "CARRY-OUT" "BORROW-OUT"
                         "ADD-OVERFLOW" "SUB-OVERFLOW" "ABSDIFF" "AVGR")
               :test #'string=)
       :iadd)
      ((string= op-name "B2I") :icmp)
      (t nil)))

  (defun gpu-form-order-cmp-p (test)
    "True when TEST is an ordering comparison (<, >, flt, fle) used to select between values (min/max/clamp)."
    (and (consp test) (symbolp (car test))
         (let ((nm (symbol-name (car test))))
           (or (member nm '("<" ">" "<=" ">=" "FLT" "FLE") :test #'string=)
               (and (string= nm "=")
                    (consp (second test)) (symbolp (car (second test)))
                    (member (symbol-name (car (second test))) '("FLT" "FLE") :test #'string=))))))

  (defun gpu-form-eq1-test-p (test)
    "True when TEST is (= <pred-expr> 1) or (= 1 <pred-expr>) selecting on a boolean predicate (not an order cmp)."
    (and (consp test) (symbolp (car test)) (string= (symbol-name (car test)) "=")
         (= (length test) 3)
         (not (gpu-form-order-cmp-p test))
         (or (and (eql (third test) 1) (not (gpu-const-expr-p (second test))))
             (and (eql (second test) 1) (not (gpu-const-expr-p (third test)))))))

  (defun gpu-sem-classify-form (form &key profile width-vars)
    "Classify semantic Lisp FORM into (values canonical-class factor) using PROFILE (name or plist).
     WIDTH-VARS, when supplied (e.g. (w rw) from a componentwise clause), identifies width-changing casts.
     Walks core vocabulary and PROFILE's :op-tags; ignores :guard clauses inside FOP and constant conversions."
    (let* ((prof (find-gpu-cost-profile profile))
           (seen (make-hash-table :test 'eq))
           (fmul-count 0)
           (fminmax-count 0)
           (minmax-count 0)
           (has-sext nil)
           (has-select nil)
           (fop-bool nil)
           (bare-sym (and (symbolp form) (not (null form)) (not (eq form t)) (not (keywordp form)))))
      (labels ((note (tag) (setf (gethash tag seen) t))
               (walk (x)
                 (when (and (consp x) (not (eq (car x) 'quote)))
                   (cond
                     ((consp (car x))
                      (walk (car x))
                      (dolist (a (cdr x)) (walk a)))
                     ((not (symbolp (car x)))
                      (dolist (a (cdr x)) (walk a)))
                     (t
                      (let* ((op (car x))
                             (nm (symbol-name op)))
                        (cond
                          ;; Skip declarations, non-finite wrappers, and undefined stubs
                          ((member nm '("DECLARE" "FNONFINITE" "UNDEFINED" "UNDEFINED-BEHAVIOR"
                                        "NO-CORE-BODY" "UNSOURCED") :test #'string=)
                           nil)
                          ;; FOP template: (fop w (vars) expr :result ... :guard ...) -> walk expr only!
                          ((string= nm "FOP")
                           (let ((expr (fourth x))
                                 (opts (cddddr x)))
                             (when (eq (getf opts :result) :bool)
                               (setq fop-bool t))
                             (walk expr)))
                          ;; LET / LET*: walk init values and body
                          ((member nm '("LET" "LET*") :test #'string=)
                           (dolist (b (second x))
                             (when (consp b)
                               (dolist (init (cdr b)) (walk init))))
                           (dolist (f (cddr x)) (walk f)))
                          ;; LAMBDA / VMAP / FMAP / VLANES: walk body and value args
                          ((string= nm "LAMBDA")
                           (dolist (f (cddr x)) (walk f)))
                          ((string= nm "FMAP")
                           (dolist (f (cddr x)) (walk f)))
                          ((member nm '("VLANES" "VLANES-LE" "VLANES-BE") :test #'string=)
                           (dolist (f (cdddr x)) (walk f)))
                          ;; SEXT records signedness for rem/mod distinction, then walks arg
                          ((string= nm "SEXT")
                           (setq has-sext t)
                           (dolist (a (cdr x)) (walk a)))
                          ;; IF: skip UB guard tests; detect min/max/clamp and select patterns
                          ((string= nm "IF")
                           (let ((test (second x)) (then (third x)) (else (fourth x)))
                             (cond
                               ((gpu-undef-form-p then) (walk else))
                               ((gpu-undef-form-p else) (walk then))
                               (t
                                (when (gpu-form-order-cmp-p test)
                                  (incf minmax-count))
                                (when (and (gpu-form-eq1-test-p test)
                                           (not (gpu-const-expr-p then))
                                           (not (gpu-const-expr-p else)))
                                  (setq has-select t))
                                (walk test)
                                (walk then)
                                (walk else)))))
                          ;; COND: count ordering clauses (clamps/saturate) and walk clauses
                          ((string= nm "COND")
                           (dolist (c (cdr x))
                             (when (consp c)
                               (when (gpu-form-order-cmp-p (car c))
                                 (incf minmax-count))
                               (dolist (f c) (walk f)))))
                          ;; FCVT of a compile-time constant (fconst) is a constant literal, not a runtime conv
                          ((string= nm "FCVT")
                           (unless (gpu-const-expr-p (fifth x))
                             (note :conv)
                             (dolist (a (cdr x)) (walk a))))
                          ;; ASH by a constant shift on a constant base (e.g. (ash 1 (1- w))) is static
                          ((string= nm "ASH")
                           (unless (and (gpu-const-expr-p (second x)) (gpu-const-expr-p (third x)))
                             (note :shift))
                           (walk (second x))
                           (let ((sh (third x)))
                             (unless (and (consp sh) (symbolp (car sh)) (string= (symbol-name (car sh)) "-")
                                          (= (length sh) 2))
                               (walk sh))))
                          ;; General operator classification
                          (t
                           (let ((tag (gpu-op-tag nm prof)))
                             (when tag
                               (case tag
                                 (:fmul
                                   (incf fmul-count)
                                   (note :fmul))
                                 (:fminmax
                                   (incf fminmax-count)
                                   (note :fminmax))
                                 (:iadd
                                   (unless (every #'gpu-const-expr-p (cdr x))
                                     (note :iadd)))
                                 (t (note tag))))
                             (dolist (a (cdr x)) (walk a)))))))))))
        (walk form))
      (flet ((has (k) (gethash k seen)))
        (let ((multi-fmul (or (and prof (getf prof :multi-fmul-factor)) 1)))
          (cond
            ((or (has :atomic) (and (has :mem-read) (has :mem-write))) (values :atomic-global 1))
            ((has :barrier) (values :barrier 1))
            ((has :tex-fetch) (values :tex-fetch 1))
            ((has :tex-sample) (values :tex-sample 1))
            ((has :sg-deriv) (values :sg-deriv 1))
            ((has :sg-shuffle) (values :sg-shuffle 1))
            ((has :sg-ballot) (values :sg-ballot 1))
            ((has :sg-vote) (values :sg-vote 1))
            ((has :mem-read) (values :load 1))
            ((has :mem-write) (values :store 1))
            ((has :branch) (values :branch 1))
            ((has :discard) (values :discard 1))
            ((has :fpow) (values :fpow 1))
            ((or (has :ftrans) (and (has :fdiv) (has :fsqrt))) (values :ftrans 1))
            ((has :fsqrt) (values :fsqrt 1))
            ((has :fdiv) (values :fdiv 1))
            ((has :fma) (values :fma 1))
            ((has :conv) (values :conv 1))
            ((has :fmul) (values :fmul (if (>= fmul-count 2) multi-fmul 1)))
            ((has :fminmax) (values :minmax (if (>= fminmax-count 2) 2 1)))
            ((has :fadd) (values :fadd 1))
            ((and (> minmax-count 0) (not fop-bool) (not (has :icmp)))
             (values :minmax (if (>= minmax-count 2) 2 1)))
            ((or (has :fcmp) (has :icmp) fop-bool) (values :cmp 1))
            ((has :sdiv) (values :sdiv 1))
            ((has :idiv) (values :idiv 1))
            ((has :srem) (values :srem 1))
            ((has :irem) (values (if has-sext :srem :irem) 1))
            ((or (has :mulhi) (and (has :imul) (has :bfe))) (values :mulhi 1))
            ((has :imul) (values :imul 1))
            ((has :brev) (values :brev 1))
            ((has :bfi) (values :bfi 1))
            ((has :bfe) (values :bfe 1))
            ((has :bitcnt) (values :bitcnt 1))
            ((has :shift) (values :shift 1))
            (has-select (values :select 1))
            ((has :logic) (values :logic 1))
            ((has :iadd) (values :iadd 1))
            ((has :sysval) (values :sysval 1))
            ((and (>= (length width-vars) 2)) (values :conv 1))
            (bare-sym (values :identity 1))
            (t (values nil 1)))))))

  (defun gpu-definsn-class (insn &key profile)
    "Derive (values canonical-class factor) directly from an INSN-INFO's DEFINSN body under PROFILE."
    (let ((body (if (insn-info-p insn) (insn-body insn) insn)))
      (gpu-sem-classify-form (if (and (consp body) (consp (car body))) (cons 'progn body) body)
                             :profile profile)))

  (defun gpu-resolve-class (canonical-class factor comp width model profile)
    "Map CANONICAL-CLASS (and FACTOR) through PROFILE's class-map, wide/half overrides, and model fallbacks.
     -> (values resolved-class factor)"
    (let* ((prof (find-gpu-cost-profile profile))
           (m (and model (find-cost-model model nil)))
           (cmap (and prof (getf prof :class-map)))
           (mapped (if (and canonical-class cmap)
                       (let ((hit (assoc canonical-class cmap)))
                         (if hit (cdr hit) canonical-class))
                       canonical-class))
           (cls mapped)
           (fac (or factor 1)))
      (when (eq cls :free)
        (return-from gpu-resolve-class (values :free 0)))
      ;; Half-precision float override (e.g. f16 -> :hadd / :hmul / :hfma when model lists it)
      (when (and cls m (eq comp :float) (= (or width 32) 16))
        (let ((half (cdr (assoc cls (getf prof :half-classes)))))
          (when (and half (cost-class-entry m half))
            (setq cls half))))
      ;; Wide integer override (e.g. i64 -> :iadd64 / :imul64 / :shift64 when model lists it)
      (when (and cls m (eq comp :int) (> (or width 32) 32))
        (let ((wide (cdr (assoc cls (getf prof :wide-classes)))))
          (when (and wide (cost-class-entry m wide))
            (setq cls wide))))
      ;; Model fallback chain (e.g. :fma -> :fmul, :brev -> :bitcnt, :bfi/:bfe -> :shift, :mulhi -> :imul)
      (when cls
        (let ((fb (cdr (assoc cls (getf prof :fallbacks)))))
          (when (and fb (or (null m) (null (cost-class-entry m cls))))
            (setq cls fb))))
      (values cls fac)))

  (defparameter *gpu-const-div-classes*
    '((:idiv . :idivk) (:sdiv . :sdivk) (:irem . :iremk) (:srem . :sremk))
    "Constant-divisor class remapping for integer division/remainder classes.")

  (defun gpu-derive-op-cost (class factor comp width lanes model
                             &key const (how :ucas) (unpriced-class :idiv)
                                  (f64-classes '(:fadd :fmul :fdiv :fsqrt :ftrans :fpow))
                                  (scale-lanes-p t))
    "Price GPU operation of CLASS and FACTOR for (COMP WIDTH LANES) under MODEL.
     -> (values cost-entry resolved-class how)"
    (when (eq class :free)
      (return-from gpu-derive-op-cost
        (values (make-cost-entry :lat 0 :rtp 0 :src :free) nil :free)))
    (let ((cls class) (fac (or factor 1)) (src-how how))
      (when (and cls const)
        (let ((k (cdr (assoc cls *gpu-const-div-classes*))))
          (when k (setq cls k))))
      (unless cls
        (setq cls unpriced-class src-how :unpriced fac 1))
      (let* ((m (and model (find-cost-model model)))
             (e (and m (cost-class-entry m cls))))
        (if (null e)
            (values nil cls src-how)
            (let* ((f64-e (and (eq comp :float) (= (or width 32) 64)
                               (member cls f64-classes)
                               (cost-class-entry m :f64)))
                   (f64 (if f64-e (cost-rtp f64-e) 1))
                   (lane-scale (if scale-lanes-p (or lanes 1) 1))
                   (scale (* fac lane-scale f64)))
              (values (if (= scale 1)
                          e
                          (make-cost-entry :lat (cost-lat e) :rtp (* scale (cost-rtp e))
                                           :uops (cost-uops e) :ports (cost-ports e)
                                           :src (cost-src e)))
                      cls src-how))))))

  (defun gpu-expand-kind-costs (unit-fn specs)
    "Expand declarative kind-cost SPECS into an alist ((kind . units) ...) using UNIT-FN on each instruction symbol.
     Each spec is either:
       (op (kind ...) (mult kind ...) ...)  — prices each KIND as (mult * (unit-fn op))
       (:sum kind (op-or-count-op ...))     — prices KIND as the sum of (unit-fn op) or (* count (unit-fn op))."
    (let ((cache (make-hash-table :test 'eq))
          (out nil))
      (flet ((u (op)
               (or (gethash op cache)
                   (setf (gethash op cache) (funcall unit-fn op)))))
        (dolist (spec specs (nreverse out))
          (if (eq (car spec) :sum)
              (let ((kind (second spec))
                    (total 0))
                (dolist (term (third spec))
                  (incf total (if (consp term) (* (first term) (u (second term))) (u term))))
                (push (cons kind total) out))
              (let ((base (u (first spec))))
                (dolist (grp (cdr spec))
                  (let* ((mult (if (integerp (car grp)) (car grp) 1))
                         (kinds (if (integerp (car grp)) (cdr grp) grp))
                         (cost (* mult base)))
                    (dolist (k kinds)
                      (push (cons k cost) out)))))))))))

(defmacro defgpucostprofile (isa &rest plist)
  "Declare a GPU host cost derivation profile for ISA (a keyword) with :class-map, :fallbacks,
   :wide-classes, :half-classes, :op-tags, and :multi-fmul-factor."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-gpu-cost-profile ,isa ',plist)))
