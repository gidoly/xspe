;;;; derive.lisp - automatic DEFINSN-derived CPU host cost classification and microarchitecture profile expansion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derives a CPU instruction's cost class directly from its declared DEFINSN metadata
;;;; ((:atomic ...), (:order ...)) and semantics body (ALU/shift/bit, integer mul/div,
;;;; FP/FMA/div/sqrt/cmp/cvt/round, SIMD vector width and lane permutes, load/store/atomic,
;;;; branch/syscall/fence), without hand-typed opcode-by-opcode cost tables.
;;;;
;;;; Also provides DERIVE-CPU-COST-ROWS to expand a compact microarchitecture profile
;;;; (a core's measured/primary pipe rows) into a complete cost-model row table via
;;;; declarative sibling-class inheritance, keeping explicit overrides verbatim.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (export '(derive-sem-facts
            derive-body-cost-class
            derive-insn-cost-class
            derive-body-cost
            derive-insn-cost
            derive-insn-cost-units
            derive-cpu-cost-rows
            *cpu-cost-class-defaults*))

  (defparameter *derive-vec-ops*
    '("VMAP" "VMAP-SAT" "VLANES" "VLANES-LE" "VLANES-BE" "VSPLAT")
    "Core vector construction operators indicating SIMD execution.")

  (defparameter *derive-vlanes-ops*
    '("VLANES" "VLANES-LE" "VLANES-BE")
    "Core per-lane vector constructors whose body distinguishes pure lane permutes from lane ALU.")

  (defparameter *derive-splat-ops*
    '("VSPLAT" "SET-LANE-LE" "SET-LANE-BE")
    "Core lane broadcast/insertion primitives.")

  (defparameter *derive-atomic-ops*
    '("MEM-CAS" "WMEM-CAS" "RMW-MEM")
    "Core atomic read-modify-write body primitives.")

  (defparameter *derive-fence-ops*
    '("ORDER-ACCESSES" "HOST-BARRIER" "MEM-FENCE")
    "Core memory-ordering barrier primitives.")

  (defparameter *derive-syscall-ops*
    '("SYSCALL" "HOST-SYSCALL")
    "Core system-call body primitives (in addition to (RAISE :SYSCALL) and caller-supplied :SYSCALL-OPS).")

  (defparameter *derive-syscall-exc-keys*
    '(:syscall)
    "Core exception keywords passed to RAISE that denote a system call (extended via :SYSCALL-EXC-KEYS).")

  (defparameter *cpu-cost-class-defaults*
    '((:alu      :select :setcc :carry)
      (:shift    :bitmanip :bitcnt)
      (:mul      :mulh)
      (:load     :vload)
      (:store    :vstore)
      (:fadd     :fcmp :fcvt :fround :fminmax :frcp)
      (:fdiv32   :fsqrt32)
      (:fdiv64   :fsqrt64)
      (:cvt-i2f  :cvt-f2i)
      (:mov-f2i  :mov-i2f)
      (:valu     :vcmp :vblend :vselect)
      (:vmul     :vmul32)
      (:vshuf    :vperm :vextract :vinsert :vbitcnt))
    "Default sibling cost-class inheritance from a CPU core's primary pipe measurements.
     Each entry is (source-class target-class...); explicit rows in BASE-ROWS always win.")

  (defun derive-sym-in-p (sym names)
    (and (symbolp sym) (member (symbol-name sym) names :test #'string=)))

  (defun derive-eval-const (expr env)
    "Evaluate a trivial compile-time constant expression EXPR in constant-binding ENV -> (values val ok)."
    (cond ((integerp expr) (values expr t))
          ((symbolp expr)
           (let ((b (assoc expr env)))
             (if b (values (cdr b) t) (values nil nil))))
          ((and (consp expr) (symbolp (car expr)))
           (let ((n (symbol-name (car expr))))
             (cond ((and (string= n "=") (= (length expr) 3))
                    (multiple-value-bind (a ok1) (derive-eval-const (second expr) env)
                      (multiple-value-bind (b ok2) (derive-eval-const (third expr) env)
                        (if (and ok1 ok2) (values (= a b) t) (values nil nil)))))
                   ((and (string= n "/=") (= (length expr) 3))
                    (multiple-value-bind (a ok1) (derive-eval-const (second expr) env)
                      (multiple-value-bind (b ok2) (derive-eval-const (third expr) env)
                        (if (and ok1 ok2) (values (/= a b) t) (values nil nil)))))
                   (t (values nil nil)))))
          (t (values nil nil))))

  (defun derive-expr-width (expr wenv)
    "Infer a bounded integer bit width (<= 32) for EXPR from WRAP/SEXT or WENV, else nil."
    (cond ((symbolp expr) (cdr (assoc expr wenv)))
          ((and (consp expr) (symbolp (car expr))
                (member (symbol-name (car expr)) '("WRAP" "SEXT" "ZEXT") :test #'string=)
                (integerp (second expr)))
           (second expr))
          (t nil)))

  (defun derive-perm-test-lane-count (expr env)
    "Count lane-value references in a branch test EXPR under ENV ((var . :lane|:const|:alu) ...).
     Returns (values count ok), where OK is NIL if EXPR references any :ALU variable."
    (cond
      ((null expr) (values 0 t))
      ((symbolp expr)
       (let ((tag (cdr (assoc expr env))))
         (case tag
           (:alu (values 0 nil))
           (:lane (values 1 t))
           (t (values 0 t)))))
      ((atom expr) (values 0 t))
      ((eq (car expr) 'quote) (values 0 t))
      ((cost-sem-expand-p (car expr))
       (derive-perm-test-lane-count (macroexpand-1 expr) env))
      ((and (symbolp (car expr)) (not (cost-sem-op-kind (car expr)))
            (get (car expr) :expansion) (consp (cdr expr)))
       (derive-perm-test-lane-count (macroexpand-1 (cons (get (car expr) :expansion) (cddr expr))) env))
      ((and (symbolp (car expr))
            (member (symbol-name (car expr)) '("LANE-LE" "LANE-BE") :test #'string=))
       (values 1 t))
      (t
       (let ((total 0) (ok t))
         (dolist (a (cdr expr) (values total ok))
           (multiple-value-bind (n aok) (derive-perm-test-lane-count a env)
             (unless aok (setq ok nil))
             (incf total n)))))))

  (defun derive-lane-expr-perm-p (expr &optional env)
    "Return (values perm-p has-lane-p has-lookup-p) for a VLANES lane body EXPR.
     ENV maps bound symbols to :LANE (from LANE-LE/LANE-BE), :CONST (constant/index/bare binding),
     or :ALU (computed lane data).
     Pure lane selection/rearrangement (LANE-LE/LANE-BE, passthrough WRAP/SEXT/ZEXT/BIT-FIELD,
     IF/COND/CASE selecting lane values by index/constant tests or single control-lane lookups)
     yields PERM-P = T; lane-value comparisons such as (if (> x y) x y), ReLU clamps (if (> x 0) x 0),
     or masked compares (let ((m #xFFFFFFFF)) (if (= a b) m 0)) yield NIL."
    (cond
      ((null expr) (values t nil nil))
      ((symbolp expr)
       (let ((tag (cdr (assoc expr env))))
         (case tag
           (:alu (values nil nil nil))
           (:lane (values t t nil))
           (t (values t nil nil)))))
      ((atom expr) (values t nil nil))
      ((eq (car expr) 'quote) (values t nil nil))
      ((cost-sem-expand-p (car expr))
       (derive-lane-expr-perm-p (macroexpand-1 expr) env))
      ((and (symbolp (car expr)) (not (cost-sem-op-kind (car expr)))
            (get (car expr) :expansion) (consp (cdr expr)))
       (derive-lane-expr-perm-p (macroexpand-1 (cons (get (car expr) :expansion) (cddr expr))) env))
      ((member (car expr) '(let let*))
       (let ((e env))
         (dolist (b (second expr))
           (let ((var (if (consp b) (first b) b))
                 (init (and (consp b) (second b))))
             (when (symbolp var)
               (if (consp b)
                   (multiple-value-bind (ok lane-p lookup-p)
                       (derive-lane-expr-perm-p init (if (eq (car expr) 'let*) e env))
                     (declare (ignore lookup-p))
                     (setq e (cons (cons var (cond ((not ok) :alu)
                                                   (lane-p :lane)
                                                   (t :const)))
                                   (remove var e :key #'car))))
                   (setq e (cons (cons var :const) (remove var e :key #'car)))))))
         (let ((last-form (car (last (cddr expr)))))
           (derive-lane-expr-perm-p last-form e))))
      ((eq (car expr) 'progn)
       (derive-lane-expr-perm-p (car (last (cdr expr))) env))
      ((eq (car expr) 'if)
       (multiple-value-bind (tn tok) (derive-perm-test-lane-count (second expr) env)
         (multiple-value-bind (ok1 l1 lk1) (derive-lane-expr-perm-p (third expr) env)
           (multiple-value-bind (ok2 l2 lk2)
               (if (fourth expr) (derive-lane-expr-perm-p (fourth expr) env) (values t nil nil))
             (let* ((has-lane (or l1 l2))
                    (has-lookup (or lk1 lk2))
                    (test-ok (and tok (or (= tn 0) (and (= tn 1) has-lookup)))))
               (values (and test-ok ok1 ok2 has-lane t) has-lane has-lookup))))))
      ((eq (car expr) 'cond)
       (let ((all-ok t) (any-lane nil) (any-lookup nil) (max-tn 0) (tests-ok t))
         (dolist (cl (cdr expr))
           (when (consp cl)
             (let ((test (first cl)))
               (unless (member test '(t otherwise))
                 (multiple-value-bind (tn tok) (derive-perm-test-lane-count test env)
                   (unless tok (setq tests-ok nil))
                   (when (> tn max-tn) (setq max-tn tn)))))
             (multiple-value-bind (ok lp lk) (derive-lane-expr-perm-p (car (last (cdr cl))) env)
               (unless ok (setq all-ok nil))
               (when lp (setq any-lane t))
               (when lk (setq any-lookup t)))))
         (let ((test-ok (and tests-ok (or (= max-tn 0) (and (= max-tn 1) any-lookup)))))
           (values (and test-ok all-ok any-lane t) any-lane any-lookup))))
      ((eq (car expr) 'case)
       (multiple-value-bind (tn tok) (derive-perm-test-lane-count (second expr) env)
         (let ((all-ok t) (any-lane nil) (any-lookup nil))
           (dolist (cl (cddr expr))
             (when (consp cl)
               (multiple-value-bind (ok lp lk) (derive-lane-expr-perm-p (car (last (cdr cl))) env)
                 (unless ok (setq all-ok nil))
                 (when lp (setq any-lane t))
                 (when lk (setq any-lookup t)))))
           (let ((test-ok (and tok (or (= tn 0) (and (= tn 1) any-lookup)))))
             (values (and test-ok all-ok any-lane t) any-lane any-lookup)))))
      ((and (symbolp (car expr))
            (member (symbol-name (car expr)) '("LANE-LE" "LANE-BE") :test #'string=))
       (values t t t))
      ((and (symbolp (car expr))
            (member (symbol-name (car expr)) '("WRAP" "SEXT" "ZEXT") :test #'string=))
       (derive-lane-expr-perm-p (third expr) env))
      ((and (symbolp (car expr))
            (member (symbol-name (car expr)) '("BIT-FIELD" "BIT-AT") :test #'string=))
       (derive-lane-expr-perm-p (second expr) env))
      (t (values nil nil nil))))

  (defun derive-vlanes-expr (form)
    "Extract the lane-value expression of (VLANES w (i) expr), (VLANES-BE w (i) expr [total]),
     or (VLANES-LE w n (i) expr)."
    (let ((name (and (consp form) (symbolp (car form)) (symbol-name (car form)))))
      (cond ((string= name "VLANES-LE") (fifth form))
            ((member name '("VLANES" "VLANES-BE") :test #'string=) (fourth form))
            (t nil))))

  (defun derive-default-vector-files (isa model)
    "Vector register file names from MODEL's DEFCOSTKINDS or ISA's DEFREGS (>= 128-bit files)."
    (let* ((m (and model (find-cost-model model nil)))
           (map (and m (cdr (assoc (costm-isa m) *cost-kinds*))))
           (vf (and map (getf map :vector-files))))
      (or vf
          (when isa
            (let ((out nil))
              (dolist (rf (find-regs isa nil) (nreverse out))
                (when (and (integerp (rf-width rf)) (>= (rf-width rf) 128))
                  (push (rf-name rf) out))))))))

  (defun derive-sem-facts (body &key (width 64) isa insn vector-files syscall-ops syscall-exc-keys)
    "Inspect BODY (and optional INSN metadata) to derive semantic cost facts as a plist:
       :kinds        refined operation kinds (built on COST-SEM-KINDS)
       :written      register files written by BODY
       :vector-p     true when BODY operates on SIMD/vector registers or >= 128-bit memory
       :vector-width :x (<=128b), :y (256b), or :z (512b)
       :perm-p       true when BODY uses lane indexing/rearrangement (permutes, merges, splats)
       :atomic-p     true when INSN declares an RMW/LL/SC :atomic spec or BODY uses atomic RMW ops
       :syscall-p    true when BODY raises a syscall exception or invokes a syscall primitive
       :fence-p      true when BODY is a pure memory-ordering barrier"
    (when (insn-info-p body)
      (setq insn body isa (or isa (insn-isa insn)) body (insn-body insn)))
    (let* ((core::*isa-context* (or isa core::*isa-context*))
           (vfiles (or vector-files (derive-default-vector-files isa nil)))
           (rt-syms (cost-sem-insn-values isa insn))
           (atom-spec (and insn (insn-atomic insn)))
           (atomic-p (and atom-spec
                          (not (member (getf atom-spec :op) '(:load :store)))
                          t))
           (vec-p nil)
           (read-vec-p nil)
           (vec-bits 0)
           (vlanes-perm-p nil)
           (vlanes-alu-p nil)
           (syscall-p nil)
           (fence-p nil)
           (fcvt-f32-p nil)
           (div32-p nil)
           (div64-p nil)
           (has-fdiv-p nil)
           (has-fsqrt-p nil)
           (has-pow2-mul-p nil)
           (has-real-mul-p nil))
      (multiple-value-bind (base-kinds written) (cost-sem-kinds body width isa insn)
        (when (and vfiles (intersection written vfiles :test #'same-name-p))
          (setq vec-p t vec-bits (max vec-bits 128)))
        (labels ((vfile-p (sym)
                   (and (symbolp sym) vfiles (member sym vfiles :test #'same-name-p)))
                 (note-vec (bits)
                   (setq vec-p t)
                   (when (and (integerp bits) (> bits vec-bits)) (setq vec-bits bits)))
                 (walk (x cenv wenv senv)
                   (when (and (consp x) (not (eq (car x) 'quote)))
                     (cond
                       ((consp (car x))
                        (walk (car x) cenv wenv senv)
                        (do ((y (cdr x) (cdr y))) ((not (consp y)))
                          (walk (car y) cenv wenv senv)))
                       ((eq (car x) 'build-case)
                        (let ((c (model-clause (cdr x) (lambda (k) (member k (build-features))))))
                          (when c (dolist (f (cdr c)) (walk f cenv wenv senv)))))
                       ((and isa (eq (car x) 'feature-case))
                        (let* ((fs (model-features (isa-model isa)))
                               (c (model-clause (cdr x) (lambda (k) (or (eq fs :all) (member k fs))))))
                          (when c (dolist (f (cdr c)) (walk f cenv wenv senv)))))
                       ((and isa (eq (car x) 'model-case))
                        (let* ((m (isa-model isa))
                               (c (model-clause (cdr x) (lambda (k) (same-name-p k m)))))
                          (when c (dolist (f (cdr c)) (walk f cenv wenv senv)))))
                       ((member (car x) '(let let*))
                        (let ((ce cenv) (we wenv) (se senv))
                          (dolist (b (second x))
                            (let ((var (if (consp b) (first b) b))
                                  (init (and (consp b) (second b))))
                              (when (consp b)
                                (walk init
                                      (if (eq (car x) 'let*) ce cenv)
                                      (if (eq (car x) 'let*) we wenv)
                                      (if (eq (car x) 'let*) se senv)))
                              (when (symbolp var)
                                (let ((assigned (cost-sem-assigned-p var (cddr x))))
                                  (if (consp b)
                                      (multiple-value-bind (cv ok)
                                          (derive-eval-const init (if (eq (car x) 'let*) ce cenv))
                                        (if (and ok (integerp cv) (not assigned))
                                            (push (cons var cv) ce)
                                            (setq ce (remove var ce :key #'car))))
                                      (setq ce (remove var ce :key #'car)))
                                  (let ((bw (and (consp b) (not assigned)
                                                 (derive-expr-width init (if (eq (car x) 'let*) we wenv)))))
                                    (if bw
                                        (push (cons var bw) we)
                                        (setq we (remove var we :key #'car))))
                                  (when (eq (car x) 'let*)
                                    (setq se (cost-sem-let-env (list* 'let* (list b) (cddr x)) se rt-syms)))))))
                          (let ((body-se (if (eq (car x) 'let*) se (cost-sem-let-env x senv rt-syms))))
                            (dolist (f (cddr x)) (walk f ce we body-se)))))
                       ((eq (car x) 'if)
                        (multiple-value-bind (tv ok) (derive-eval-const (second x) cenv)
                          (if ok
                              (if tv
                                  (walk (third x) cenv wenv senv)
                                  (when (fourth x) (walk (fourth x) cenv wenv senv)))
                              (dolist (a (cdr x)) (walk a cenv wenv senv)))))
                       ((eq (car x) 'macrolet)
                        (dolist (d (second x))
                          (when (consp d) (dolist (f (cddr d)) (walk f cenv wenv senv))))
                        (dolist (f (cddr x)) (walk f cenv wenv senv)))
                       ((member (car x) '(dotimes dolist))
                        (when (consp (second x))
                          (dolist (e (cdr (second x))) (walk e cenv wenv senv)))
                        (let* ((v (and (consp (second x)) (first (second x))))
                               (se (if (symbolp v)
                                       (cons (if (cost-sem-static-p (second (second x)) senv rt-syms)
                                                 (cons v :static)
                                                 v)
                                             senv)
                                       senv)))
                          (dolist (f (cddr x)) (walk f cenv wenv se))))
                       ((eq (car x) 'lambda)
                        (dolist (f (cddr x))
                          (walk f cenv wenv (append (cost-sem-lambda-vars x) senv))))
                       ((cost-sem-expand-p (car x))
                        (walk (macroexpand-1 x) cenv wenv senv))
                       ((and (symbolp (car x)) (not (cost-sem-op-kind (car x)))
                             (get (car x) :expansion) (consp (cdr x)))
                        (walk (macroexpand-1 (cons (get (car x) :expansion) (cddr x))) cenv wenv senv))
                       (t
                        (let* ((op (car x))
                               (name (and (symbolp op) (symbol-name op))))
                          (when (derive-sym-in-p op *derive-atomic-ops*) (setq atomic-p t))
                          (when (derive-sym-in-p op *derive-fence-ops*) (setq fence-p t))
                          (when (or (derive-sym-in-p op *derive-syscall-ops*)
                                    (and syscall-ops (derive-sym-in-p op syscall-ops)))
                            (setq syscall-p t))
                          (when (and name (string= name "RAISE")
                                     (or (member (second x) *derive-syscall-exc-keys*)
                                         (and syscall-exc-keys (member (second x) syscall-exc-keys))))
                            (setq syscall-p t))
                          (when (derive-sym-in-p op *derive-vec-ops*) (note-vec 128))
                          (when (derive-sym-in-p op *derive-splat-ops*) (setq vlanes-perm-p t))
                          (when (derive-sym-in-p op *derive-vlanes-ops*)
                            (let ((lexpr (derive-vlanes-expr x)))
                              (when lexpr
                                (if (derive-lane-expr-perm-p lexpr)
                                    (setq vlanes-perm-p t)
                                    (setq vlanes-alu-p t)))))
                          (when (and name (member name '("MEM" "MEM-READ" "SET-MEM" "MEM-WRITE") :test #'string=)
                                     (integerp (second x)) (>= (second x) 128))
                            (note-vec (second x)))
                          (when (and name (string= name "REG") (vfile-p (second x)))
                            (setq read-vec-p t))
                          (when (and (eq op :rf) (vfile-p (second x)))
                            (setq read-vec-p t))
                          (when (and name (string= name "FCVT") (eq (second x) :f32) (eq (third x) :f64))
                            (setq fcvt-f32-p t))
                          (when (and name (string= name "FDIV")) (setq has-fdiv-p t))
                          (when (and name (string= name "FSQRT")) (setq has-fsqrt-p t))
                          (when (and name (string= name "*") (consp (cdr x))
                                     (not (every (lambda (a) (cost-sem-static-p a senv rt-syms)) (cdr x))))
                            (if (and (= (length (cdr x)) 2)
                                     (or (cost-sem-pow2-p (second x)) (cost-sem-pow2-p (third x))))
                                (setq has-pow2-mul-p t)
                                (setq has-real-mul-p t)))
                          (when (and name (member name '("TRUNCATE" "FLOOR" "CEILING" "ROUND" "REM" "MOD")
                                                  :test #'string=)
                                     (consp (cddr x))
                                     (not (cost-sem-pow2-p (third x)))
                                     (not (every (lambda (a) (cost-sem-static-p a senv rt-syms)) (cdr x))))
                            (let ((w1 (derive-expr-width (second x) wenv))
                                  (w2 (derive-expr-width (third x) wenv)))
                              (if (and w1 w2 (<= w1 32) (<= w2 32))
                                  (setq div32-p t)
                                  (setq div64-p t))))
                          (do ((y (cdr x) (cdr y))) ((not (consp y)))
                            (let ((a (car y)))
                              (if (and (consp a) (eq (car a) 'lambda) (listp (cdr y)))
                                  (dolist (f (cddr a))
                                    (walk f cenv wenv (cost-sem-lambda-env a (cdr y) senv rt-syms)))
                                  (walk a cenv wenv senv))))))))))
          (dolist (form body) (walk form nil nil nil)))
        ;; Refine FP single-precision round-to-odd (fdiv/fsqrt :f64 narrowed via fcvt :f32 :f64),
        ;; 32-bit bounded integer divides, and constant power-of-two multiplies (* 8 x -> :shift).
        (let ((kinds (copy-list base-kinds)))
          (when (and fcvt-f32-p has-fdiv-p (member :fdiv64 kinds) (not (member :fdiv32 kinds)))
            (setq kinds (cons :fdiv32 (remove :fdiv64 kinds))))
          (when (and fcvt-f32-p has-fsqrt-p (member :fsqrt64 kinds) (not (member :fsqrt32 kinds)))
            (setq kinds (cons :fsqrt32 (remove :fsqrt64 kinds))))
          (when (and div32-p (not div64-p) (member :div64 kinds) (not (member :div32 kinds)))
            (setq kinds (cons :div32 (remove :div64 kinds))))
          (when (and has-pow2-mul-p (not has-real-mul-p) (member :mul kinds))
            (setq kinds (adjoin :shift (remove :mul kinds))))
          (when (and read-vec-p (member :store kinds))
            (setq vec-p t vec-bits (max vec-bits 128)))
          (list :kinds kinds
                :written written
                :vector-p vec-p
                :vector-width (cond ((>= vec-bits 512) :z) ((>= vec-bits 256) :y) (t :x))
                :perm-p (and vec-p vlanes-perm-p (not vlanes-alu-p) t)
                :atomic-p atomic-p
                :syscall-p syscall-p
                :fence-p (and fence-p (null (remove :alu kinds)) t))))))

  (defun derive-pick-class (facts model &key ignore-kinds vector-files fp-files perm-class)
    "Select (values class width) in MODEL from semantic FACTS."
    (let* ((m (find-cost-model model))
           (map (cdr (assoc (costm-isa m) *cost-kinds*)))
           (map-vfiles (and map (getf map :vector-files)))
           (vec-active (and (getf facts :vector-p)
                            (or vector-files map-vfiles)))
           (w (getf facts :vector-width :x)))
      (flet ((entry-of (cls)
               (or (cost-class-entry m cls w) (cost-class-entry m cls :x))))
        (cond
          ((and (getf facts :atomic-p) (entry-of :atomic))
           (values :atomic w))
          ((and (getf facts :syscall-p) (entry-of :syscall))
           (values :syscall w))
          ((and (getf facts :fence-p) (entry-of :fence))
           (values :fence w))
          (t
           (let* ((kinds (getf facts :kinds))
                  (sig (remove-if (lambda (k) (or (eq k :alu) (member k ignore-kinds))) kinds))
                  (pcls (or perm-class :vperm)))
             (when (and (null sig) vec-active (getf facts :perm-p) (entry-of pcls))
               (return-from derive-pick-class (values pcls w)))
             (when (and (null sig) (not vec-active) fp-files
                        (intersection (getf facts :written) fp-files :test #'same-name-p))
               (let ((fp-cls (cond ((entry-of :fcvt) :fcvt)
                                   ((entry-of :fadd) :fadd))))
                 (when fp-cls
                   (return-from derive-pick-class (values fp-cls w)))))
             (let ((best nil) (best-cls nil))
               (dolist (k (or sig '(:alu)))
                 (let* ((row (and vec-active map (assoc k (getf map :rows))))
                        (c (if (and row (third row)) (second row) k))
                        (e (or (entry-of c) (entry-of k))))
                   (unless (entry-of c) (setq c k))
                   (when (and e (or (null best) (> (cost-units e) (cost-units best))))
                     (setq best e best-cls c))))
               (if best-cls
                   (values best-cls w)
                   (values :alu :x)))))))))

  (defun derive-body-cost-class (body &optional (model 'generic-cpu)
                                      &key isa insn ignore-kinds vector-files fp-files perm-class
                                           syscall-ops syscall-exc-keys)
    "Derive (values class width) for semantics BODY under MODEL."
    (let* ((m (find-cost-model model))
           (vfiles (or vector-files (getf (cdr (assoc (costm-isa m) *cost-kinds*)) :vector-files)))
           (facts (derive-sem-facts body :isa isa :insn insn :vector-files vfiles
                                    :syscall-ops syscall-ops :syscall-exc-keys syscall-exc-keys)))
      (derive-pick-class facts m :ignore-kinds ignore-kinds :vector-files vfiles
                         :fp-files fp-files :perm-class perm-class)))

  (defvar *derive-insn-cost-memo* nil
    "Cache for DERIVE-INSN-COST-CLASS: (cost-kinds cost-sem-kinds build-features fast-by-model slow-table).")

  (defun derive-insn-cost-memo-tables ()
    "Return (values fast-by-model slow-table), resetting when cost tables or build features change."
    (let ((m *derive-insn-cost-memo*)
          (bf (build-features)))
      (unless (and m (eq (first m) *cost-kinds*) (eq (second m) *cost-sem-kinds*) (equal (third m) bf))
        (setq m (setq *derive-insn-cost-memo*
                      (list *cost-kinds* *cost-sem-kinds* (copy-list bf)
                            (make-hash-table :test 'eq) (make-hash-table :test 'equal)))))
      (values (fourth m) (fifth m))))

  (defun derive-insn-cost-class (insn &optional (model 'generic-cpu)
                                      &key isa exceptions ignore-kinds vector-files fp-files
                                           perm-class empty-class syscall-ops syscall-exc-keys)
    "Derive (values class width) for instruction INSN (insn-info or symbol) under MODEL.
     EXCEPTIONS is an optional alist ((mnemonic . class) ...) for genuine microarchitectural
     exceptions where silicon differs from the instruction's semantic class.
     EMPTY-CLASS (default nil) is returned when INSN has no semantics body."
    (let ((i (if (and insn (symbolp insn)) (find-insn isa insn) insn)))
      (when i
        (let* ((eff-isa (or isa (insn-isa i)))
               (m (find-cost-model model))
               (mname (and eff-isa (isa-model eff-isa nil)))
               ;; the property list, not the name: DEFMODEL again replaces it
               (imodel (and mname (find-model mname nil)))
               (plain (and (eq eff-isa (insn-isa i))
                           (not (or exceptions ignore-kinds vector-files fp-files
                                    perm-class empty-class syscall-ops syscall-exc-keys)))))
          (multiple-value-bind (fast-by-model slow-tab) (derive-insn-cost-memo-tables)
            (when plain
              (let* ((itab (or (gethash m fast-by-model)
                               (setf (gethash m fast-by-model) (make-hash-table :test 'eq))))
                     (hit (gethash i itab)))
                (when (and hit (eq (car hit) imodel))
                  (return-from derive-insn-cost-class (values (cadr hit) (cddr hit))))))
            (let ((skey (unless plain
                          (list i m eff-isa imodel exceptions ignore-kinds vector-files fp-files
                                perm-class empty-class syscall-ops syscall-exc-keys))))
              (when skey
                (let ((hit (gethash skey slow-tab)))
                  (when hit
                    (return-from derive-insn-cost-class (values (car hit) (cdr hit))))))
              (let ((exc (and exceptions (assoc (insn-name i) exceptions :test #'same-name-p))))
                (multiple-value-bind (cls w)
                    (cond (exc (values (cdr exc) :x))
                          ((insn-body i)
                           (derive-body-cost-class (insn-body i) m
                                                   :isa eff-isa :insn i
                                                   :ignore-kinds ignore-kinds
                                                   :vector-files vector-files
                                                   :fp-files fp-files
                                                   :perm-class perm-class
                                                   :syscall-ops syscall-ops
                                                   :syscall-exc-keys syscall-exc-keys))
                          (empty-class (values empty-class :x))
                          (t (values nil nil)))
                  (if plain
                      (setf (gethash i (gethash m fast-by-model)) (list* imodel cls w))
                      (setf (gethash skey slow-tab) (cons cls w)))
                  (values cls w)))))))))

  (defun derive-body-cost (body &optional (model 'generic-cpu)
                                &key isa insn ignore-kinds vector-files fp-files perm-class
                                     syscall-ops syscall-exc-keys)
    "-> (values cost-entry class) for semantics BODY under MODEL."
    (multiple-value-bind (cls w)
        (derive-body-cost-class body model :isa isa :insn insn
                                :ignore-kinds ignore-kinds
                                :vector-files vector-files
                                :fp-files fp-files
                                :perm-class perm-class
                                :syscall-ops syscall-ops
                                :syscall-exc-keys syscall-exc-keys)
      (when cls
        (let ((m (find-cost-model model)))
          (values (or (cost-class-entry m cls w) (cost-class-entry m cls :x)) cls)))))

  (defun derive-insn-cost (insn &optional (model 'generic-cpu)
                                &key isa exceptions ignore-kinds vector-files fp-files
                                     perm-class empty-class syscall-ops syscall-exc-keys)
    "-> (values cost-entry class) for instruction INSN under MODEL."
    (multiple-value-bind (cls w)
        (derive-insn-cost-class insn model :isa isa :exceptions exceptions
                                :ignore-kinds ignore-kinds
                                :vector-files vector-files
                                :fp-files fp-files
                                :perm-class perm-class
                                :empty-class empty-class
                                :syscall-ops syscall-ops
                                :syscall-exc-keys syscall-exc-keys)
      (when cls
        (let ((m (find-cost-model model)))
          (values (or (cost-class-entry m cls w) (cost-class-entry m cls :x)) cls)))))

  (defun derive-insn-cost-units (insn &optional (model 'generic-cpu)
                                      &key isa exceptions ignore-kinds vector-files fp-files
                                           perm-class empty-class syscall-ops syscall-exc-keys)
    "Integer matcher price (COST-UNITS) for INSN under MODEL, derived from DEFINSN."
    (cost-units (derive-insn-cost insn model :isa isa :exceptions exceptions
                                  :ignore-kinds ignore-kinds
                                  :vector-files vector-files
                                  :fp-files fp-files
                                  :perm-class perm-class
                                  :empty-class empty-class
                                  :syscall-ops syscall-ops
                                  :syscall-exc-keys syscall-exc-keys)))

  (defun derive-cpu-cost-rows (base-rows &key (defaults *cpu-cost-class-defaults*)
                                              extra-aliases
                                              (derived-src :scaled))
    "Expand compact microarchitecture pipe profile BASE-ROWS into a complete cost-model row list
     by inheriting sibling classes via EXTRA-ALIASES and DEFAULTS ((src-class dst-class...) ...)
     iterated to a fixed point. Explicit entries in BASE-ROWS always win; derived rows retag
     source with DERIVED-SRC when given."
    (let ((present (make-hash-table :test 'eq))
          (out (copy-list base-rows))
          (groups (append extra-aliases defaults)))
      (dolist (row base-rows)
        (setf (gethash (car row) present) row))
      (flet ((clone-row (dst src-row)
               (cons dst
                     (mapcar (lambda (w)
                               (destructuring-bind (width lat rtp uops ports src) w
                                 (list width lat rtp uops ports (or derived-src src))))
                             (cdr src-row)))))
        (loop with changed = t
              while changed do
                (setq changed nil)
                (dolist (group groups)
                  (let ((src-row (gethash (car group) present)))
                    (when src-row
                      (dolist (dst (cdr group))
                        (unless (gethash dst present)
                          (let ((new-row (clone-row dst src-row)))
                            (setf (gethash dst present) new-row
                                  changed t)
                            (setq out (nconc out (list new-row)))))))))))
      out)))
