;;;; dxil.lisp - the DXIL host layer: DXIL operations as tiles, for every guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/spv.lisp and src/isel/cuda.lisp: builds host tiles
;;;; directly from DEFDXIL semantics (ISA.DXIL:DXIL-SEM-LAMBDA) on scalar
;;;; (:u32, :f32, :bool) and 4-lane vector types, priced by DXIL-OP-COST-UNITS
;;;; on core's GPU cost model. Defines the :dxil-scalar and :dxil-int host
;;;; tables, DXIL-FLOAT-HOST, and DXIL-EMIT-PLAN.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dxil-lane-type dxil-tile dxil-int-ops dxil-int-tiles dxil-scalar-int-tiles
            dxil-float-tiles dxil-scalar-float-tiles dxil-tile-cost dxil-scalar-tile-cost
            dxil-operand-value *dxil-float-rules* dxil-float-body dxil-float-leaf-p
            dxil-float-host dxil-scalar-float-host dxil-emit-plan
            dxil-gpu-bitcast-tile dxil-gpu-int-tiles dxil-gpu-float-tiles
            dxil-window-tiles dxil-gpu-mem-tiles dxil-gpu-tex-tiles
            dxil-gpu-alternatives dxil-gpu-any-nan-alternatives
            dxil-gpu-float-host)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (pushnew "DXIL-VMAP" *vocabulary-macros* :test #'string=)

  (defun dxil-lane-type (kind &optional (lanes 1))
    "The DXIL type of lane KIND: scalar (LANES 1) or 4-lane vector."
    (if (= lanes 1)
        (ecase kind (:u32 'isa.dxil::i32) (:f32 'isa.dxil::f32) (:bool 'isa.dxil::bool))
        (ecase kind (:u32 'isa.dxil::v4i32) (:f32 'isa.dxil::v4f32) (:bool 'isa.dxil::v4bool))))

  (defun dxil-lambda-body (l lanes)
    (let ((form (car (last (cddr l)))))
      (if (= lanes 1)
          (values (second l) form)
          (lane-lambda form))))

  (defparameter *dxil-float-rules*
    `((dxil-precision (w n x) (isa.dxil::dxil-ulp w n x) x)
      (dxil-inherited (w x) (isa.dxil::dxil-inexact w x) x)
      (dxil-same-result (c x) (if c x x) x)
      (dxil-square-root (x) (if (and (= (fsign :f32 x) 1) (not (fzero-p :f32 x))) (fdefault-nan :f32) (fsqrt :f32 :rne x))
       (fsqrt :f32 :rne x))
      (dxil-nan-flushed (f x) (fnan-p f (fdaz f x)) (fnan-p f x))
      (dxil-inf-flushed (f x) (finf-p f (fdaz f x)) (finf-p f x))
      (dxil-log2-one (x) (if (= (feq :f32 x (fconst :f32 1.0)) 1) 0 (flog2 :f32 x)) (flog2 :f32 x))
      (dxil-fcvt-u32-guard (v x)
       (if (or (finf-p :f32 v) (fnan-p :f32 v))
           (undefined-behavior)
           (if (<= 0 (fcvt-to-int :f32 :rtz x -1 4294967296) (ones 32))
               (fcvt-to-int :f32 :rtz x -1 4294967296)
               (undefined-behavior)))
       (if (not (and (= (flt :f32 #xBF800000 x) 1) (= (flt :f32 x #x4F800000) 1)))
           (undefined-behavior)
           (fcvt-to-int :f32 :rtz x 0 4294967295)))
      (dxil-fcvt-s32-guard (v x)
       (if (or (finf-p :f32 v) (fnan-p :f32 v))
           (undefined-behavior)
           (if (<= -2147483648 (fcvt-to-int :f32 :rtz x -2147483649 2147483648) 2147483647)
               (wrap 32 (fcvt-to-int :f32 :rtz x -2147483649 2147483648))
               (undefined-behavior)))
       ;; UNVERIFIED on RTX 4090: exact [2^31 - 128, 2^31) saturation boundary not tested live on hardware.
       (if (not (and (= (fle :f32 #xCF000000 x) 1) (= (flt :f32 x #x4F000000) 1)))
           (undefined-behavior)
           (wrap 32 (fcvt-to-int :f32 :rtz x -2147483648 2147483647)))))
    "Normalization rules for DXIL float semantics, matching *SPV-FLOAT-RULES*.")

  (defun apply-dxil-float-rules (x)
    (let ((x (if (and (consp x) (not (eq (car x) 'quote))) (mapcar #'apply-dxil-float-rules x) x)))
      (dolist (r *dxil-float-rules* x)
        (destructuring-bind (name vars pattern replacement) r
          (declare (ignore name))
          (let ((b (unify pattern x vars nil)))
            (unless (eq b :fail)
              (return (apply-dxil-float-rules (sublis b replacement)))))))))

  (defun dxil-float-body (op rtype ops fenv &optional (lanes 1))
    (let* ((l (isa.dxil:dxil-sem-lambda op rtype :ops ops :fenv fenv))
           (l (canon (apply-dxil-float-rules (if (= lanes 1) (let-inline l) l)))))
      (multiple-value-bind (params body) (dxil-lambda-body l lanes)
        (and params (values params (float-literals body))))))

  (defun dxil-tile (op rkind okinds &key fenv (lanes 1) (ops (mapcar (lambda (k) (dxil-lane-type k lanes)) okinds)) guarded)
    "Build a matcher tile from DEFDXIL semantics of OP."
    (multiple-value-bind (params body)
        (if fenv
            (dxil-float-body op (dxil-lane-type rkind lanes) ops fenv lanes)
            (dxil-lambda-body (canon (let-inline (isa.dxil:dxil-sem-lambda op (dxil-lane-type rkind lanes) :ops ops))) lanes))
      (and params
           (or (not fenv)
               (not (mentions-p body '(undefined undefined-behavior)))
               (and guarded (consp body) (eq (car body) 'if) (= (length body) 4)
                    (consp (third body)) (eq (car (third body)) 'undefined-behavior)
                    (not (mentions-p (second body) '(undefined undefined-behavior)))
                    (not (mentions-p (fourth body) '(undefined undefined-behavior)))))
           (append (list :op op :rkind rkind :params params
                         :okinds (or okinds (mapcar (constantly rkind) params)) :body body)
                   (and (= lanes 1) (list :lanes 1))))))

  (defparameter *dxil-int-tile-specs*
    (append
     (mapcar (lambda (op) `(,op :u32 (:u32 :u32)))
             '("add" "sub" "mul"))
     '(("imad" :u32 (:u32 :u32 :u32))
       ("umad" :u32 (:u32 :u32 :u32)))
     (mapcar (lambda (op) `(,op :u32 (:u32 :u32)))
             '("udiv" "sdiv" "urem" "srem" "umin" "umax" "imin" "imax" "and" "or" "xor" "shl" "lshr" "ashr"))
     '(("bfi" :u32 (:u32 :u32 :u32 :u32))
       ("ubfe" :u32 (:u32 :u32 :u32))
       ("ibfe" :u32 (:u32 :u32 :u32)))
     (mapcar (lambda (op) `(,op :u32 (:u32)))
             '("bfrev" "countbits" "firstbitlo" "firstbithi" "firstbitshi"))
     (mapcar (lambda (op) `(,op :bool (:u32 :u32)))
             '("icmp.eq" "icmp.ne" "icmp.ugt" "icmp.uge" "icmp.ult" "icmp.ule"
               "icmp.sgt" "icmp.sge" "icmp.slt" "icmp.sle"))
     (mapcar (lambda (op) `(,op :bool (:bool :bool)))
             '("and" "or" "xor" "icmp.eq" "icmp.ne"))
     '(("select" :u32 (:bool :u32 :u32)))))

  (defparameter *dxil-float-tile-specs*
    (append
     (mapcar (lambda (op) `(,op :f32 (:f32 :f32)))
             '("fadd" "fsub" "fmul" "fdiv" "frem"))
     '(("fabs" :f32 (:f32))
       ("fmad" :f32 (:f32 :f32 :f32))
       ("fmin" :f32 (:f32 :f32))
       ("fmax" :f32 (:f32 :f32)))
     (mapcar (lambda (op) `(,op :f32 (:f32)))
             '("sqrt" "rsqrt" "exp" "log" "sin" "cos" "frc" "round_ne" "round_ni" "round_pi" "round_z"))
     '(("isnan" :bool (:f32))
       ("isinf" :bool (:f32)))
     (mapcar (lambda (op) `(,op :bool (:f32 :f32)))
             '("fcmp.oeq" "fcmp.one" "fcmp.olt" "fcmp.ole" "fcmp.ogt" "fcmp.oge"
               "fcmp.ueq" "fcmp.une" "fcmp.ult" "fcmp.ule" "fcmp.ugt" "fcmp.uge" "fcmp.ord" "fcmp.uno"))
     '(("select" :f32 (:bool :f32 :f32)))
     (mapcar (lambda (op) `(,op :bool (:bool :bool)))
             '("and" "or" "xor"))))

  (defvar *dxil-scalar-int-tiles* nil)
  (defvar *dxil-int-tiles* nil)
  (defvar *dxil-scalar-float-tiles* nil)
  (defvar *dxil-float-tiles* nil)

  (defun dxil-make-int-tiles (lanes)
    (remove nil (mapcar (lambda (s) (dxil-tile (first s) (second s) (third s) :lanes lanes))
                        *dxil-int-tile-specs*)))

  (defun dxil-scalar-int-tiles ()
    (or *dxil-scalar-int-tiles* (setq *dxil-scalar-int-tiles* (dxil-make-int-tiles 1))))

  (defun dxil-int-tiles ()
    (or *dxil-int-tiles* (setq *dxil-int-tiles* (dxil-make-int-tiles 4))))

  (defun dxil-make-float-tiles (lanes fenv cache-place)
    (or (cdr (assoc fenv (symbol-value cache-place) :test #'equal))
        (let ((tiles (remove nil
                             (mapcar (lambda (s)
                                       (dxil-tile (first s) (second s) (third s)
                                                  :fenv (unless (equal (third s) '(:bool :bool)) fenv)
                                                  :lanes lanes))
                                     *dxil-float-tile-specs*))))
          (push (cons fenv tiles) (symbol-value cache-place))
          tiles)))

  (defun dxil-scalar-float-tiles (fenv)
    (dxil-make-float-tiles 1 fenv '*dxil-scalar-float-tiles*))

  (defun dxil-float-tiles (fenv)
    (dxil-make-float-tiles 4 fenv '*dxil-float-tiles*))

  (defun dxil-op-cost-for (op kind lanes)
    (let ((f (find-symbol "DXIL-OP-COST-UNITS" :isa.dxil)))
      (cond ((not (and f (fboundp f))) 1)
            ((and (= lanes 1) (consp op) (eq (car op) :window))
             (reduce #'+ (mapcar (lambda (o) (or (funcall f o 'isa.dxil::i32) 1000000)) (cdr op))))
            ((and (= lanes 1) (consp op)) 1)
            (t (or (funcall f op (dxil-lane-type kind lanes)) 1000000)))))

  (defun dxil-scalar-tile-cost (op kind) (dxil-op-cost-for op kind 1))
  (defun dxil-tile-cost (op kind) (dxil-op-cost-for op kind 4))

  (defun dxil-leaf-p (expr kind leaves &key int)
    (or (and (eq kind :f32) (or (member expr leaves) (integerp expr)))
        (and int (eq kind :u32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (defun dxil-float-leaf-p (expr kind leaves) (dxil-leaf-p expr kind leaves))
  (defun dxil-scalar-leaf-p (expr kind leaves) (dxil-leaf-p expr kind leaves :int t))

  (define-isel-host :dxil-scalar
    :tiles dxil-scalar-int-tiles :leaf-p dxil-scalar-leaf-p
    :cost dxil-scalar-tile-cost :operand gpu-operand-value)

  (define-isel-host :dxil-int
    :tiles dxil-int-tiles :cost dxil-tile-cost :operand gpu-operand-value)

  (defun dxil-make-float-host (tiles-fn cost-fn)
    (list :tiles tiles-fn :leaf-p #'dxil-float-leaf-p
          :cost cost-fn :operand #'gpu-operand-value))

  (defun dxil-scalar-float-host (fenv)
    (dxil-make-float-host (lambda () (dxil-scalar-float-tiles fenv)) #'dxil-scalar-tile-cost))

  (defun dxil-float-host (fenv)
    (dxil-make-float-host (lambda () (dxil-float-tiles fenv)) #'dxil-tile-cost))

  ;; ---- scalar GPU host layer (:dxil-gpu, *dxil-gpu-float-hosts*, over host-gpu.lisp) ----

  (defun dxil-gpu-alternatives (expr kind)
    "GPU-DXIL-BIT-ALTERNATIVES for DXIL (:dxil-gpu / :dxil-float*)."
    ;; UNVERIFIED on RTX 4090: .S8 signed i2f-r verified in isel_sm53dxil_xl (dxc/dxil.dll) only (.S16 verified on RTX 4090),
    ;; via GPU-SCALAR-ALTERNATIVES's sub-32-bit signed int-to-f widening.
    (gpu-dxil-bit-alternatives expr kind))

  (defun dxil-gpu-any-nan-alternatives (expr kind)
    "DXIL-GPU-ALTERNATIVES plus the :any-nan policy's FLOAT-RELAXATIONS and
     fsub(-0.0, a) for bitwise float negate."
    (let ((out (append (float-relaxations expr) (dxil-gpu-alternatives expr kind))))
      (when (and (eq kind :f32) (consp expr) (eq (car expr) 'logxor)
                 (= (length expr) 3) (eql (third expr) #x80000000))
        (push `(fsub :f32 :rne #x80000000 ,(second expr)) out))
      out))

  (defvar *dxil-gpu-int-tiles* nil)

  (defun dxil-gpu-int-tiles ()
    "Scalar DXIL integer tiles for generic GPU guests, including bounded bitfield tiles."
    (or *dxil-gpu-int-tiles*
        (setq *dxil-gpu-int-tiles*
              (append
               (dxil-scalar-int-tiles)
               (list
                (list :op "ubfe" :rkind :u32 :params '(w o a) :okinds '(:u32 :u32 :u32) :lanes 1
                      :body '(if (or (= w 0) (> o 31) (> w 31) (> (+ o w) 32)) (undefined 32)
                                 (bit-field a o w)))
                (list :op "ibfe" :rkind :u32 :params '(w o a) :okinds '(:u32 :u32 :u32) :lanes 1
                      :body '(if (or (= w 0) (> o 31) (> w 31) (> (+ o w) 32)) (undefined 32)
                                 (wrap 32 (sext w (bit-field a o w)))))
                (list :op "bfi" :rkind :u32 :params '(w o ins base) :okinds '(:u32 :u32 :u32 :u32) :lanes 1
                      :body '(if (or (> o 31) (> w 31) (> (+ o w) 32)) (undefined 32)
                                 (dpb ins (byte w o) base))))))))

  (defun dxil-window-address (a)
    "Word index lshr(a, 2) for the 32-bit RWStructuredBuffer window."
    (let ((shr (canon (isa.dxil:dxil-sem-lambda "lshr" 'isa.dxil::i32))))
      (sublis (mapcar #'cons (second shr) (list a 2)) (car (last shr)))))

  (defun dxil-window-form (form)
    "Translate DXIL-SPACE-READ / -WRITE on :uav into LE-MEM / LE-STORE."
    (cond ((atom form) form)
          ((and (eq (car form) 'isa.dxil::dxil-space-read) (eq (second form) :uav))
           `(le-mem ,(third form) (ash ,(dxil-window-form (fourth form)) 2)))
          ((and (eq (car form) 'isa.dxil::dxil-space-write) (eq (second form) :uav))
           `(le-store ,(third form) (ash ,(dxil-window-form (fourth form)) 2) ,(dxil-window-form (fifth form))))
          (t (mapcar #'dxil-window-form form))))

  (defvar *dxil-window-tiles* nil)

  (defun dxil-window-tiles ()
    "Word load and store tiles over a 32-bit UAV buffer window."
    (or *dxil-window-tiles*
        (setq *dxil-window-tiles*
              (let* ((addr (dxil-window-address 'addr))
                     (load (isa.dxil:dxil-sem-lambda "bufferload" 'isa.dxil::i32 :ops '(isa.dxil::i32)))
                     (store (isa.dxil:dxil-sem-lambda "bufferstore" 'isa.dxil::void
                                                      :ops '(isa.dxil::i32 isa.dxil::i32))))
                (list (list :op '(:window "lshr" "bufferload") :rkind :u32
                            :params '(addr) :okinds '(:u32) :lanes 1
                            :spec (dxil-window-form (sublis (list (cons (first (second load)) addr))
                                                            (car (last load))))
                            :body '(le-mem 32 (logand (wrap 32 addr) #xFFFFFFFC)))
                      (list :op '(:window "lshr" "bufferstore") :rkind :effect
                            :params '(addr value) :okinds '(:u32 :u32) :lanes 1
                            :spec (dxil-window-form
                                   (sublis (list (cons (first (second store)) addr)
                                                 (cons (second (second store)) 'value))
                                           (car (last store))))
                            :body '(le-store 32 (logand (wrap 32 addr) #xFFFFFFFC) (wrap 32 value))))))))

  (defvar *dxil-gpu-mem-tiles* nil)

  (defun dxil-gpu-mem-tiles ()
    "Scalar DXIL integer tiles plus global UAV window load/store tiles."
    (or *dxil-gpu-mem-tiles*
        (setq *dxil-gpu-mem-tiles* (append (dxil-gpu-int-tiles) (dxil-window-tiles)))))

  (defun dxil-gpu-bitcast-tile ()
    "Bitcast from f32 to u32 so a float result stores into a u32 register."
    (multiple-value-bind (params body)
        (dxil-lambda-body (canon (isa.dxil:dxil-sem-lambda "bitcast" 'isa.dxil::i32 :ops '(isa.dxil::f32))) 1)
      (list :op "bitcast" :rkind :u32 :params params :okinds '(:f32) :body body :lanes 1)))

  (defvar *dxil-gpu-float-tiles* nil)
  (defvar *dxil-gpu-tex-tiles* nil)

  (defun dxil-gpu-tex-tiles ()
    "DXIL texture sample/fetch/gather/query tiles over core's SHADE-TEX-* forms."
    (or *dxil-gpu-tex-tiles*
        (setq *dxil-gpu-tex-tiles*
              (flet ((tex-tile (op params okinds body)
                       (list :op op :rkind :u32 :lanes 1 :params params :okinds okinds :body body)))
                (let ((out nil))
                  (dotimes (dim 4)
                    (dolist (flags '(0 2 4 6))
                      (dotimes (k 4)
                        (dolist (lod-kind '(0 1 2))
                          (push (tex-tile `(:tex :sample ,dim ,lod-kind ,flags ,k) '(h x y z ref lod)
                                          '(:handle :f32 :f32 :f32 :f32 :f32)
                                          `(shade-tex-sample ,k h ,dim ,lod-kind ,flags x y z ref lod))
                                out))
                        (when (member flags '(0 4))
                          (push (tex-tile `(:tex :fetch ,dim 0 ,flags ,k) '(h x y z lod)
                                          '(:handle :u32 :u32 :u32 :u32)
                                          `(shade-tex-fetch ,k h ,dim ,flags x y z lod))
                                out))
                        (when (member flags '(0 2))
                          (dotimes (comp 4)
                            (push (tex-tile `(:tex :gather ,dim ,comp ,flags ,k) '(h x y z ref)
                                            '(:handle :f32 :f32 :f32 :f32)
                                            `(shade-tex-gather ,k h ,dim ,flags ,comp x y z ref))
                                  out))))))
                  (dotimes (k 4)
                    (push (tex-tile `(:tex :query 0 0 0 ,k) '(h lod) '(:handle :u32)
                                    `(shade-tex-query ,k h lod))
                          out))
                  (nreverse out))))))

  (defun dxil-gpu-float-tiles (fenv)
    "Scalar DXIL float tiles plus FMA, guarded fptoui/fptosi, uitofp/sitofp, bitcast, and textures."
    (or (cdr (assoc fenv *dxil-gpu-float-tiles* :test #'equal))
        (let ((tiles (append
                      (dxil-scalar-float-tiles fenv)
                      (remove nil
                              (list
                               (dxil-tile "fma" :f32 '(:f32 :f32 :f32) :fenv fenv :lanes 1)
                               (dxil-tile "fptoui" :u32 '(:f32) :fenv fenv :lanes 1 :guarded t)
                               (dxil-tile "fptosi" :u32 '(:f32) :fenv fenv :lanes 1 :guarded t)
                               (dxil-tile "uitofp" :f32 '(:u32) :lanes 1)
                               (dxil-tile "sitofp" :f32 '(:u32) :lanes 1)
                               (dxil-gpu-bitcast-tile)))
                      (dxil-gpu-tex-tiles))))
          (push (cons fenv tiles) *dxil-gpu-float-tiles*)
          tiles)))

  (define-isel-host :dxil-gpu
    :tiles dxil-gpu-mem-tiles :leaf-p gpu-scalar-leaf-p :cost dxil-scalar-tile-cost
    :operand gpu-operand-value :write-kind gpu-scalar-write-kind :alternatives dxil-gpu-alternatives
    :memory (:order :le :read le-mem :write le-store :address-width 32))

  (defun dxil-gpu-float-host (fenv &optional (policy :exact))
    "Host table of DXIL scalar integer + window + float tiles under float environment FENV and POLICY."
    (check-type policy (member :exact :any-nan))
    (list :tiles (lambda () (append (dxil-gpu-mem-tiles) (dxil-gpu-float-tiles fenv)))
          :leaf-p #'gpu-scalar-leaf-p
          :cost #'dxil-scalar-tile-cost
          :operand #'gpu-operand-value
          :bind-target #'gpu-scalar-bind-target
          :write-kind #'gpu-scalar-write-kind
          :memory '(:order :le :read le-mem :write le-store :address-width 32)
          :alternatives (ecase policy
                          (:exact #'dxil-gpu-alternatives)
                          (:any-nan #'dxil-gpu-any-nan-alternatives))))

  (defvar *dxil-gpu-float-hosts*
    (loop for (name denorm policy)
            in '((:dxil-float :preserve :exact)
                 (:dxil-float-flush :flush :exact)
                 (:dxil-float-any :preserve :any-nan)
                 (:dxil-float-flush-any :flush :any-nan))
          collect (cons name (dxil-gpu-float-host (list :denorm denorm :nan :preserve) policy))))

  (dolist (h *dxil-gpu-float-hosts*)
    (setq *isel-hosts* (cons h (remove (car h) *isel-hosts* :key #'car))))

  ;; ---- DXIL bitcode plan emitter ----

  (defun dxil-emit-plan (m plan leaf-map)
    "Emit LLVM 3.7 / DXIL instructions for matcher PLAN into dxil-module M.
     LEAF-MAP is an alist ((leaf-sym . (kind . vref)) ...).
     Returns the resulting SSA value reference."
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond
            ((integerp v) (isa.dxil::dxil-const-i32 m (ldb (byte 32 0) v)))
            ((cdr (assoc v leaf-map :test #'equal)))
            (t (error "DXIL-EMIT-PLAN: unbound leaf ~S" v))))
        (let* ((op (second plan))
               (rkind (third plan))
               (okinds (fourth plan))
               (sub-plans (cddddr plan))
               (args (mapcar (lambda (sub ok)
                               (if (and (eq (car sub) :leaf) (integerp (second sub)))
                                   (let ((imm (second sub)))
                                     (ecase ok
                                       (:u32 (isa.dxil::dxil-const-i32 m (ldb (byte 32 0) imm)))
                                       (:f32 (isa.dxil::dxil-const-f32 m (ldb (byte 32 0) imm)))
                                       (:bool (isa.dxil::dxil-const-i1 m (if (= imm 0) 0 1)))))
                                   (dxil-emit-plan m sub leaf-map)))
                             sub-plans okinds)))
          (apply #'isa.dxil::dxil-emit-inst m op (dxil-lane-type rkind 1) args)))))

;;; ---- DXIL as a guest: the operations of a shader, for every pair whose guest DXIL is ----
;;; (dxilspv.lisp onto SPIR-V, dxilrdna.lisp onto RDNA): (name result-kind (operand-kinds)), the operation
;;; ISA.DXIL:DXIL-SEM-LAMBDA defines at those kinds.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dxil-guest-int-ops* *dxil-int-tile-specs*)
  (defparameter *dxil-guest-float-ops*
    (remove-if (lambda (s) (equal (third s) '(:bool :bool))) *dxil-float-tile-specs*)))
