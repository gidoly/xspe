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
    '(("add"         :u32  (:u32 :u32))
      ("sub"         :u32  (:u32 :u32))
      ("mul"         :u32  (:u32 :u32))
      ("imad"        :u32  (:u32 :u32 :u32))
      ("umad"        :u32  (:u32 :u32 :u32))
      ("udiv"        :u32  (:u32 :u32))
      ("sdiv"        :u32  (:u32 :u32))
      ("urem"        :u32  (:u32 :u32))
      ("srem"        :u32  (:u32 :u32))
      ("umin"        :u32  (:u32 :u32))
      ("umax"        :u32  (:u32 :u32))
      ("imin"        :u32  (:u32 :u32))
      ("imax"        :u32  (:u32 :u32))
      ("and"         :u32  (:u32 :u32))
      ("or"          :u32  (:u32 :u32))
      ("xor"         :u32  (:u32 :u32))
      ("shl"         :u32  (:u32 :u32))
      ("lshr"        :u32  (:u32 :u32))
      ("ashr"        :u32  (:u32 :u32))
      ("bfi"         :u32  (:u32 :u32 :u32 :u32))
      ("ubfe"        :u32  (:u32 :u32 :u32))
      ("ibfe"        :u32  (:u32 :u32 :u32))
      ("bfrev"       :u32  (:u32))
      ("countbits"   :u32  (:u32))
      ("firstbitlo"  :u32  (:u32))
      ("firstbithi"  :u32  (:u32))
      ("firstbitshi" :u32  (:u32))
      ("icmp.eq"     :bool (:u32 :u32))
      ("icmp.ne"     :bool (:u32 :u32))
      ("icmp.ugt"    :bool (:u32 :u32))
      ("icmp.uge"    :bool (:u32 :u32))
      ("icmp.ult"    :bool (:u32 :u32))
      ("icmp.ule"    :bool (:u32 :u32))
      ("icmp.sgt"    :bool (:u32 :u32))
      ("icmp.sge"    :bool (:u32 :u32))
      ("icmp.slt"    :bool (:u32 :u32))
      ("icmp.sle"    :bool (:u32 :u32))
      ("and"         :bool (:bool :bool))
      ("or"          :bool (:bool :bool))
      ("xor"         :bool (:bool :bool))
      ("icmp.eq"     :bool (:bool :bool))
      ("icmp.ne"     :bool (:bool :bool))
      ("select"      :u32  (:bool :u32 :u32))))

  (defparameter *dxil-float-tile-specs*
    '(("fadd"     :f32  (:f32 :f32))
      ("fsub"     :f32  (:f32 :f32))
      ("fmul"     :f32  (:f32 :f32))
      ("fdiv"     :f32  (:f32 :f32))
      ("frem"     :f32  (:f32 :f32))
      ("fabs"     :f32  (:f32))
      ("fmad"     :f32  (:f32 :f32 :f32))
      ("fmin"     :f32  (:f32 :f32))
      ("fmax"     :f32  (:f32 :f32))
      ("sqrt"     :f32  (:f32))
      ("rsqrt"    :f32  (:f32))
      ("exp"      :f32  (:f32))
      ("log"      :f32  (:f32))
      ("sin"      :f32  (:f32))
      ("cos"      :f32  (:f32))
      ("frc"      :f32  (:f32))
      ("round_ne" :f32  (:f32))
      ("round_ni" :f32  (:f32))
      ("round_pi" :f32  (:f32))
      ("round_z"  :f32  (:f32))
      ("isnan"    :bool (:f32))
      ("isinf"    :bool (:f32))
      ("fcmp.oeq" :bool (:f32 :f32))
      ("fcmp.one" :bool (:f32 :f32))
      ("fcmp.olt" :bool (:f32 :f32))
      ("fcmp.ole" :bool (:f32 :f32))
      ("fcmp.ogt" :bool (:f32 :f32))
      ("fcmp.oge" :bool (:f32 :f32))
      ("fcmp.ueq" :bool (:f32 :f32))
      ("fcmp.une" :bool (:f32 :f32))
      ("fcmp.ult" :bool (:f32 :f32))
      ("fcmp.ule" :bool (:f32 :f32))
      ("fcmp.ugt" :bool (:f32 :f32))
      ("fcmp.uge" :bool (:f32 :f32))
      ("fcmp.ord" :bool (:f32 :f32))
      ("fcmp.uno" :bool (:f32 :f32))
      ("select"   :f32  (:bool :f32 :f32))
      ("and"      :bool (:bool :bool))
      ("or"       :bool (:bool :bool))
      ("xor"      :bool (:bool :bool))))

  (defvar *dxil-scalar-int-tiles* nil)
  (defvar *dxil-int-tiles* nil)
  (defvar *dxil-scalar-float-tiles* nil)
  (defvar *dxil-float-tiles* nil)

  (defun dxil-scalar-int-tiles ()
    (or *dxil-scalar-int-tiles*
        (setq *dxil-scalar-int-tiles*
              (remove nil (mapcar (lambda (s) (dxil-tile (first s) (second s) (third s) :lanes 1))
                                  *dxil-int-tile-specs*)))))

  (defun dxil-int-tiles ()
    (or *dxil-int-tiles*
        (setq *dxil-int-tiles*
              (remove nil (mapcar (lambda (s) (dxil-tile (first s) (second s) (third s) :lanes 4))
                                  *dxil-int-tile-specs*)))))

  (defun dxil-scalar-float-tiles (fenv)
    (or (cdr (assoc fenv *dxil-scalar-float-tiles* :test #'equal))
        (let ((tiles (remove nil
                             (mapcar (lambda (s)
                                       (let ((is-bool (equal (third s) '(:bool :bool))))
                                         (dxil-tile (first s) (second s) (third s)
                                                    :fenv (unless is-bool fenv) :lanes 1)))
                                     *dxil-float-tile-specs*))))
          (push (cons fenv tiles) *dxil-scalar-float-tiles*)
          tiles)))

  (defun dxil-float-tiles (fenv)
    (or (cdr (assoc fenv *dxil-float-tiles* :test #'equal))
        (let ((tiles (remove nil
                             (mapcar (lambda (s)
                                       (let ((is-bool (equal (third s) '(:bool :bool))))
                                         (dxil-tile (first s) (second s) (third s)
                                                    :fenv (unless is-bool fenv) :lanes 4)))
                                     *dxil-float-tile-specs*))))
          (push (cons fenv tiles) *dxil-float-tiles*)
          tiles)))

  (defun dxil-scalar-tile-cost (op kind)
    (let ((f (find-symbol "DXIL-OP-COST-UNITS" :isa.dxil)))
      (cond ((not (and f (fboundp f))) 1)
            ((and (consp op) (eq (car op) :window))
             (reduce #'+ (mapcar (lambda (o) (or (funcall f o 'isa.dxil::i32) 1000000)) (cdr op))))
            ((consp op) 1)
            (t (or (funcall f op (dxil-lane-type kind 1)) 1000000)))))

  (defun dxil-tile-cost (op kind)
    (let ((f (find-symbol "DXIL-OP-COST-UNITS" :isa.dxil)))
      (if (and f (fboundp f))
          (or (funcall f op (dxil-lane-type kind 4)) 1000000)
          1)))

  (defun dxil-operand-value (kind x)
    (if (member kind '(:u32 :f32)) `(wrap 32 ,x) x))

  (defun dxil-float-leaf-p (expr kind leaves)
    (or (and (eq kind :f32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (defun dxil-scalar-leaf-p (expr kind leaves)
    (or (and (eq kind :u32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))
        (and (eq kind :f32) (or (member expr leaves) (integerp expr)))))

  (define-isel-host :dxil-scalar
    :tiles dxil-scalar-int-tiles :leaf-p dxil-scalar-leaf-p
    :cost dxil-scalar-tile-cost :operand dxil-operand-value)

  (define-isel-host :dxil-int
    :tiles dxil-int-tiles :cost dxil-tile-cost :operand dxil-operand-value)

  (defun dxil-scalar-float-host (fenv)
    (list :tiles (lambda () (dxil-scalar-float-tiles fenv))
          :leaf-p #'dxil-float-leaf-p
          :cost #'dxil-scalar-tile-cost
          :operand #'dxil-operand-value))

  (defun dxil-float-host (fenv)
    (list :tiles (lambda () (dxil-float-tiles fenv))
          :leaf-p #'dxil-float-leaf-p
          :cost #'dxil-tile-cost
          :operand #'dxil-operand-value))

  ;; ---- scalar GPU host layer (:dxil-gpu, *dxil-gpu-float-hosts*, over host-gpu.lisp) ----

  (defun dxil-i2f-alternatives (expr kind)
    "Widen sub-32-bit signed integers in int-to-f to 32-bit sext so sitofp matches."
    ;; UNVERIFIED on RTX 4090: .S8 signed i2f-r verified in isel_sm53dxil_xl (dxc/dxil.dll) only (.S16 verified on RTX 4090).
    (declare (ignore kind))
    (when (and (consp expr) (eq (car expr) 'int-to-f) (= (length expr) 4)
               (member (second expr) '(:f32 :f64))
               (consp (fourth expr)) (eq (car (fourth expr)) 'sext)
               (integerp (second (fourth expr))) (< (second (fourth expr)) 32))
      (list `(int-to-f ,(second expr) ,(third expr) (sext 32 (wrap 32 ,(fourth expr)))))))

  (defun dxil-gpu-alternatives (expr kind)
    "GPU-SCALAR-ALTERNATIVES extended for DXIL, which lacks standalone integer
     negate, bitwise NOT, and boolean NOT: offer sub(0, a), xor(a, -1), and
     xor(b, 1), plus widened sub-32-bit signed int-to-f."
    (let ((out (append (dxil-i2f-alternatives expr kind) (gpu-scalar-alternatives expr kind))))
      (when (consp expr)
        (cond
          ;; (wrap w (- a)) and (wrap w (- (sext w a))) -> (wrap w (- 0 a))
          ((and (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr))
                (consp (third expr)) (eq (car (third expr)) '-) (= (length (third expr)) 2))
           (let* ((w (second expr))
                  (arg (second (third expr)))
                  (inner (if (and (consp arg) (eq (car arg) 'sext) (= (length arg) 3) (eql (second arg) w))
                             (third arg)
                             arg)))
             (push `(wrap ,w (- 0 ,inner)) out)))
          ;; (wrap w (lognot a)) -> (logxor a (1- (ash 1 w)))
          ((and (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr))
                (consp (third expr)) (eq (car (third expr)) 'lognot) (= (length (third expr)) 2))
           (push `(logxor ,(second (third expr)) ,(1- (ash 1 (second expr)))) out))
          ;; (b2i (not b)) -> (logxor (b2i b) 1) when read as :bool
          ((and (eq kind :bool) (eq (car expr) 'b2i) (= (length expr) 2)
                (consp (second expr)) (eq (car (second expr)) 'not) (= (length (second expr)) 2))
           (push `(logxor (b2i ,(second (second expr))) 1) out))
          ;; (- 1 x) on a 1-bit predicate -> (logxor x 1) for DXIL boolean xor
          ((and (eq (car expr) '-) (= (length expr) 3)
                (eql (second expr) 1) (eql (uwidth (third expr)) 1))
           (push `(logxor ,(third expr) 1) out))
          ;; (wrap 32 (dpb ins (byte w o) base)) with static, if-free w >= 0 and o in [0, 31]
          ;; -> shift-and-mask so BFI_I covers when w can reach 32 or exceeds dx.op.bfi's static bound
          ((and (eq kind :u32) (eq (car expr) 'wrap) (eql (second expr) 32) (= (length expr) 3)
                (consp (third expr)) (eq (car (third expr)) 'dpb) (= (length (third expr)) 4)
                (consp (third (third expr))) (eq (car (third (third expr))) 'byte)
                (= (length (third (third expr))) 3)
                *static-p*
                (let* ((d (third expr)) (w (second (third d))) (o (third (third d))))
                  (and (funcall *static-p* w) (funcall *static-p* o)
                       (not (mentions-p w '(if))) (not (mentions-p o '(if)))
                       (multiple-value-bind (lo hi) (const-range o)
                         (and lo (>= lo 0) (<= hi 31)))
                       (multiple-value-bind (wlo whi) (const-range w)
                         (declare (ignore whi))
                         (and wlo (>= wlo 0))))))
           (let* ((d (third expr)) (ins (second d)) (w (second (third d))) (o (third (third d))) (base (fourth d))
                  (mask `(wrap 32 (ash (- (ash 1 ,w) 1) ,o))))
             (push `(logior (logand ,base (wrap 32 (lognot ,mask)))
                            (logand (wrap 32 (ash ,ins ,o)) ,mask))
                   out)))))
      out))

  (defun dxil-gpu-any-nan-alternatives (expr kind)
    "DXIL-GPU-ALTERNATIVES plus the :any-nan policy's FLOAT-RELAXATIONS,
     fsub(-0.0, a) for bitwise float negate, and NaN-pair canonicalization relaxation."
    (let ((out (append (float-relaxations expr) (dxil-gpu-alternatives expr kind))))
      (when (and (eq kind :f32) (consp expr) (eq (car expr) 'logxor)
                 (= (length expr) 3) (eql (third expr) #x80000000))
        (push `(fsub :f32 :rne #x80000000 ,(second expr)) out))
      (when (and (eq kind :f32) (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                 (consp (second expr)) (eq (car (second expr)) 'if)
                 (consp (second (second expr))) (eq (car (second (second expr))) 'fnan-p)
                 (consp (third (second expr))) (eq (car (third (second expr))) 'fnan-p)
                 (null (fourth (second expr)))
                 (integerp (third expr)) (fnan-bits-p :f32 (third expr)))
        (push (fourth expr) out))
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
              (let ((out nil))
                (dotimes (dim 4)
                  (dolist (flags '(0 2 4 6))
                    (dotimes (k 4)
                      (dolist (lod-kind '(0 1 2))
                        (push (list :op (list :tex :sample dim lod-kind flags k) :rkind :u32 :lanes 1
                                    :params '(h x y z ref lod) :okinds '(:handle :f32 :f32 :f32 :f32 :f32)
                                    :body `(shade-tex-sample ,k h ,dim ,lod-kind ,flags x y z ref lod))
                              out))
                      (when (member flags '(0 4))
                        (push (list :op (list :tex :fetch dim 0 flags k) :rkind :u32 :lanes 1
                                    :params '(h x y z lod) :okinds '(:handle :u32 :u32 :u32 :u32)
                                    :body `(shade-tex-fetch ,k h ,dim ,flags x y z lod))
                              out))
                      (when (member flags '(0 2))
                        (dotimes (comp 4)
                          (push (list :op (list :tex :gather dim comp flags k) :rkind :u32 :lanes 1
                                      :params '(h x y z ref) :okinds '(:handle :f32 :f32 :f32 :f32)
                                      :body `(shade-tex-gather ,k h ,dim ,flags ,comp x y z ref))
                                out))))))
                (dotimes (k 4)
                  (push (list :op (list :tex :query 0 0 0 k) :rkind :u32 :lanes 1
                              :params '(h lod) :okinds '(:handle :u32)
                              :body `(shade-tex-query ,k h lod))
                        out))
                (nreverse out)))))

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

  (defun dxil-gpu-bind-target (tile p k target)
    "Reject bitcast(:f32 -> :u32) on integer float-to-int conversion ifs where
     an :f32 leaf on the NaN=0 arm would produce a cost-0 NIL-branch plan."
    (declare (ignore p k))
    (if (and (equal (getf tile :op) "bitcast")
             (consp target) (member (car target) '(if wrap))
             (mentions-p target '(fcvt-to-int)))
        :reject
        target))

  (defun dxil-gpu-float-host (fenv &optional (policy :exact))
    "Host table of DXIL scalar integer + window + float tiles under float environment FENV and POLICY."
    (check-type policy (member :exact :any-nan))
    (list :tiles (lambda () (append (dxil-gpu-mem-tiles) (dxil-gpu-float-tiles fenv)))
          :leaf-p #'gpu-scalar-leaf-p
          :cost #'dxil-scalar-tile-cost
          :operand #'gpu-operand-value
          :bind-target #'dxil-gpu-bind-target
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
  (defparameter *dxil-guest-int-ops*
    '(("add"         :u32  (:u32 :u32))
      ("sub"         :u32  (:u32 :u32))
      ("mul"         :u32  (:u32 :u32))
      ("imad"        :u32  (:u32 :u32 :u32))
      ("umad"        :u32  (:u32 :u32 :u32))
      ("udiv"        :u32  (:u32 :u32))
      ("sdiv"        :u32  (:u32 :u32))
      ("urem"        :u32  (:u32 :u32))
      ("srem"        :u32  (:u32 :u32))
      ("umin"        :u32  (:u32 :u32))
      ("umax"        :u32  (:u32 :u32))
      ("imin"        :u32  (:u32 :u32))
      ("imax"        :u32  (:u32 :u32))
      ("and"         :u32  (:u32 :u32))
      ("or"          :u32  (:u32 :u32))
      ("xor"         :u32  (:u32 :u32))
      ("shl"         :u32  (:u32 :u32))
      ("lshr"        :u32  (:u32 :u32))
      ("ashr"        :u32  (:u32 :u32))
      ("bfi"         :u32  (:u32 :u32 :u32 :u32))
      ("ubfe"        :u32  (:u32 :u32 :u32))
      ("ibfe"        :u32  (:u32 :u32 :u32))
      ("bfrev"       :u32  (:u32))
      ("countbits"   :u32  (:u32))
      ("firstbitlo"  :u32  (:u32))
      ("firstbithi"  :u32  (:u32))
      ("firstbitshi" :u32  (:u32))
      ("icmp.eq"     :bool (:u32 :u32))
      ("icmp.ne"     :bool (:u32 :u32))
      ("icmp.ugt"    :bool (:u32 :u32))
      ("icmp.uge"    :bool (:u32 :u32))
      ("icmp.ult"    :bool (:u32 :u32))
      ("icmp.ule"    :bool (:u32 :u32))
      ("icmp.sgt"    :bool (:u32 :u32))
      ("icmp.sge"    :bool (:u32 :u32))
      ("icmp.slt"    :bool (:u32 :u32))
      ("icmp.sle"    :bool (:u32 :u32))
      ("and"         :bool (:bool :bool))
      ("or"          :bool (:bool :bool))
      ("xor"         :bool (:bool :bool))
      ("icmp.eq"     :bool (:bool :bool))
      ("icmp.ne"     :bool (:bool :bool))
      ("select"      :u32  (:bool :u32 :u32))))

  (defparameter *dxil-guest-float-ops*
    '(("fadd"     :f32  (:f32 :f32))
      ("fsub"     :f32  (:f32 :f32))
      ("fmul"     :f32  (:f32 :f32))
      ("fdiv"     :f32  (:f32 :f32))
      ("frem"     :f32  (:f32 :f32))
      ("fabs"     :f32  (:f32))
      ("fmad"     :f32  (:f32 :f32 :f32))
      ("fmin"     :f32  (:f32 :f32))
      ("fmax"     :f32  (:f32 :f32))
      ("sqrt"     :f32  (:f32))
      ("rsqrt"    :f32  (:f32))
      ("exp"      :f32  (:f32))
      ("log"      :f32  (:f32))
      ("sin"      :f32  (:f32))
      ("cos"      :f32  (:f32))
      ("frc"      :f32  (:f32))
      ("round_ne" :f32  (:f32))
      ("round_ni" :f32  (:f32))
      ("round_pi" :f32  (:f32))
      ("round_z"  :f32  (:f32))
      ("isnan"    :bool (:f32))
      ("isinf"    :bool (:f32))
      ("fcmp.oeq" :bool (:f32 :f32))
      ("fcmp.one" :bool (:f32 :f32))
      ("fcmp.olt" :bool (:f32 :f32))
      ("fcmp.ole" :bool (:f32 :f32))
      ("fcmp.ogt" :bool (:f32 :f32))
      ("fcmp.oge" :bool (:f32 :f32))
      ("fcmp.ueq" :bool (:f32 :f32))
      ("fcmp.une" :bool (:f32 :f32))
      ("fcmp.ult" :bool (:f32 :f32))
      ("fcmp.ule" :bool (:f32 :f32))
      ("fcmp.ugt" :bool (:f32 :f32))
      ("fcmp.uge" :bool (:f32 :f32))
      ("fcmp.ord" :bool (:f32 :f32))
      ("fcmp.uno" :bool (:f32 :f32))
      ("select"   :f32  (:bool :f32 :f32))))

  (defun dxil-strip-undef (body)
    "BODY (if GUARD (undefined[-behavior] ...) DEFINED) -> DEFINED and its precondition (not GUARD); another
     BODY -> BODY and nil"
    (if (and (consp body) (eq (car body) 'if) (= (length body) 4)
             (consp (third body))
             (member (car (third body)) '(undefined undefined-behavior)))
        (values (fourth body) `(not ,(second body)))
        (values body nil))))
