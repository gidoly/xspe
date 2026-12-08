;;;; sx.lisp - integer shader expressions: Lisp forms written as SPIR-V instructions when a shader is built.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The presenter's compute shaders (raster.lisp) are integer arithmetic on
;;;; 32-bit and 64-bit signed values; SX writes such a form as the SPIR-V
;;;; instructions that compute it, into the module *PRESENT-SPV* (shader.lisp),
;;;; at expansion time: the form becomes a nest of SPV-OP calls that run when
;;;; the shader is built, each returning its result id.
;;;;
;;;;   (sx (+ (* a 3) (ash b -4)))        ; a, b: Lisp variables holding ids of i32 values
;;;;   (sx (if (< x 0) 0 x))              ; OpSelect: both arms are computed
;;;;   (sx (let ((d (- x x0))) (* d d)))  ; a value named once
;;;;   (sx (ash (* (i64 a) (i64 b)) -32)) ; a 64-bit product's high word, still an i64
;;;;
;;;; Forms: integers (i32 constants), symbols (ids), + - * (two's complement),
;;;; logand logior logxor lognot, (ash x k) with a literal K (left, or right
;;;; arithmetic), (shl x n) (shr x n) (lsr x n) by an id, (truncate a b) and
;;;; (rem a b) (Lisp's: the quotient towards zero, the remainder of the
;;;; dividend's sign; B must not be 0), comparisons < <= > >= = /= (bool),
;;;; and or not, (if c a b), min max (clamp x lo hi), let, (param k) a word
;;;; of the dispatch's parameters (an id, or a keyword named by
;;;; DEFINE-SX-PARAMS), (up k) word K of the upload chunk the parameters lie
;;;; in (bulk data: RASTER.LISP's PRESENT-RASTER-BLOCK-DATA), (mem x y) a
;;;; texel of the rasterizer's memory (both wrapped to its size), and the
;;;; forms DEFINE-SX defines in these terms. A form whose head is none of
;;;; these is evaluated as Lisp: it must give an id.
;;;;
;;;; Widths: a value is an i32 or an i64, as the form that made it; an
;;;; operation on both widens the i32 (sign-extended) and gives an i64, so a
;;;; form computes what Lisp computes on the same integers as long as no value
;;;; leaves its width (an i32 product of two i32 wraps; widen first). (i64 x)
;;;; sign-extends (a literal: a 64-bit constant), (u64 x) zero-extends an i32,
;;;; (i32 x) keeps an i64's low 32 bits. The width of each id is kept while the
;;;; shader is built (SX-KIND), so ids made outside SX are i32. 64-bit values
;;;; need a device with shaderInt64: the capability and the type are declared
;;;; at their first use, so a shader without them is the same module as before;
;;;; asked of a device without it, the module is left incomplete (said once)
;;;; and gives no pipeline.
;;;;
;;;; Floats, for the GPUs whose reference interpolates in floats (the GS
;;;; in an HLE build, docs/gfx.md): (f32 x) and (f64 x) convert an integer
;;;; (signed) or the other float, or are a constant of a literal; (bits-f32
;;;; x) takes an i32's bits as a float; f+ f- f* f/ (the wider float of the
;;;; two; +, - and * not contracted into fused multiply-adds, so each rounds
;;;; once as on the CPU; f/ is Vulkan's, 2.5 ULP), f< f<= f> f>= f= (bool),
;;;; (fmax a b), (fabs x), (ffloor x), and (floor-i32 x) (floor-i64 x): the
;;;; floor as an integer. 64-bit floats need shaderFloat64, as i64 needs
;;;; shaderInt64. An operation that mixes an integer and a float, other than
;;;; these conversions, leaves the module incomplete (said once).
;;;;
;;;; The memory's texels are 16 or 32 bits (*SX-MEM-BITS*: RASTER.LISP's
;;;; PRESENT-RASTER-MEMORY). In a 32-bit memory SX-MEM-AND and SX-MEM-OR
;;;; change a word atomically: two invocations that each own some of its bits
;;;; (the two 16-bit pixels of a GS word) write them without losing either.

(in-package :present)

(declaim (type u32 *sx-void* *sx-i32* *sx-u32* *sx-bool* *sx-f32* *sx-v2i* *sx-v3u* *sx-v4u* *sx-v4f*
               *sx-p-param* *sx-params* *sx-mem-type* *sx-mem* *sx-mem-image* *sx-out-type* *sx-out*
               *sx-gid* *sx-mem-w* *sx-mem-h* *sx-mem-bits* *sx-i64* *sx-u64* *sx-up* *sx-p-texel* *sx-said*
               *sx-f64* *sx-glsl* *sx-main-fn-ty* *sx-p-fn-i32* *sx-p-fn-u32* *sx-p-fn-bool*
               *sx-p-priv-i32* *sx-p-priv-u32* *sx-terminated* *sx-if-top* *sx-loop-top* *sx-arr-n*))
(defparameter *sx-void* 0)
(defparameter *sx-i32* 0)
(defparameter *sx-u32* 0)
(defparameter *sx-bool* 0)
(defparameter *sx-f32* 0)
(defparameter *sx-v2i* 0)
(defparameter *sx-v3u* 0)
(defparameter *sx-v4u* 0)
(defparameter *sx-v4f* 0)
(defparameter *sx-p-param* 0)       ; pointer to an i32 of the parameters
(defparameter *sx-params* 0)        ; the parameters: binding 1
(defparameter *sx-mem-type* 0)      ; the rasterizer's memory, binding 0: R16ui or R32ui
(defparameter *sx-mem* 0)
(defparameter *sx-mem-image* 0)     ; loaded in the function
(defparameter *sx-out-type* 0)      ; the output picture, binding 2: Rgba8
(defparameter *sx-out* 0)           ; loaded where a pixel is written, so only the shader that
                                    ; shows reads binding 2, which is set once that picture exists
(defparameter *sx-gid* 0)           ; GlobalInvocationId
(defparameter *sx-mem-w* 1024)      ; the memory's size: powers of two
(defparameter *sx-mem-h* 512)
(defparameter *sx-mem-bits* 16)     ; its texels' bits: 16 or 32
;; made at their first use in a module (0 until then): the 64-bit types, the upload chunk (binding 3),
;; a pointer to a texel of the memory (atomics)
(defparameter *sx-i64* 0)
(defparameter *sx-u64* 0)
(defparameter *sx-up* 0)
(defparameter *sx-p-texel* 0)
(defparameter *sx-f64* 0)
(defparameter *sx-glsl* 0)          ; the GLSL.std.450 import (Floor, FAbs, FMax)
(defparameter *sx-said* 0)          ; 1 once SX-INCOMPLETE said why a module was not built
(defparameter *sx-main-fn-ty* 0)
(defparameter *sx-p-fn-i32* 0)
(defparameter *sx-p-fn-u32* 0)
(defparameter *sx-p-fn-bool* 0)
(defparameter *sx-p-priv-i32* 0)
(defparameter *sx-p-priv-u32* 0)
(defparameter *sx-terminated* 0)
(defparameter *sx-if-top* 0)
(defparameter *sx-loop-top* 0)
(defparameter *sx-arr-n* 0)

;; the width of each id of the module being built: 0 i32, 1 i64, 2 bool, 3 f32, 4 f64 (ids past the
;; table: the module is left incomplete)
(defconstant +sx-kinds+ 65536)
(declaim (type (simple-array (unsigned-byte 8) (65536)) *sx-kinds*))
(defvar *sx-kinds* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *sx-param-names* nil "((keyword . word index) ...): DEFINE-SX-PARAMS")
  (defvar *sx-expanders* nil "((name lambda-list body) ...): DEFINE-SX")
  ;; operations of two integers: the narrower one widened, the result of the width of both
  (defparameter *sx-binary*
    '((+ . OpIAdd) (- . OpISub) (* . OpIMul) (logand . OpBitwiseAnd) (logior . OpBitwiseOr)
      (logxor . OpBitwiseXor) (truncate . OpSDiv) (rem . OpSRem)))
  ;; shifts: the result of the shifted value's width, the count of any
  (defparameter *sx-shift*
    '((shl . OpShiftLeftLogical) (shr . OpShiftRightArithmetic) (lsr . OpShiftRightLogical)))
  (defparameter *sx-compare*
    '((< . OpSLessThan) (<= . OpSLessThanEqual) (> . OpSGreaterThan) (>= . OpSGreaterThanEqual)
      (= . OpIEqual) (/= . OpINotEqual)))
  (defparameter *sx-float-binary* '((f+ . OpFAdd) (f- . OpFSub) (f* . OpFMul) (f/ . OpFDiv)))
  (defparameter *sx-float-compare*
    '((f< . OpFOrdLessThan) (f<= . OpFOrdLessThanEqual) (f> . OpFOrdGreaterThan) (f>= . OpFOrdGreaterThanEqual)
      (f= . OpFOrdEqual)))

  (defun sx-binop (op a b)
    "the form of OP on the ids of forms A and B, both at the wider of their widths;
     when OpSRem is banned by the build's driver table, emit a - OpSDiv(a, b) * b"
    (if (and (eq op 'OpSRem) (driver-banned :spirv "OpSRem"))
        `(sx-rem-sdiv ,a ,b)
        (let ((x (gensym "A")) (y (gensym "B")) (k (gensym "K")))
          `(let* ((,x ,a) (,y ,b) (,k (sx-join ,x ,y)))
             (sx-note (isa.spirv:spv-op *present-spv* ,op (sx-type ,k) :new (sx-as ,k ,x) (sx-as ,k ,y)) ,k)))))

  (defun sx-shift (op a n)
    (let ((x (gensym "A")) (k (gensym "K")))
      `(let* ((,x ,a) (,k (sx-kind ,x)))
         (sx-note (isa.spirv:spv-op *present-spv* ,op (sx-type ,k) :new ,x ,n) ,k))))

  (defun sx-unop (op a)
    (let ((x (gensym "A")) (k (gensym "K")))
      `(let* ((,x ,a) (,k (sx-kind ,x)))
         (sx-note (isa.spirv:spv-op *present-spv* ,op (sx-type ,k) :new ,x) ,k))))

  (defun sx-compile (f)
    (cond
      ((integerp f) `(sx-const ,(if (>= f #x80000000) (- f #x100000000) f)))
      ((symbolp f) f)
      ((not (consp f)) (error "sx: ~S is not an expression" f))
      (t
       (let ((head (car f)) (args (cdr f)))
         (cond
           ((and (eq head '-) (null (cdr args))) (sx-unop 'OpSNegate (sx-compile (car args))))
           ((assoc head *sx-binary*)
            (let ((op (cdr (assoc head *sx-binary*))))
              (reduce (lambda (acc x) (sx-binop op acc (sx-compile x))) (cdr args)
                      :initial-value (sx-compile (car args)))))
           ((assoc head *sx-shift*)
            (sx-shift (cdr (assoc head *sx-shift*)) (sx-compile (first args)) (sx-compile (second args))))
           ((eq head 'lognot) (sx-unop 'OpNot (sx-compile (car args))))
           ((eq head 'ash)
            (let ((k (second args)))
              (unless (integerp k) (error "sx: (ash x k) wants a literal k, not ~S" k))
              (cond ((= k 0) (sx-compile (car args)))
                    ((> k 0) (sx-shift 'OpShiftLeftLogical (sx-compile (car args)) `(sx-const ,k)))
                    (t (sx-shift 'OpShiftRightArithmetic (sx-compile (car args)) `(sx-const ,(- k)))))))
           ((assoc head *sx-compare*)
            (let ((x (gensym "A")) (y (gensym "B")) (k (gensym "K")))
              `(let* ((,x ,(sx-compile (first args))) (,y ,(sx-compile (second args))) (,k (sx-join ,x ,y)))
                 (sx-note (isa.spirv:spv-op *present-spv* ,(cdr (assoc head *sx-compare*)) *sx-bool* :new
                                            (sx-as ,k ,x) (sx-as ,k ,y))
                          2))))
           ((member head '(and or))
            (let ((op (if (eq head 'and) 'OpLogicalAnd 'OpLogicalOr)))
              (reduce (lambda (acc x)
                        `(sx-note (isa.spirv:spv-op *present-spv* ,op *sx-bool* :new ,acc ,(sx-compile x)) 2))
                      (cdr args) :initial-value (sx-compile (car args)))))
           ((eq head 'not) `(sx-note (isa.spirv:spv-op *present-spv* OpLogicalNot *sx-bool* :new ,(sx-compile (car args))) 2))
           ((eq head 'if)
            (let ((c (gensym "C")) (x (gensym "A")) (y (gensym "B")) (k (gensym "K")))
              `(let* ((,c ,(sx-compile (first args))) (,x ,(sx-compile (second args))) (,y ,(sx-compile (third args)))
                      (,k (sx-join ,x ,y)))
                 (sx-note (isa.spirv:spv-op *present-spv* OpSelect (sx-type ,k) :new ,c (sx-as ,k ,x) (sx-as ,k ,y))
                          ,k))))
           ((member head '(min max))
            (let ((x (gensym "X")) (y (gensym "Y")) (k (gensym "K")) (a (gensym "A")) (b (gensym "B")))
              `(let* ((,x ,(sx-compile (first args))) (,y ,(sx-compile (second args))) (,k (sx-join ,x ,y))
                      (,a (sx-as ,k ,x)) (,b (sx-as ,k ,y)))
                 (sx-note (isa.spirv:spv-op *present-spv* OpSelect (sx-type ,k) :new
                                            (isa.spirv:spv-op *present-spv* ,(if (eq head 'min) 'OpSLessThan 'OpSGreaterThan)
                                                              *sx-bool* :new ,a ,b)
                                            ,a ,b)
                          ,k))))
           ((eq head 'clamp) (sx-compile `(max (min ,(first args) ,(third args)) ,(second args))))
           ((eq head 'let)
            `(let* ,(mapcar (lambda (b) (list (first b) (sx-compile (second b)))) (first args))
               ,@(butlast (cdr args))
               ,(sx-compile (car (last (cdr args))))))
           ((assoc head *sx-float-binary*)
            (let ((x (gensym "A")) (y (gensym "B")) (k (gensym "K")))
              `(let* ((,x ,(sx-compile (first args))) (,y ,(sx-compile (second args))) (,k (sx-fjoin ,x ,y)))
                 (sx-exact (sx-note (isa.spirv:spv-op *present-spv* ,(cdr (assoc head *sx-float-binary*)) (sx-type ,k) :new
                                                      (sx-as ,k ,x) (sx-as ,k ,y))
                                    ,k)
                           ,(if (eq head 'f/) 0 1)))))
           ((assoc head *sx-float-compare*)
            (let ((x (gensym "A")) (y (gensym "B")) (k (gensym "K")))
              `(let* ((,x ,(sx-compile (first args))) (,y ,(sx-compile (second args))) (,k (sx-fjoin ,x ,y)))
                 (sx-note (isa.spirv:spv-op *present-spv* ,(cdr (assoc head *sx-float-compare*)) *sx-bool* :new
                                            (sx-as ,k ,x) (sx-as ,k ,y))
                          2))))
           ((member head '(f32 f64))
            (if (or (integerp (first args)) (floatp (first args)))
                (if (eq head 'f32)
                    `(sx-constf (f32-bits (float ,(first args) 1.0)))
                    `(sx-constd (f64-bits (float ,(first args) 1.0d0))))
                `(sx-tofloat ,(if (eq head 'f32) 3 4) ,(sx-compile (first args)))))
           ((eq head 'bits-f32) `(sx-note (isa.spirv:spv-op *present-spv* OpBitcast *sx-f32* :new ,(sx-compile (first args))) 3))
           ((eq head 'fmax) `(sx-glsl2 (isa.spirv::glsl-inst FMax) ,(sx-compile (first args)) ,(sx-compile (second args))))
           ((eq head 'fabs) `(sx-glsl1 (isa.spirv::glsl-inst FAbs) ,(sx-compile (first args))))
           ((eq head 'ffloor) `(sx-glsl1 (isa.spirv::glsl-inst Floor) ,(sx-compile (first args))))
           ((eq head 'floor-i32) `(sx-floor-int 0 ,(sx-compile (first args))))
           ((eq head 'floor-i64) `(sx-floor-int 1 ,(sx-compile (first args))))
           ((eq head 'i64)
            (if (integerp (first args))
                `(sx-const64 ,(ldb (byte 64 0) (first args)))
                `(sx-as 1 ,(sx-compile (first args)))))
           ((eq head 'u64) `(sx-zext ,(sx-compile (first args))))
           ((eq head 'i32) `(sx-as 0 ,(sx-compile (first args))))
           ((eq head 'param)
            (if (keywordp (first args))
                `(sx-param (sx-const ,(or (cdr (assoc (first args) *sx-param-names*))
                                          (error "sx: no parameter ~S" (first args)))))
                `(sx-param ,(sx-compile (first args)))))
           ((eq head 'up) `(sx-up ,(sx-compile (first args))))
           ((assoc head *sx-expanders*)
            (destructuring-bind (params body) (cdr (assoc head *sx-expanders*))
              (sx-compile (sublis (mapcar #'cons params args) body))))
           ((eq head 'mem) `(sx-mem-read ,(sx-compile (first args)) ,(sx-compile (second args))))
           (t f)))))))

;; (define-sx name (args) form): a form of SX written in SX, its arguments substituted (pure forms:
;; an argument used twice is computed twice; bind it with LET first)
(defmacro define-sx (name params form)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sx-expanders* (cons '(,name ,params ,form) (remove ',name *sx-expanders* :key #'car)))
     ',name))

;; (define-sx-params :a :b ...): the parameter words' names, from word 0; (n :name) skips to N
(defmacro define-sx-params (&rest names)
  (let ((k 0) (out nil))
    (dolist (n names)
      (if (consp n)
          (progn (setq k (first n)) (push (cons (second n) k) out) (incf k))
          (progn (push (cons n k) out) (incf k))))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *sx-param-names* (append ',(nreverse out) *sx-param-names*))
       nil)))

(defmacro sx-param-index (name)
  "the word index of parameter NAME"
  (or (cdr (assoc name *sx-param-names*)) (error "no shader parameter ~S" name)))

(defmacro sx (form)
  "the SPIR-V for the integer expression FORM (see the header) -> its id"
  (sx-compile form))

(defconstant +sx-consts+ 4096)
(declaim (type (simple-array (unsigned-byte 32) (4096)) *sx-cval* *sx-cid*))
(defvar *sx-cval* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-cid* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)) ; 0: free

(defun sx-const (v)
  "an i32 constant: one id a value in a module (a table of the module's constants, open addressing), so a
   large shader's types section holds each value once"
  (declare (type s32 v))
  (let* ((u (wrap 32 v)) (i (logand (wrap 32 (* u #x9E3779B1)) (- +sx-consts+ 1))) (n 0))
    (declare (type u32 u i n))
    (loop
      (cond ((= (aref *sx-cid* i) 0)
             (let ((id (isa.spirv:spv-op *present-spv* OpConstant *sx-i32* :new u)))
               (setf (aref *sx-cval* i) u (aref *sx-cid* i) id)
               (return id)))
            ((= (aref *sx-cval* i) u) (return (aref *sx-cid* i)))
            ((= n +sx-consts+)
             ;; the table full: a constant of its own
             (return (isa.spirv:spv-op *present-spv* OpConstant *sx-i32* :new u)))
            (t (setq i (logand (+ i 1) (- +sx-consts+ 1)) n (+ n 1)))))))

;;; ---- widths ------------------------------------------------------------------------------------

(defun sx-incomplete (why)
  "leave the module incomplete (SPV-FINISH gives 0: no pipeline), saying WHY the first time"
  (declare (type u8 why))
  (setf (isa.spirv::spvm-overflow *present-spv*) 1)
  (when (= *sx-said* 0)
    (setq *sx-said* 1)
    (host-write-string
     (case why
       (0 "present: a shader asked for 64-bit integers, which this device does not take (no shaderInt64): not built")
       (1 "present: a shader has more ids than sx's width table holds (65536): not built")
       (2 "present: a shader changes words of a 16-bit memory atomically, which Vulkan does only on 32-bit texels: not built")
       (3 "present: a shader asked for 64-bit floats, which this device does not take (no shaderFloat64): not built")
       (t "present: a shader mixes an integer and a float with no conversion between them: not built")))
    (host-newline))
  nil)

(defun sx-note (id kind)
  "ID is of width KIND (0 i32, 1 i64, 2 bool) -> ID"
  (declare (type u32 id) (type u8 kind))
  (if (< id +sx-kinds+)
      (setf (aref *sx-kinds* id) kind)
      (sx-incomplete 1))
  id)

(defun sx-kind (id)
  "the width of ID: 0 i32 (any id SX did not make), 1 i64, 2 bool"
  (declare (type u32 id))
  (if (< id +sx-kinds+) (aref *sx-kinds* id) 0))

(defun sx-join (a b)
  "the width of an operation on ids A and B: bool when both are, i64 when either is, else i32; for two
   floats (a select) the wider float"
  (declare (type u32 a b))
  (let ((ka (sx-kind a)) (kb (sx-kind b)))
    (cond ((and (= ka 2) (= kb 2)) 2)
          ((and (>= ka 3) (>= kb 3)) (if (or (= ka 4) (= kb 4)) 4 3))
          ((or (= ka 1) (= kb 1)) 1)
          (t 0))))

(defun sx-i64-type ()
  "the i64 type, declared (with the Int64 capability) at its first use -> its id, 0 without shaderInt64"
  (when (= *sx-i64* 0)
    (if (= (host-vkp-shader-int64) 0)
        (sx-incomplete 0)
        (let ((m *present-spv*))
          (isa.spirv:spv-op m OpCapability 'Int64)
          (setq *sx-i64* (isa.spirv:spv-op m OpTypeInt :new 64 1)
                *sx-u64* (isa.spirv:spv-op m OpTypeInt :new 64 0)))))
  *sx-i64*)

(defun sx-type (kind)
  "the type id of width KIND (0 i32, 1 i64, 2 bool, 3 f32, 4 f64, 5 u32)"
  (declare (type u8 kind))
  (case kind (1 (sx-i64-type)) (2 *sx-bool*) (3 *sx-f32*) (4 (sx-f64-type)) (5 *sx-u32*) (t *sx-i32*)))

(defun sx-as (kind id)
  "ID at width KIND (0 i32, 1 i64): an i32 sign-extended, an i64's low 32 bits; a bool as it is"
  (declare (type u8 kind) (type u32 id))
  (let ((k (sx-kind id)))
    (cond ((or (= k kind) (= k 2) (= kind 2)) id)
          ((or (>= k 3) (>= kind 3))
           (if (and (>= k 3) (>= kind 3))
               (sx-tofloat kind id)
               (progn (sx-incomplete 4) id)))
          ((= kind 1) (sx-note (isa.spirv:spv-op *present-spv* OpSConvert (sx-i64-type) :new id) 1))
          (t (sx-note (isa.spirv:spv-op *present-spv* OpSConvert *sx-i32* :new id) 0)))))

(defmacro sx-op-banned-p (name)
  "t if SPIR-V instruction NAME is banned by the build's driver table, a compile-time constant"
  (and (driver-banned :spirv name) t))

(defun sx-rem-sdiv (a b)
  "signed remainder a - OpSDiv(a, b) * b at the wider width of A and B (when OpSRem is banned)"
  (declare (type u32 a b))
  (let* ((k (sx-join a b)) (ty (sx-type k))
         (sa (sx-as k a)) (sb (sx-as k b))
         (q (isa.spirv:spv-op *present-spv* OpSDiv ty :new sa sb))
         (p (isa.spirv:spv-op *present-spv* OpIMul ty :new q sb)))
    (sx-note (isa.spirv:spv-op *present-spv* OpISub ty :new sa p) k)))

(defun sx-const64 (v)
  "an i64 constant of the 64 bits V"
  (declare (type u64 v))
  (sx-note (isa.spirv:spv-op *present-spv* OpConstant (sx-i64-type) :new (:u64 v)) 1))

(defun sx-f64-type ()
  "the f64 type, declared (with the Float64 capability) at its first use -> its id, 0 without shaderFloat64"
  (when (= *sx-f64* 0)
    (if (= (host-vkp-shader-float64) 0)
        (sx-incomplete 3)
        (progn (isa.spirv:spv-op *present-spv* OpCapability 'Float64)
               (setq *sx-f64* (isa.spirv:spv-op *present-spv* OpTypeFloat :new 64)))))
  *sx-f64*)

(defun sx-float-p (id) (declare (type u32 id)) (>= (sx-kind id) 3))

(defun sx-fjoin (a b)
  "the width of a float operation on A and B: f64 when either is, else f32; an integer among them leaves the
   module incomplete"
  (declare (type u32 a b))
  (unless (and (sx-float-p a) (sx-float-p b))
    (sx-incomplete 4))
  (if (or (= (sx-kind a) 4) (= (sx-kind b) 4)) 4 3))

(defun sx-exact (id contract)
  "ID, decorated NoContraction unless CONTRACT is 0 (a float + - * that rounds once, as the CPU's)"
  (declare (type u32 id contract))
  (unless (= contract 0)
    (isa.spirv:spv-op *present-spv* OpDecorate id 'NoContraction))
  id)

(defun sx-constf (bits)
  "an f32 constant of the 32 bits BITS"
  (declare (type u32 bits))
  (sx-note (isa.spirv:spv-op *present-spv* OpConstant *sx-f32* :new bits) 3))

(defun sx-constd (bits)
  "an f64 constant of the 64 bits BITS"
  (declare (type u64 bits))
  (sx-note (isa.spirv:spv-op *present-spv* OpConstant (sx-f64-type) :new (:u64 bits)) 4))

(defun sx-tofloat (kind id)
  "ID as the float of width KIND (3 f32, 4 f64): an integer converted (signed), a float widened or narrowed"
  (declare (type u8 kind) (type u32 id))
  (let ((k (sx-kind id)) (ty (if (= kind 4) (sx-f64-type) *sx-f32*)))
    (cond ((= k kind) id)
          ((>= k 3) (sx-note (isa.spirv:spv-op *present-spv* OpFConvert ty :new id) kind))
          (t (sx-note (isa.spirv:spv-op *present-spv* OpConvertSToF ty :new id) kind)))))

(defun sx-glsl ()
  "the GLSL.std.450 import, made at its first use"
  (when (= *sx-glsl* 0)
    (setq *sx-glsl* (isa.spirv:spv-op *present-spv* OpExtInstImport :new "GLSL.std.450")))
  *sx-glsl*)

(defun sx-glsl1 (inst x)
  "GLSL.std.450's INST of the float X"
  (declare (type u32 inst x))
  (let ((k (sx-kind x)))
    (unless (>= k 3) (sx-incomplete 4))
    (sx-note (isa.spirv:spv-op *present-spv* OpExtInst (sx-type k) :new (sx-glsl) inst x) k)))

(defun sx-glsl2 (inst a b)
  "GLSL.std.450's INST of the floats A and B"
  (declare (type u32 inst a b))
  (let ((k (sx-fjoin a b)))
    (sx-note (isa.spirv:spv-op *present-spv* OpExtInst (sx-type k) :new (sx-glsl) inst (sx-as k a) (sx-as k b)) k)))

(defun sx-floor-int (wide x)
  "the floor of the float X as an i32 (WIDE 0) or an i64 (1)"
  (declare (type u8 wide) (type u32 x))
  (let ((f (sx-glsl1 (isa.spirv::glsl-inst Floor) x)))
    (if (= wide 1)
        (sx-note (isa.spirv:spv-op *present-spv* OpConvertFToS (sx-i64-type) :new f) 1)
        (sx-note (isa.spirv:spv-op *present-spv* OpConvertFToS *sx-i32* :new f) 0))))

(defun sx-zext (id)
  "the i32 ID zero-extended to an i64 (an i64 as it is)"
  (declare (type u32 id))
  (if (= (sx-kind id) 1)
      id
      (let ((t64 (sx-i64-type)))
        (sx-note (isa.spirv:spv-op *present-spv* OpBitcast t64 :new
                                   (isa.spirv:spv-op *present-spv* OpUConvert *sx-u64* :new
                                                     (isa.spirv:spv-op *present-spv* OpBitcast *sx-u32* :new id)))
                 1))))

;;; ---- bulk data: the upload chunk (binding 3) ----------------------------------------------------

(defun sx-up (k)
  "word K (an i32 id) of the upload chunk the dispatch's parameters lie in, as an i32"
  (declare (type u32 k))
  (when (= *sx-up* 0)
    (let* ((m *present-spv*)
           (rt (isa.spirv:spv-op m OpTypeRuntimeArray :new *sx-i32*))
           (st (isa.spirv:spv-op m OpTypeStruct :new rt))
           (pst (isa.spirv:spv-op m OpTypePointer :new 'Uniform st)))
      (setq *sx-up* (isa.spirv:spv-op-in m :types OpVariable pst :new 'Uniform))
      (isa.spirv:spv-op m OpDecorate rt 'ArrayStride 4)
      (isa.spirv:spv-op m OpMemberDecorate st 0 'Offset 0)
      (isa.spirv:spv-op m OpDecorate st 'BufferBlock)
      (isa.spirv:spv-op m OpDecorate *sx-up* 'NonWritable)
      (isa.spirv:spv-op m OpDecorate *sx-up* 'DescriptorSet 0)
      (isa.spirv:spv-op m OpDecorate *sx-up* 'Binding 3)))
  (isa.spirv:spv-op *present-spv* OpLoad *sx-i32* :new
                    (isa.spirv:spv-op *present-spv* OpAccessChain *sx-p-param* :new *sx-up* (sx-const 0) k)))

(defun sx-param (k)
  "word K (an i32 id) of the dispatch's parameters"
  (declare (type u32 k))
  (isa.spirv:spv-op *present-spv* OpLoad *sx-i32* :new
                    (isa.spirv:spv-op *present-spv* OpAccessChain *sx-p-param* :new *sx-params* (sx-const 0) k)))

(defun sx-mem-read (x y)
  "the texel at (X, Y) of the memory, both wrapped to its size, as an i32 (its bits)"
  (declare (type u32 x y))
  (let* ((xx (sx (logand x (sx-const (- *sx-mem-w* 1))))) (yy (sx (logand y (sx-const (- *sx-mem-h* 1)))))
         (c (isa.spirv:spv-op *present-spv* OpCompositeConstruct *sx-v2i* :new xx yy))
         (v (isa.spirv:spv-op *present-spv* OpImageRead *sx-v4u* :new *sx-mem-image* c)))
    (isa.spirv:spv-op *present-spv* OpBitcast *sx-i32* :new
                      (isa.spirv:spv-op *present-spv* OpCompositeExtract *sx-u32* :new v 0))))

(defun sx-mem-write (x y v)
  "the texel V at (X, Y) of the memory (in range)"
  (declare (type u32 x y v))
  (let* ((c (isa.spirv:spv-op *present-spv* OpCompositeConstruct *sx-v2i* :new x y))
         (u (isa.spirv:spv-op *present-spv* OpBitcast *sx-u32* :new v))
         (texel (isa.spirv:spv-op *present-spv* OpCompositeConstruct *sx-v4u* :new u u u u)))
    (isa.spirv:spv-op *present-spv* OpImageWrite *sx-mem-image* c texel)
    nil))

(defun sx-texel-pointer (x y)
  "a pointer to the word at (X, Y) of a 32-bit memory (in range), for an atomic"
  (declare (type u32 x y))
  (let ((m *present-spv*))
    (when (= *sx-p-texel* 0)
      (setq *sx-p-texel* (isa.spirv:spv-op m OpTypePointer :new 'Image *sx-u32*)))
    (when (/= *sx-mem-bits* 32)
      (sx-incomplete 2))
    (isa.spirv:spv-op m OpImageTexelPointer *sx-p-texel* :new *sx-mem*
                      (isa.spirv:spv-op m OpCompositeConstruct *sx-v2i* :new x y) (sx-const 0))))

(defun sx-mem-and (x y v)
  "the word at (X, Y) of a 32-bit memory (in range) ANDed with V, atomically"
  (declare (type u32 x y v))
  (let ((p (sx-texel-pointer x y)))
    ;; scope Device (1), semantics Relaxed (0): the dispatch's barrier orders it with what follows
    (isa.spirv:spv-op *present-spv* OpAtomicAnd *sx-u32* :new p (sx-const 1) (sx-const 0)
                      (isa.spirv:spv-op *present-spv* OpBitcast *sx-u32* :new v))
    nil))

(defun sx-mem-or (x y v)
  "the word at (X, Y) of a 32-bit memory (in range) ORed with V, atomically"
  (declare (type u32 x y v))
  (let ((p (sx-texel-pointer x y)))
    (isa.spirv:spv-op *present-spv* OpAtomicOr *sx-u32* :new p (sx-const 1) (sx-const 0)
                      (isa.spirv:spv-op *present-spv* OpBitcast *sx-u32* :new v))
    nil))

(defun sx-out-write (x y r g b)
  "the output picture's pixel (X, Y): 8-bit channels R G B, opaque"
  (declare (type u32 x y r g b))
  (let* ((c (isa.spirv:spv-op *present-spv* OpCompositeConstruct *sx-v2i* :new x y))
         (k (isa.spirv:spv-op *present-spv* OpConstant *sx-f32* :new (f32-bits (/ 1.0 255.0))))
         (one (isa.spirv:spv-op *present-spv* OpConstant *sx-f32* :new (f32-bits 1.0)))
         (fr (isa.spirv:spv-op *present-spv* OpFMul *sx-f32* :new
                               (isa.spirv:spv-op *present-spv* OpConvertSToF *sx-f32* :new r) k))
         (fg (isa.spirv:spv-op *present-spv* OpFMul *sx-f32* :new
                               (isa.spirv:spv-op *present-spv* OpConvertSToF *sx-f32* :new g) k))
         (fb (isa.spirv:spv-op *present-spv* OpFMul *sx-f32* :new
                               (isa.spirv:spv-op *present-spv* OpConvertSToF *sx-f32* :new b) k))
         (texel (isa.spirv:spv-op *present-spv* OpCompositeConstruct *sx-v4f* :new fr fg fb one)))
    (isa.spirv:spv-op *present-spv* OpImageWrite (isa.spirv:spv-op *present-spv* OpLoad *sx-out-type* :new *sx-out*)
                      c texel)
    nil))

(defun sx-gid (k)
  "component K (0 x, 1 y) of the invocation's global id, as an i32"
  (declare (type u32 k))
  (isa.spirv:spv-op *present-spv* OpBitcast *sx-i32* :new
                    (isa.spirv:spv-op *present-spv* OpCompositeExtract *sx-u32* :new
                                      (isa.spirv:spv-op *present-spv* OpLoad *sx-v3u* :new *sx-gid*) k)))

(defun sx-begin ()
  "a compute shader's module: types, the three bindings (binding 3, the upload chunk, at its first use),
   the entry, its first block -> the function's id (for SX-END)"
  (let ((m *present-spv*))
    (present-spv-clear m)
    (sx-reset-tables)
    (isa.spirv:spv-op m OpCapability 'Shader)
    (isa.spirv:spv-op m OpCapability 'StorageImageExtendedFormats)
    (isa.spirv:spv-op m OpMemoryModel 'Logical 'GLSL450)
    (let ((main (isa.spirv::spv-id m)))
      (setq *sx-void* (isa.spirv:spv-op m OpTypeVoid :new)
            *sx-i32* (isa.spirv:spv-op m OpTypeInt :new 32 1)
            *sx-u32* (isa.spirv:spv-op m OpTypeInt :new 32 0)
            *sx-bool* (isa.spirv:spv-op m OpTypeBool :new)
            *sx-f32* (isa.spirv:spv-op m OpTypeFloat :new 32))
      (setq *sx-v2i* (isa.spirv:spv-op m OpTypeVector :new *sx-i32* 2)
            *sx-v3u* (isa.spirv:spv-op m OpTypeVector :new *sx-u32* 3)
            *sx-v4u* (isa.spirv:spv-op m OpTypeVector :new *sx-u32* 4)
            *sx-v4f* (isa.spirv:spv-op m OpTypeVector :new *sx-f32* 4))
      (let* ((fn (isa.spirv:spv-op m OpTypeFunction :new *sx-void*))
             (rt (isa.spirv:spv-op m OpTypeRuntimeArray :new *sx-i32*))
             (st (isa.spirv:spv-op m OpTypeStruct :new rt))
             (pst (isa.spirv:spv-op m OpTypePointer :new 'Uniform st))
             (pgid (isa.spirv:spv-op m OpTypePointer :new 'Input *sx-v3u*)))
        (setq *sx-p-param* (isa.spirv:spv-op m OpTypePointer :new 'Uniform *sx-i32*)
              *sx-mem-type* (if (= *sx-mem-bits* 32)
                                (isa.spirv:spv-op m OpTypeImage :new *sx-u32* (isa.spirv::spv-enum Dim "2D") 0 0 0 2 'R32ui)
                                (isa.spirv:spv-op m OpTypeImage :new *sx-u32* (isa.spirv::spv-enum Dim "2D") 0 0 0 2 'R16ui))
              *sx-out-type* (isa.spirv:spv-op m OpTypeImage :new *sx-f32* (isa.spirv::spv-enum Dim "2D") 0 0 0 2 'Rgba8))
        (let ((pmem (isa.spirv:spv-op m OpTypePointer :new 'UniformConstant *sx-mem-type*))
              (pout (isa.spirv:spv-op m OpTypePointer :new 'UniformConstant *sx-out-type*)))
          (setq *sx-params* (isa.spirv:spv-op-in m :types OpVariable pst :new 'Uniform)
                *sx-mem* (isa.spirv:spv-op-in m :types OpVariable pmem :new 'UniformConstant)
                *sx-out* (isa.spirv:spv-op-in m :types OpVariable pout :new 'UniformConstant)
                *sx-gid* (isa.spirv:spv-op-in m :types OpVariable pgid :new 'Input)))
        (isa.spirv:spv-op m OpDecorate rt 'ArrayStride 4)
        (isa.spirv:spv-op m OpMemberDecorate st 0 'Offset 0)
        (isa.spirv:spv-op m OpDecorate st 'BufferBlock)
        (isa.spirv:spv-op m OpDecorate *sx-mem* 'DescriptorSet 0)
        (isa.spirv:spv-op m OpDecorate *sx-mem* 'Binding 0)
        (isa.spirv:spv-op m OpDecorate *sx-params* 'DescriptorSet 0)
        (isa.spirv:spv-op m OpDecorate *sx-params* 'Binding 1)
        (isa.spirv:spv-op m OpDecorate *sx-out* 'DescriptorSet 0)
        (isa.spirv:spv-op m OpDecorate *sx-out* 'Binding 2)
        (isa.spirv:spv-op m OpDecorate *sx-gid* 'BuiltIn 'GlobalInvocationId)
        (isa.spirv:spv-op m OpEntryPoint 'GLCompute main "main" *sx-gid*)
        (isa.spirv:spv-op m OpExecutionMode main 'LocalSize 8 8 1)
        (isa.spirv:spv-op m OpFunction *sx-void* main 'None fn)
        (isa.spirv:spv-op m OpLabel :new)
        (setq *sx-mem-image* (isa.spirv:spv-op m OpLoad *sx-mem-type* :new *sx-mem*)))
      main)))

(defun sx-when-begin (cond)
  "the instructions that follow run only where COND (a bool id) holds, until SX-WHEN-END -> its merge label"
  (declare (type u32 cond))
  (let* ((m *present-spv*) (then (isa.spirv::spv-id m)) (merge (isa.spirv::spv-id m)))
    (isa.spirv:spv-op m OpSelectionMerge merge 'None)
    (isa.spirv:spv-op m OpBranchConditional cond then merge)
    (isa.spirv:spv-op m OpLabel then)
    merge))

(defun sx-when-end (merge)
  (declare (type u32 merge))
  (isa.spirv:spv-op *present-spv* OpBranch merge)
  (isa.spirv:spv-op *present-spv* OpLabel merge)
  nil)

(defun sx-end ()
  "the end of the shader's function"
  (isa.spirv:spv-op *present-spv* OpReturn)
  (isa.spirv:spv-op *present-spv* OpFunctionEnd)
  nil)

;;; ---- typed codec functions, arrays, control flow and lowering into SX ---------------------------

(declaim (type (simple-array (unsigned-byte 32) (4096)) *sx-ucval* *sx-ucid*)
         (type (simple-array (unsigned-byte 32) (64)) *sx-if-else* *sx-if-merge* *sx-if-term*
                *sx-loop-hdr* *sx-loop-cond* *sx-loop-body* *sx-loop-cont* *sx-loop-merge*
                *sx-codec-fn-ids* *sx-codec-var-ids* *sx-arr-tys* *sx-arr-ptrs* *sx-arr-lens* *sx-arr-kinds*
                *sx-fty-ret* *sx-fty-n* *sx-fty-id*)
         (type (simple-array (unsigned-byte 32) (256)) *sx-ccomp-tmp*)
         (type (simple-array (unsigned-byte 32) (512)) *sx-fty-params*))
(defvar *sx-ucval* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-ucid* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-if-else* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-if-merge* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-if-term* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-loop-hdr* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-loop-cond* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-loop-body* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-loop-cont* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-loop-merge* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-codec-fn-ids* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-codec-var-ids* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-arr-tys* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-arr-ptrs* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-arr-lens* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-arr-kinds* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-fty-ret* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-fty-n* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-fty-id* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-fty-params* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sx-ccomp-tmp* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(declaim (type u32 *sx-fty-cnt*))
(defparameter *sx-fty-cnt* 0)

(defun sx-reset-tables ()
  "clear module-scoped constant, width, type, control-flow, and codec-function tables"
  (dotimes (i +sx-kinds+) (setf (aref *sx-kinds* i) 0))
  (dotimes (i +sx-consts+)
    (setf (aref *sx-cid* i) 0 (aref *sx-ucid* i) 0))
  (dotimes (i 64)
    (setf (aref *sx-codec-fn-ids* i) 0 (aref *sx-codec-var-ids* i) 0))
  (setq *sx-i64* 0 *sx-u64* 0 *sx-up* 0 *sx-p-texel* 0 *sx-f32* 0 *sx-f64* 0 *sx-glsl* 0
        *sx-main-fn-ty* 0 *sx-p-fn-i32* 0 *sx-p-fn-u32* 0 *sx-p-fn-bool* 0
        *sx-p-priv-i32* 0 *sx-p-priv-u32* 0 *sx-terminated* 0 *sx-if-top* 0 *sx-loop-top* 0
        *sx-arr-n* 0 *sx-fty-cnt* 0)
  nil)

(defun sx-fn-type-find (rty n)
  "cached OpTypeFunction id for RTY and N params in *SX-FTY-TMP* -> id, or 0 if not yet emitted"
  (declare (type u32 rty n))
  (dotimes (i *sx-fty-cnt*)
    (when (and (= (aref *sx-fty-ret* i) rty) (= (aref *sx-fty-n* i) n))
      (let ((ok 1))
        (declare (type u32 ok))
        (dotimes (k n)
          (unless (= (aref *sx-fty-params* (+ (* i 8) k)) (aref *sx-ccomp-tmp* k))
            (setq ok 0)))
        (when (= ok 1)
          (return-from sx-fn-type-find (aref *sx-fty-id* i))))))
  (let* ((m *present-spv*)
         (tid (isa.spirv::spv-id m))
         (at (isa.spirv:spv-open m :types OpTypeFunction)))
    (declare (type u32 tid at))
    (isa.spirv::spv-put m :types tid)
    (isa.spirv::spv-put m :types rty)
    (dotimes (k n) (isa.spirv::spv-put m :types (aref *sx-ccomp-tmp* k)))
    (isa.spirv:spv-close m :types at)
    (let ((i *sx-fty-cnt*))
      (declare (type u32 i))
      (setf (aref *sx-fty-ret* i) rty (aref *sx-fty-n* i) n (aref *sx-fty-id* i) tid
            *sx-fty-cnt* (+ i 1))
      (dotimes (k n) (setf (aref *sx-fty-params* (+ (* i 8) k)) (aref *sx-ccomp-tmp* k))))
    tid))

(defun sx-f32-type ()
  (when (= *sx-f32* 0)
    (setq *sx-f32* (isa.spirv:spv-op *present-spv* OpTypeFloat :new 32)))
  *sx-f32*)

(defun sx-uconst (v)
  "a u32 constant id for V (low 32 bits), cached in *SX-UCID* and noted with kind 5"
  (declare (type u32 v))
  (let* ((u (wrap 32 v)) (i (logand (wrap 32 (* u #x9E3779B1)) (- +sx-consts+ 1))) (n 0))
    (declare (type u32 u i n))
    (loop
      (cond ((= (aref *sx-ucid* i) 0)
             (let ((id (sx-note (isa.spirv:spv-op *present-spv* OpConstant *sx-u32* :new u) 5)))
               (setf (aref *sx-ucval* i) u (aref *sx-ucid* i) id)
               (return id)))
            ((= (aref *sx-ucval* i) u) (return (aref *sx-ucid* i)))
            ((= n +sx-consts+)
             (return (sx-note (isa.spirv:spv-op *present-spv* OpConstant *sx-u32* :new u) 5)))
            (t (setq i (logand (+ i 1) (- +sx-consts+ 1)) n (+ n 1)))))))

(defun sx-cast (kind id)
  "convert ID to KIND (0 i32 or 5 u32) via OpBitcast when needed"
  (declare (type u8 kind) (type u32 id))
  (let ((k (sx-kind id)))
    (cond ((= k kind) id)
          ((or (= kind 2) (= k 2)) id)
          (t (sx-note (isa.spirv:spv-op *present-spv* OpBitcast (sx-type kind) :new id) kind)))))

(defun sx-fn-ptr (kind)
  (declare (type u8 kind))
  (cond ((= kind 5)
         (when (= *sx-p-fn-u32* 0)
           (setq *sx-p-fn-u32* (isa.spirv:spv-op *present-spv* OpTypePointer :new 'Function *sx-u32*)))
         *sx-p-fn-u32*)
        ((= kind 2)
         (when (= *sx-p-fn-bool* 0)
           (setq *sx-p-fn-bool* (isa.spirv:spv-op *present-spv* OpTypePointer :new 'Function *sx-bool*)))
         *sx-p-fn-bool*)
        (t
         (when (= *sx-p-fn-i32* 0)
           (setq *sx-p-fn-i32* (isa.spirv:spv-op *present-spv* OpTypePointer :new 'Function *sx-i32*)))
         *sx-p-fn-i32*)))

(defun sx-priv-ptr (kind)
  (declare (type u8 kind))
  (cond ((= kind 5)
         (when (= *sx-p-priv-u32* 0)
           (setq *sx-p-priv-u32* (isa.spirv:spv-op *present-spv* OpTypePointer :new 'Private *sx-u32*)))
         *sx-p-priv-u32*)
        (t
         (when (= *sx-p-priv-i32* 0)
           (setq *sx-p-priv-i32* (isa.spirv:spv-op *present-spv* OpTypePointer :new 'Private *sx-i32*)))
         *sx-p-priv-i32*)))

(defun sx-arr-ensure (kind len)
  "index in *SX-ARR-* for Private array type (KIND, LEN)"
  (declare (type u8 kind) (type u32 len))
  (dotimes (i *sx-arr-n*)
    (when (and (= (aref *sx-arr-kinds* i) kind) (= (aref *sx-arr-lens* i) len))
      (return-from sx-arr-ensure i)))
  (let* ((i *sx-arr-n*)
         (m *present-spv*)
         (arr-ty (isa.spirv:spv-op m OpTypeArray :new (sx-type kind) (sx-uconst len)))
         (ptr-ty (isa.spirv:spv-op m OpTypePointer :new 'Private arr-ty)))
    (declare (type u32 i arr-ty ptr-ty))
    (setf (aref *sx-arr-kinds* i) kind (aref *sx-arr-lens* i) len
          (aref *sx-arr-tys* i) arr-ty (aref *sx-arr-ptrs* i) ptr-ty
          *sx-arr-n* (+ i 1))
    i))

(defun sx-arr-type (kind len) (declare (type u8 kind) (type u32 len)) (aref *sx-arr-tys* (sx-arr-ensure kind len)))
(defun sx-arr-ptr (kind len) (declare (type u8 kind) (type u32 len)) (aref *sx-arr-ptrs* (sx-arr-ensure kind len)))

(defun sx-alloca (kind)
  (declare (type u8 kind))
  (isa.spirv:spv-op-in *present-spv* :code OpVariable (sx-fn-ptr kind) :new 'Function))

(defun sx-load (kind ptr)
  (declare (type u8 kind) (type u32 ptr))
  (sx-note (isa.spirv:spv-op *present-spv* OpLoad (sx-type kind) :new ptr) kind))

(defun sx-store (ptr kind val)
  (declare (type u32 ptr val) (type u8 kind))
  (isa.spirv:spv-op *present-spv* OpStore ptr (sx-cast kind val))
  0)

(defun sx-priv-zero (kind len)
  (declare (type u8 kind) (type u32 len))
  (let* ((m *present-spv*)
         (arr-ty (sx-arr-type kind len))
         (ptr-ty (sx-arr-ptr kind len))
         (null-id (isa.spirv:spv-op m OpConstantNull arr-ty :new)))
    (declare (type u32 arr-ty ptr-ty null-id))
    (isa.spirv:spv-op-in m :types OpVariable ptr-ty :new 'Private null-id)))

(defun sx-aref (arr-var kind idx)
  (declare (type u32 arr-var idx) (type u8 kind))
  (let* ((m *present-spv*)
         (ptr (isa.spirv:spv-op m OpAccessChain (sx-priv-ptr kind) :new arr-var (sx-cast 5 idx))))
    (declare (type u32 ptr))
    (sx-note (isa.spirv:spv-op m OpLoad (sx-type kind) :new ptr) kind)))

(defun sx-aset (arr-var kind idx val)
  (declare (type u32 arr-var idx val) (type u8 kind))
  (let* ((m *present-spv*)
         (ptr (isa.spirv:spv-op m OpAccessChain (sx-priv-ptr kind) :new arr-var (sx-cast 5 idx))))
    (declare (type u32 ptr))
    (isa.spirv:spv-op m OpStore ptr (sx-cast kind val))
    val))

(defun sx-ctl-if (cond)
  (declare (type u32 cond))
  (let* ((m *present-spv*)
         (i *sx-if-top*)
         (then (isa.spirv::spv-id m))
         (else (isa.spirv::spv-id m))
         (merge (isa.spirv::spv-id m)))
    (declare (type u32 i then else merge))
    (setf (aref *sx-if-else* i) else (aref *sx-if-merge* i) merge (aref *sx-if-term* i) 0
          *sx-if-top* (+ i 1))
    (isa.spirv:spv-op m OpSelectionMerge merge 'None)
    (isa.spirv:spv-op m OpBranchConditional cond then else)
    (isa.spirv:spv-op m OpLabel then)
    (setq *sx-terminated* 0)))

(defun sx-ctl-else ()
  (let* ((m *present-spv*)
         (i (- *sx-if-top* 1))
         (else (aref *sx-if-else* i))
         (merge (aref *sx-if-merge* i)))
    (declare (type u32 i else merge))
    (setf (aref *sx-if-term* i) *sx-terminated*)
    (when (= *sx-terminated* 0) (isa.spirv:spv-op m OpBranch merge))
    (isa.spirv:spv-op m OpLabel else)
    (setq *sx-terminated* 0)))

(defun sx-ctl-end ()
  (let* ((m *present-spv*)
         (i (- *sx-if-top* 1))
         (merge (aref *sx-if-merge* i))
         (then-term (aref *sx-if-term* i))
         (else-term *sx-terminated*))
    (declare (type u32 i merge then-term else-term))
    (setq *sx-if-top* i)
    (when (= else-term 0) (isa.spirv:spv-op m OpBranch merge))
    (isa.spirv:spv-op m OpLabel merge)
    (cond ((and (= then-term 1) (= else-term 1))
           (isa.spirv:spv-op m OpUnreachable)
           (setq *sx-terminated* 1))
          (t (setq *sx-terminated* 0)))))

(defun sx-loop-enter ()
  (let* ((m *present-spv*)
         (i *sx-loop-top*)
         (hdr (isa.spirv::spv-id m))
         (cond (isa.spirv::spv-id m))
         (body (isa.spirv::spv-id m))
         (cont (isa.spirv::spv-id m))
         (merge (isa.spirv::spv-id m)))
    (declare (type u32 i hdr cond body cont merge))
    (setf (aref *sx-loop-hdr* i) hdr (aref *sx-loop-cond* i) cond (aref *sx-loop-body* i) body
          (aref *sx-loop-cont* i) cont (aref *sx-loop-merge* i) merge *sx-loop-top* (+ i 1))
    (when (= *sx-terminated* 0) (isa.spirv:spv-op m OpBranch hdr))
    (isa.spirv:spv-op m OpLabel hdr)
    (isa.spirv:spv-op m OpLoopMerge merge cont 'None)
    (isa.spirv:spv-op m OpBranch cond)
    (isa.spirv:spv-op m OpLabel cond)
    (setq *sx-terminated* 0)))

(defun sx-loop-cond (test)
  (declare (type u32 test))
  (let* ((m *present-spv*)
         (i (- *sx-loop-top* 1))
         (body (aref *sx-loop-body* i))
         (merge (aref *sx-loop-merge* i)))
    (declare (type u32 i body merge))
    (when (= *sx-terminated* 0) (isa.spirv:spv-op m OpBranchConditional test body merge))
    (isa.spirv:spv-op m OpLabel body)
    (setq *sx-terminated* 0)))

(defun sx-loop-cont ()
  (let* ((m *present-spv*)
         (i (- *sx-loop-top* 1))
         (cont (aref *sx-loop-cont* i)))
    (declare (type u32 i cont))
    (when (= *sx-terminated* 0) (isa.spirv:spv-op m OpBranch cont))
    (isa.spirv:spv-op m OpLabel cont)
    (setq *sx-terminated* 0)))

(defun sx-loop-exit ()
  (let* ((m *present-spv*)
         (i (- *sx-loop-top* 1))
         (hdr (aref *sx-loop-hdr* i))
         (merge (aref *sx-loop-merge* i)))
    (declare (type u32 i hdr merge))
    (setq *sx-loop-top* i)
    (when (= *sx-terminated* 0) (isa.spirv:spv-op m OpBranch hdr))
    (isa.spirv:spv-op m OpLabel merge)
    (setq *sx-terminated* 0)))

(defun sx-loop-break ()
  (let ((i (- *sx-loop-top* 1)))
    (declare (type u32 i))
    (when (= *sx-terminated* 0)
      (isa.spirv:spv-op *present-spv* OpBranch (aref *sx-loop-merge* i))
      (setq *sx-terminated* 1)))
  0)

(defun sx-ret-val (kind val)
  (declare (type u8 kind) (type u32 val))
  (when (= *sx-terminated* 0)
    (isa.spirv:spv-op *present-spv* OpReturnValue (sx-cast kind val))
    (setq *sx-terminated* 1))
  0)

(defun sx-ret-void ()
  (when (= *sx-terminated* 0)
    (isa.spirv:spv-op *present-spv* OpReturn)
    (setq *sx-terminated* 1))
  0)

(defun sx-udiv (a b)
  (declare (type u32 a b))
  (sx-note (isa.spirv:spv-op *present-spv* OpUDiv *sx-u32* :new (sx-cast 5 a) (sx-cast 5 b)) 5))

(defun sx-umod (a b)
  (declare (type u32 a b))
  (sx-note (isa.spirv:spv-op *present-spv* OpUMod *sx-u32* :new (sx-cast 5 a) (sx-cast 5 b)) 5))

(defun sx-bitcount (a)
  (declare (type u32 a))
  (sx-note (isa.spirv:spv-op *present-spv* OpBitCount *sx-u32* :new (sx-cast 5 a)) 5))

(defun sx-ctz (w a)
  (declare (type u32 w a))
  (let* ((m *present-spv*) (ua (sx-cast 5 a))
         (v (isa.spirv:spv-op m OpExtInst *sx-u32* :new (sx-glsl) (isa.spirv::glsl-inst FindILsb) ua))
         (z (isa.spirv:spv-op m OpIEqual *sx-bool* :new ua (sx-uconst 0))))
    (declare (type u32 ua v z))
    (sx-note (isa.spirv:spv-op m OpSelect *sx-u32* :new z (sx-uconst w) v) 5)))

(defun sx-intlen (a)
  (declare (type u32 a))
  (let* ((m *present-spv*) (ua (sx-cast 5 a))
         (msb (isa.spirv:spv-op m OpExtInst *sx-u32* :new (sx-glsl) (isa.spirv::glsl-inst FindUMsb) ua))
         (v (isa.spirv:spv-op m OpIAdd *sx-u32* :new msb (sx-uconst 1)))
         (z (isa.spirv:spv-op m OpIEqual *sx-bool* :new ua (sx-uconst 0))))
    (declare (type u32 ua msb v z))
    (sx-note (isa.spirv:spv-op m OpSelect *sx-u32* :new z (sx-uconst 0) v) 5)))

(defun sx-sext (w a)
  (declare (type u32 w a))
  (let* ((m *present-spv*) (sh (sx-uconst (- 32 w)))
         (sl (isa.spirv:spv-op m OpShiftLeftLogical *sx-i32* :new (sx-cast 0 a) sh)))
    (declare (type u32 sh sl))
    (sx-note (isa.spirv:spv-op m OpShiftRightArithmetic *sx-i32* :new sl sh) 0)))

(defun sx-glsl-i2 (inst kind a b)
  (declare (type u32 inst a b) (type u8 kind))
  (sx-note (isa.spirv:spv-op *present-spv* OpExtInst (sx-type kind) :new (sx-glsl) inst
                             (sx-cast kind a) (sx-cast kind b))
           kind))

(defun sx-ash-var (val kind shift)
  "shift VAL (of KIND 0 s32 or 5 u32) by signed 32-bit SHIFT (left if >= 0, right if < 0)"
  (declare (type u32 val shift) (type u8 kind))
  (let* ((m *present-spv*)
         (ty (sx-type kind))
         (v (sx-cast kind val))
         (s (sx-cast 0 shift))
         (neg (isa.spirv:spv-op m OpSLessThan *sx-bool* :new s (sx-const 0)))
         (bneg (isa.spirv::spv-id m))
         (bpos (isa.spirv::spv-id m))
         (merge (isa.spirv::spv-id m)))
    (declare (type u32 ty v s neg bneg bpos merge))
    (isa.spirv:spv-op m OpSelectionMerge merge 'None)
    (isa.spirv:spv-op m OpBranchConditional neg bneg bpos)
    (isa.spirv:spv-op m OpLabel bneg)
    (let* ((ns (isa.spirv:spv-op m OpSNegate *sx-i32* :new s))
           (rneg (if (= kind 0)
                     (isa.spirv:spv-op m OpShiftRightArithmetic ty :new v ns)
                     (isa.spirv:spv-op m OpShiftRightLogical ty :new v ns))))
      (declare (type u32 ns rneg))
      (isa.spirv:spv-op m OpBranch merge)
      (isa.spirv:spv-op m OpLabel bpos)
      (let ((rpos (isa.spirv:spv-op m OpShiftLeftLogical ty :new v s)))
        (declare (type u32 rpos))
        (isa.spirv:spv-op m OpBranch merge)
        (isa.spirv:spv-op m OpLabel merge)
        (sx-note (isa.spirv:spv-op m OpPhi ty :new rneg bneg rpos bpos) kind)))))

(defun sx-unorm-to-f32 (u)
  "convert 16-bit UNORM integer U to IEEE 754 binary32 bits (u32)"
  (declare (type u32 u))
  (let* ((m *present-spv*) (f32t (sx-f32-type))
         (fu (isa.spirv:spv-op m OpConvertUToF f32t :new (sx-cast 5 u)))
         (scale (isa.spirv:spv-op m OpConstant f32t :new (f32-bits 65535.0)))
         (fv (isa.spirv:spv-op m OpFDiv f32t :new fu scale)))
    (declare (type u32 f32t fu scale fv))
    (sx-note (isa.spirv:spv-op m OpBitcast *sx-u32* :new fv) 5)))

(defun sx-snorm-to-f32 (u)
  "convert 16-bit two's complement SNORM integer U to clamped [-1.0, 1.0] binary32 bits (u32)"
  (declare (type u32 u))
  (let* ((m *present-spv*) (f32t (sx-f32-type))
         (fs (isa.spirv:spv-op m OpConvertSToF f32t :new (sx-sext 16 u)))
         (scale (isa.spirv:spv-op m OpConstant f32t :new (f32-bits 32767.0)))
         (neg1 (isa.spirv:spv-op m OpConstant f32t :new (f32-bits -1.0)))
         (dv (isa.spirv:spv-op m OpFDiv f32t :new fs scale))
         (clamped (isa.spirv:spv-op m OpExtInst f32t :new (sx-glsl) (isa.spirv::glsl-inst FMax) dv neg1)))
    (declare (type u32 f32t fs scale neg1 dv clamped))
    (sx-note (isa.spirv:spv-op m OpBitcast *sx-u32* :new clamped) 5)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sx-cd-kind-of-type (tspec)
    (cond ((and (consp tspec) (eq (car tspec) 'signed-byte)) 0)
          ((and (consp tspec) (eq (car tspec) 'simple-array))
           (list :arr (sx-cd-kind-of-type (second tspec)) (first (third tspec))))
          (t 5)))

  (defun sx-cd-parse-decls (decls)
    (let ((out nil))
      (dolist (d decls out)
        (when (and (consp d) (eq (car d) 'declare))
          (dolist (spec (cdr d))
            (when (and (consp spec) (eq (car spec) 'type))
              (let ((k (sx-cd-kind-of-type (second spec))))
                (dolist (v (cddr spec)) (push (cons v k) out)))))))))

  (defun sx-cd-strip (body)
    (let ((decls nil))
      (loop while (and body (consp (first body)) (eq (caar body) 'declare))
            do (push (pop body) decls))
      (values (sx-cd-parse-decls (nreverse decls)) body)))

  (defun sx-cd-seq (forms)
    (cond ((null forms) nil)
          ((null (cdr forms)) (car forms))
          (t `(progn ,@forms))))

  (defun sx-cd-alpha (form env consts)
    "normalize codec AST into single-var let, if, loop-while, single setq/aset, distinct gensyms"
    (cond
      ((integerp form) form)
      ((eq form t) t)
      ((null form) nil)
      ((symbolp form) (or (cdr (assoc form env)) form))
      ((not (consp form)) form)
      (t
       (let ((h (car form)) (a (cdr form)))
         (case h
           ((declare) form)
           ((the wrap sext popcnt ctz)
            (cons h (cons (first a) (mapcar (lambda (x) (sx-cd-alpha x env consts)) (cdr a)))))
           ((integer-length)
            `(integer-length ,(sx-cd-alpha (first a) env consts)))
           ((ldb)
            (let ((bs (first a)))
              `(ldb (byte ,(sx-cd-alpha (second bs) env consts) ,(sx-cd-alpha (third bs) env consts))
                    ,(sx-cd-alpha (second a) env consts))))
           ((let)
            (multiple-value-bind (decl-kinds body) (sx-cd-strip (cdr a))
              (let ((nenv env) (nbinds nil))
                (dolist (b (first a))
                  (let* ((sym (if (consp b) (first b) b))
                         (init (if (consp b) (second b) 0))
                         (g (gensym (symbol-name sym)))
                         (dk (or (cdr (assoc sym decl-kinds)) :infer)))
                    (push (list g (sx-cd-alpha init env consts) dk) nbinds)
                    (push (cons sym g) nenv)))
                `(let ,(nreverse nbinds) ,(sx-cd-alpha (sx-cd-seq body) nenv consts)))))
           ((let*)
            (multiple-value-bind (decl-kinds body) (sx-cd-strip (cdr a))
              (let ((nenv env) (steps nil))
                (dolist (b (first a))
                  (let* ((sym (if (consp b) (first b) b))
                         (init (if (consp b) (second b) 0))
                         (g (gensym (symbol-name sym)))
                         (dk (or (cdr (assoc sym decl-kinds)) :infer)))
                    (push (list g (sx-cd-alpha init nenv consts) dk) steps)
                    (push (cons sym g) nenv)))
                (reduce (lambda (inner step) `(let (,step) ,inner))
                        steps :initial-value (sx-cd-alpha (sx-cd-seq body) nenv consts)))))
           ((dotimes)
            (let* ((spec (first a)) (v (first spec)) (cnt (second spec)) (res (third spec))
                   (vg (gensym (symbol-name v))) (lim (gensym "LIM"))
                   (nenv (cons (cons v vg) env))
                   (body (mapcar (lambda (x) (sx-cd-alpha x nenv consts)) (cdr a))))
              `(let ((,vg 0 5) (,lim ,(sx-cd-alpha cnt env consts) 5))
                 (progn
                   (loop-while (< ,vg ,lim) (progn ,@body (setq ,vg (+ ,vg 1))))
                   ,@(when res (list (sx-cd-alpha res nenv consts)))))))
           ((loop)
            (cond ((and (symbolp (first a)) (string= (symbol-name (first a)) "WHILE"))
                   (let* ((cond-f (second a)) (body-f (cdddr a)))
                     `(loop-while ,(sx-cd-alpha cond-f env consts)
                                  ,(sx-cd-alpha (sx-cd-seq body-f) env consts))))
                  ((and (symbolp (first a)) (string= (symbol-name (first a)) "FOR"))
                   (let* ((v (second a)) (rest (cddr a))
                          (ty (if (and (symbolp (first rest)) (string= (symbol-name (first rest)) "OF-TYPE"))
                                  (progn (pop rest) (pop rest))
                                  '(unsigned-byte 32)))
                          (start (progn (pop rest) (pop rest))) ; skip from
                          (end (progn (pop rest) (pop rest)))   ; skip below
                          (body-f (cdr rest))                   ; skip do
                          (vg (gensym (symbol-name v))) (lim (gensym "LIM"))
                          (k (sx-cd-kind-of-type ty))
                          (nenv (cons (cons v vg) env)))
                     `(let ((,vg ,(sx-cd-alpha start env consts) ,k) (,lim ,(sx-cd-alpha end env consts) ,k))
                        (loop-while (< ,vg ,lim)
                                    (progn ,@(mapcar (lambda (x) (sx-cd-alpha x nenv consts)) body-f)
                                           (setq ,vg (+ ,vg 1)))))))
                  (t (error "sx-codec: unsupported loop ~S" form))))
           ((when) `(progn (if ,(sx-cd-alpha (first a) env consts) ,(sx-cd-alpha (sx-cd-seq (cdr a)) env consts) nil) nil))
           ((unless) `(progn (if (not ,(sx-cd-alpha (first a) env consts)) ,(sx-cd-alpha (sx-cd-seq (cdr a)) env consts) nil) nil))
           ((cond)
            (labels ((build (clauses)
                       (if (null clauses)
                           nil
                           (let ((c (first (car clauses))) (bs (cdr (car clauses))))
                             (if (or (eq c t) (eq c 'otherwise))
                                 (sx-cd-alpha (sx-cd-seq bs) env consts)
                                 `(if ,(sx-cd-alpha c env consts)
                                      ,(sx-cd-alpha (sx-cd-seq bs) env consts)
                                      ,(build (cdr clauses))))))))
              (build a)))
           ((case)
            (let ((kv (gensym "K")) (ke (sx-cd-alpha (first a) env consts)))
              (labels ((build (clauses)
                         (if (null clauses)
                             nil
                             (let ((key (first (car clauses))) (bs (cdr (car clauses))))
                               (cond ((or (eq key t) (eq key 'otherwise))
                                      (sx-cd-alpha (sx-cd-seq bs) env consts))
                                     ((consp key)
                                      (let ((test (reduce (lambda (x y) `(if ,x t ,y))
                                                          (mapcar (lambda (k) `(= ,kv ,k)) key))))
                                        `(if ,test ,(sx-cd-alpha (sx-cd-seq bs) env consts) ,(build (cdr clauses)))))
                                     (t `(if (= ,kv ,key)
                                             ,(sx-cd-alpha (sx-cd-seq bs) env consts)
                                             ,(build (cdr clauses)))))))))
                `(let ((,kv ,ke :infer)) ,(build (cdr a))))))
           ((and)
            (cond ((null a) t)
                  ((null (cdr a)) (sx-cd-alpha (first a) env consts))
                  (t (labels ((b (xs) (if (null (cdr xs))
                                          (sx-cd-alpha (car xs) env consts)
                                          `(if ,(sx-cd-alpha (car xs) env consts) ,(b (cdr xs)) nil))))
                       (b a)))))
           ((or)
            (cond ((null a) nil)
                  ((null (cdr a)) (sx-cd-alpha (first a) env consts))
                  (t (labels ((b (xs) (if (null (cdr xs))
                                          (sx-cd-alpha (car xs) env consts)
                                          `(if ,(sx-cd-alpha (car xs) env consts) t ,(b (cdr xs))))))
                       (b a)))))
           ((setq)
            (let ((steps nil))
              (loop for tail on a by #'cddr
                    do (push `(setq ,(or (cdr (assoc (first tail) env)) (first tail))
                                    ,(sx-cd-alpha (second tail) env consts))
                             steps))
              (sx-cd-seq (nreverse steps))))
           ((setf)
            (let ((steps nil))
              (loop for tail on a by #'cddr
                    for place = (first tail)
                    do (unless (and (consp place) (eq (car place) 'aref))
                         (error "sx-codec: unsupported setf place ~S" place))
                       (push `(aset ,(sx-cd-alpha (second place) env consts)
                                    ,(sx-cd-alpha (third place) env consts)
                                    ,(sx-cd-alpha (second tail) env consts))
                             steps))
              (sx-cd-seq (nreverse steps))))
           ((return-from)
            `(return-from ,(first a) ,(sx-cd-alpha (second a) env consts)))
           ((return) '(return))
           ((progn)
            (sx-cd-seq (mapcar (lambda (x) (sx-cd-alpha x env consts)) a)))
           (t (cons h (mapcar (lambda (x) (sx-cd-alpha x env consts)) a))))))))

  (defun sx-cd-find-mutated (form mutated)
    (when (consp form)
      (when (eq (car form) 'setq) (pushnew (second form) mutated))
      (dolist (x (cdr form)) (setq mutated (sx-cd-find-mutated x mutated))))
    mutated)

  (defun sx-cd-infer (form kenv table-kinds fn-ret-kinds consts)
    (cond
      ((integerp form) (if (< form 0) 0 5))
      ((eq form t) 2)
      ((null form) :void)
      ((symbolp form)
       (cond ((assoc form kenv) (cdr (assoc form kenv)))
             ((assoc form consts) 5)
             ((assoc form table-kinds) (cons :arr (cdr (assoc form table-kinds))))
             (t 5)))
      ((not (consp form)) 5)
      (t
       (let ((h (car form)) (a (cdr form)))
         (case h
           ((the) (sx-cd-kind-of-type (first a)))
           ((sext) 0)
           ((wrap ldb popcnt ctz integer-length floor mod aset) 5)
           ((< <= > >= = /= not eq) 2)
           ((return return-from) :term)
           ((aref)
            (let ((tk (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts)))
              (if (and (consp tk) (eq (car tk) :arr)) (second tk) 5)))
           ((setq) (sx-cd-infer (second a) kenv table-kinds fn-ret-kinds consts))
           ((-)
            (if (null (cdr a))
                0
                (if (some (lambda (x) (eql (sx-cd-infer x kenv table-kinds fn-ret-kinds consts) 0)) a) 0 5)))
           ((+ * logand logior logxor min max)
            (if (some (lambda (x) (eql (sx-cd-infer x kenv table-kinds fn-ret-kinds consts) 0)) a) 0 5))
           ((ash) (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts))
           ((lognot) (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts))
           ((let)
            (let ((nkenv kenv))
              (dolist (b (first a))
                (let* ((sym (first b)) (init (second b)) (dk (third b))
                       (k (if (eq dk :infer) (sx-cd-infer init kenv table-kinds fn-ret-kinds consts) dk)))
                  (push (cons sym k) nkenv)))
              (sx-cd-infer (second a) nkenv table-kinds fn-ret-kinds consts)))
           ((progn) (sx-cd-infer (car (last a)) kenv table-kinds fn-ret-kinds consts))
           ((loop-while) :void)
           ((if)
            (let ((k1 (sx-cd-infer (second a) kenv table-kinds fn-ret-kinds consts))
                  (k2 (sx-cd-infer (third a) kenv table-kinds fn-ret-kinds consts)))
              (cond ((or (eq k1 :term) (eq k1 :void)) (if (or (eq k2 :term) (eq k2 :void)) :void k2))
                    ((or (eq k2 :term) (eq k2 :void)) k1)
                    ((and (eql k1 2) (eql k2 2)) 2)
                    ((or (eql k1 0) (eql k2 0)) 0)
                    (t 5))))
           (t (or (cdr (assoc h fn-ret-kinds)) 5)))))))

  (defun sx-cd-refs (form fn-syms tbl-syms)
    "collect referenced (tables . fns) in FORM"
    (let ((ts nil) (fs nil))
      (labels ((walk (x)
                 (cond ((symbolp x) (when (member x tbl-syms) (pushnew x ts)))
                       ((consp x)
                        (when (and (symbolp (car x)) (member (car x) fn-syms)) (pushnew (car x) fs))
                        (walk (car x))
                        (walk (cdr x))))))
        (walk form))
      (values ts fs)))

  (defun sx-cd-lower (form kenv mutated allocas fn-ret-kind target-k val-needed
                      table-idx table-kinds fn-emitters fn-sigs fn-ret-kinds consts)
    "lower normalized AST FORM into static Lisp emitting SPIR-V calls"
    (labels ((emit (f tk vn kenv)
               (cond
                 ((integerp f)
                  (cond ((not vn) 0)
                        ((and tk (= tk 0)) `(sx-const ,f))
                        ((< f 0) `(sx-const ,f))
                        (t `(sx-uconst ,f))))
                 ((eq f t) (if vn `(isa.spirv:spv-op *present-spv* OpConstantTrue *sx-bool* :new) 0))
                 ((null f)
                  (cond ((not vn) 0)
                        ((eql tk 2) `(isa.spirv:spv-op *present-spv* OpConstantFalse *sx-bool* :new))
                        ((eql tk 0) `(sx-const 0))
                        (t `(sx-uconst 0))))
                 ((symbolp f)
                  (cond
                    ((assoc f consts) (if vn `(sx-uconst ,(second (assoc f consts))) 0))
                    ((assoc f table-idx) `(,(cdr (assoc f table-idx))))
                    ((assoc f kenv)
                     (let ((k (cdr (assoc f kenv))))
                       (if (member f mutated)
                           (if vn `(sx-load ,k ,f) 0)
                           (if (and vn tk (not (consp tk)) (not (equal k tk)))
                               `(sx-cast ,tk ,f)
                               (if vn f 0)))))
                    (t f)))
                 ((not (consp f)) 0)
                 (t
                  (let ((h (car f)) (a (cdr f)))
                    (case h
                      ((the)
                       (let ((k (sx-cd-kind-of-type (first a))))
                         (let ((v (emit (second a) k vn kenv)))
                           (if vn `(sx-cast ,k ,v) v))))
                      ((wrap)
                       (let ((n (first a)) (v (emit (second a) 5 vn kenv)))
                         (if (or (not vn) (>= n 32))
                             v
                             `(sx-note (isa.spirv:spv-op *present-spv* OpBitwiseAnd *sx-u32* :new
                                                         (sx-cast 5 ,v) (sx-uconst ,(- (ash 1 n) 1)))
                                       5))))
                      ((ldb)
                       (let* ((bs (first a)) (w (second bs)) (pos (third bs))
                              (vx (emit (second a) 5 vn kenv)))
                         (if (not vn)
                             0
                             (let* ((sh (cond ((integerp pos)
                                               (if (= pos 0)
                                                   `(sx-cast 5 ,vx)
                                                   `(sx-note (isa.spirv:spv-op *present-spv* OpShiftRightLogical
                                                                               *sx-u32* :new (sx-cast 5 ,vx)
                                                                               (sx-uconst ,pos))
                                                             5)))
                                              (t `(sx-note (isa.spirv:spv-op *present-spv* OpShiftRightLogical
                                                                             *sx-u32* :new (sx-cast 5 ,vx)
                                                                             (sx-cast 5 ,(emit pos 5 t kenv)))
                                                           5)))))
                               (if (< w 32)
                                   `(sx-note (isa.spirv:spv-op *present-spv* OpBitwiseAnd *sx-u32* :new
                                                               ,sh (sx-uconst ,(- (ash 1 w) 1)))
                                             5)
                                   sh)))))
                      ((sext) `(sx-sext ,(first a) ,(emit (second a) 0 t kenv)))
                      ((popcnt)
                       (let ((n (first a)) (vx (emit (second a) 5 t kenv)))
                         (let ((masked (if (< n 32)
                                           `(isa.spirv:spv-op *present-spv* OpBitwiseAnd *sx-u32* :new
                                                              (sx-cast 5 ,vx) (sx-uconst ,(- (ash 1 n) 1)))
                                           vx)))
                           `(sx-bitcount ,masked))))
                      ((ctz) `(sx-ctz ,(first a) ,(emit (second a) 5 t kenv)))
                      ((integer-length) `(sx-intlen ,(emit (first a) 5 t kenv)))
                      ((aref)
                       (let* ((arr-k (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts))
                              (ek (second arr-k))
                              (arr-id (emit (first a) arr-k t kenv))
                              (idx-id (emit (second a) 5 t kenv)))
                         `(sx-aref ,arr-id ,ek ,idx-id)))
                      ((aset)
                       (let* ((arr-k (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts))
                              (ek (second arr-k))
                              (arr-id (emit (first a) arr-k t kenv))
                              (idx-id (emit (second a) 5 t kenv))
                              (val-id (emit (third a) ek t kenv)))
                         `(sx-aset ,arr-id ,ek ,idx-id ,val-id)))
                      ((setq)
                       (let* ((sym (first a)) (k (cdr (assoc sym kenv)))
                              (val-id (emit (second a) k t kenv)))
                         (if vn
                             `(progn (sx-store ,sym ,k ,val-id) (sx-load ,k ,sym))
                             `(sx-store ,sym ,k ,val-id))))
                      ((let)
                       (let ((nkenv kenv) (binds nil) (stores nil))
                         (dolist (b (first a))
                           (let* ((sym (first b)) (init (second b)) (dk (third b))
                                  (k (if (eq dk :infer) (sx-cd-infer init kenv table-kinds fn-ret-kinds consts) dk))
                                  (rk (if (member k '(0 2 5)) k 5)))
                             (push (cons sym rk) nkenv)
                             (if (member sym mutated)
                                 (progn
                                   (push (cons sym rk) (car allocas))
                                   (push `(sx-store ,sym ,rk ,(emit init rk t kenv)) stores))
                                 (push `(,sym ,(emit init rk t kenv)) binds))))
                         (let ((body-code (emit (second a) tk vn nkenv)))
                           `(let* ,(nreverse binds)
                              ,@(nreverse stores)
                              ,body-code))))
                      ((progn)
                       (let ((steps (loop for sub on a
                                          for last-p = (null (cdr sub))
                                          for code = (emit (car sub) (if last-p tk nil) (and last-p vn) kenv)
                                          collect (cond ((eq sub a) code)
                                                        ((and last-p vn) `(if (= *sx-terminated* 0) ,code 0))
                                                        (t `(when (= *sx-terminated* 0) ,code))))))
                         `(progn ,@steps)))
                      ((return-from)
                       (if (eq fn-ret-kind :void)
                           `(progn ,(emit (second a) nil nil kenv) (sx-ret-void))
                           `(sx-ret-val ,fn-ret-kind ,(emit (second a) fn-ret-kind t kenv))))
                      ((return) `(sx-loop-break))
                      ((loop-while)
                       `(progn
                          (sx-loop-enter)
                          (sx-loop-cond ,(emit (first a) 2 t kenv))
                          ,(emit (second a) nil nil kenv)
                          (sx-loop-cont)
                          (sx-loop-exit)
                          0))
                      ((if)
                       (let* ((k-inf (sx-cd-infer f kenv table-kinds fn-ret-kinds consts))
                              (k-then (sx-cd-infer (second a) kenv table-kinds fn-ret-kinds consts))
                              (k-else (sx-cd-infer (third a) kenv table-kinds fn-ret-kinds consts))
                              (rk (cond ((member tk '(0 2 5)) tk)
                                        ((member k-inf '(0 2 5)) k-inf)
                                        (t 5)))
                              (need (and vn (not (eq k-inf :void)) (not (eq k-inf :term))))
                              (need-then (and need (not (eq k-then :term))))
                              (need-else (and need (not (eq k-else :term))))
                              (slot (when need
                                      (let ((g (gensym "IFV")))
                                        (push (cons g rk) (car allocas))
                                        g)))
                              (cond-code (emit (first a) 2 t kenv))
                              (then-code (emit (second a) (if need-then rk nil) need-then kenv))
                              (else-code (emit (third a) (if need-else rk nil) need-else kenv)))
                         (if need
                             `(progn
                                (sx-ctl-if ,cond-code)
                                ,(if need-then
                                     `(let ((tv ,then-code))
                                        (declare (type u32 tv))
                                        (when (= *sx-terminated* 0) (sx-store ,slot ,rk tv)))
                                     then-code)
                                (sx-ctl-else)
                                ,(if need-else
                                     `(let ((ev ,else-code))
                                        (declare (type u32 ev))
                                        (when (= *sx-terminated* 0) (sx-store ,slot ,rk ev)))
                                     else-code)
                                (sx-ctl-end)
                                (if (= *sx-terminated* 0) (sx-load ,rk ,slot) 0))
                             `(progn
                                (sx-ctl-if ,cond-code)
                                ,then-code
                                (sx-ctl-else)
                                ,else-code
                                (sx-ctl-end)
                                0))))
                      ((not) `(sx-note (isa.spirv:spv-op *present-spv* OpLogicalNot *sx-bool* :new
                                                         ,(emit (first a) 2 t kenv))
                                       2))
                      ((lognot)
                       (let ((k (or tk 5)))
                         `(sx-note (isa.spirv:spv-op *present-spv* OpNot (sx-type ,k) :new
                                                     (sx-cast ,k ,(emit (first a) k t kenv)))
                                   ,k)))
                      ((-)
                       (if (null (cdr a))
                           `(sx-note (isa.spirv:spv-op *present-spv* OpSNegate *sx-i32* :new
                                                       (sx-cast 0 ,(emit (first a) 0 t kenv)))
                                     0)
                           (let ((rk (if (or (eql tk 0) (eql (sx-cd-infer f kenv table-kinds fn-ret-kinds consts) 0)) 0 5)))
                             (reduce (lambda (acc x)
                                       `(sx-note (isa.spirv:spv-op *present-spv* OpISub (sx-type ,rk) :new
                                                                   (sx-cast ,rk ,acc) (sx-cast ,rk ,x))
                                                 ,rk))
                                     (mapcar (lambda (x) (emit x rk t kenv)) (cdr a))
                                     :initial-value (emit (first a) rk t kenv)))))
                      ((+ * logand logior logxor)
                       (let* ((op (ecase h (+ 'OpIAdd) (* 'OpIMul) (logand 'OpBitwiseAnd)
                                           (logior 'OpBitwiseOr) (logxor 'OpBitwiseXor)))
                              (rk (if (or (eql tk 0) (eql (sx-cd-infer f kenv table-kinds fn-ret-kinds consts) 0)) 0 5)))
                         (reduce (lambda (acc x)
                                   `(sx-note (isa.spirv:spv-op *present-spv* ,op (sx-type ,rk) :new
                                                               (sx-cast ,rk ,acc) (sx-cast ,rk ,x))
                                             ,rk))
                                 (mapcar (lambda (x) (emit x rk t kenv)) (cdr a))
                                 :initial-value (emit (first a) rk t kenv))))
                      ((ash)
                       (let* ((vk (let ((ik (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts)))
                                    (if (eql ik 0) 0 5)))
                              (vx (emit (first a) vk t kenv))
                              (sh (second a)))
                         (if (integerp sh)
                             (cond ((= sh 0) vx)
                                   ((> sh 0) `(sx-note (isa.spirv:spv-op *present-spv* OpShiftLeftLogical
                                                                         (sx-type ,vk) :new (sx-cast ,vk ,vx)
                                                                         (sx-uconst ,sh))
                                                       ,vk))
                                   (t `(sx-note (isa.spirv:spv-op *present-spv*
                                                                  ,(if (= vk 0) 'OpShiftRightArithmetic 'OpShiftRightLogical)
                                                                  (sx-type ,vk) :new (sx-cast ,vk ,vx)
                                                                  (sx-uconst ,(- sh)))
                                                ,vk)))
                             `(sx-ash-var ,vx ,vk ,(emit sh 0 t kenv)))))
                      ((floor) `(sx-udiv ,(emit (first a) 5 t kenv) ,(emit (second a) 5 t kenv)))
                      ((mod) `(sx-umod ,(emit (first a) 5 t kenv) ,(emit (second a) 5 t kenv)))
                      ((min max)
                       (let* ((k0 (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts))
                              (k1 (sx-cd-infer (second a) kenv table-kinds fn-ret-kinds consts))
                              (rk (if (or (eql k0 0) (eql k1 0) (eql tk 0)) 0 5))
                              (gi (if (eq h 'min) (if (= rk 0) 'SMin 'UMin) (if (= rk 0) 'SMax 'UMax))))
                         `(sx-glsl-i2 (isa.spirv::glsl-inst ,gi) ,rk
                                      ,(emit (first a) rk t kenv) ,(emit (second a) rk t kenv))))
                      ((< <= > >= = /=)
                       (let* ((k0 (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts))
                              (k1 (sx-cd-infer (second a) kenv table-kinds fn-ret-kinds consts))
                              (ck (if (or (eql k0 0) (eql k1 0)) 0 5))
                              (op (ecase h
                                    (= 'OpIEqual) (/= 'OpINotEqual)
                                    (< (if (= ck 0) 'OpSLessThan 'OpULessThan))
                                    (<= (if (= ck 0) 'OpSLessThanEqual 'OpULessThanEqual))
                                    (> (if (= ck 0) 'OpSGreaterThan 'OpUGreaterThan))
                                    (>= (if (= ck 0) 'OpSGreaterThanEqual 'OpUGreaterThanEqual)))))
                         `(sx-note (isa.spirv:spv-op *present-spv* ,op *sx-bool* :new
                                                     (sx-cast ,ck ,(emit (first a) ck t kenv))
                                                     (sx-cast ,ck ,(emit (second a) ck t kenv)))
                                   2)))
                      ((eq)
                       (let ((k0 (sx-cd-infer (first a) kenv table-kinds fn-ret-kinds consts)))
                         (if (eql k0 2)
                             `(sx-note (isa.spirv:spv-op *present-spv* OpLogicalEqual *sx-bool* :new
                                                         ,(emit (first a) 2 t kenv) ,(emit (second a) 2 t kenv))
                                       2)
                             `(sx-note (isa.spirv:spv-op *present-spv* OpIEqual *sx-bool* :new
                                                         (sx-cast 5 ,(emit (first a) 5 t kenv))
                                                         (sx-cast 5 ,(emit (second a) 5 t kenv)))
                                       2))))
                      (t
                       (let ((sig (cdr (assoc h fn-sigs)))
                             (emitter (cdr (assoc h fn-emitters))))
                         (unless (and sig emitter) (error "sx-codec: unknown call ~S" h))
                         (let* ((rk (first sig)) (pks (second sig))
                                (arg-forms (mapcar (lambda (arg pk)
                                                     (let ((af (emit arg pk t kenv)))
                                                       (if (consp pk) af `(sx-cast ,pk ,af))))
                                                   a pks))
                                (arg-vars (mapcar (lambda (af) (declare (ignore af)) (gensym "A")) arg-forms)))
                           `(let ((fid (,emitter))
                                  ,@(mapcar #'list arg-vars arg-forms)
                                  (m *present-spv*)
                                  (rty ,(if (eq rk :void) '*sx-void* `(sx-type ,rk)))
                                  (res (isa.spirv::spv-id *present-spv*)))
                              (declare (type u32 fid rty res ,@arg-vars))
                              (let ((at (isa.spirv:spv-open m :code OpFunctionCall)))
                                (declare (type u32 at))
                                (isa.spirv::spv-put m :code rty)
                                (isa.spirv::spv-put m :code res)
                                (isa.spirv::spv-put m :code fid)
                                ,@(loop for av in arg-vars collect `(isa.spirv::spv-put m :code ,av))
                                (isa.spirv:spv-close m :code at))
                              ,(if (eq rk :void) 0 `(sx-note res ,rk))))))))))))
      (emit form target-k val-needed kenv)))

  (defvar *sx-codec-registry* nil "(consts table-idx fn-emitters fn-sigs) set by DEFINE-SX-CODECS"))

(defmacro define-sx-codecs ()
  "compile all *CODEC-CONSTS*, *CODEC-TABLES*, and *CODEC-FNS* into static SX SPIR-V emitters"
  (let* ((consts *codec-consts*)
         (tables (reverse *codec-tables*))
         (fns (reverse *codec-fns*))
         (table-syms (mapcar #'first tables))
         (fn-syms (mapcar #'first fns))
         (table-kinds nil)
         (table-idx nil)
         (fn-emitters nil)
         (fn-sigs nil)
         (fn-ret-kinds nil)
         (table-defs nil)
         (fn-defs nil))
    ;; Assign table indices and element kinds (u8 arrays stored as u32 to avoid Int8 capability)
    (loop for tbl in tables for idx from 0
          for name = (first tbl) for et = (second tbl) for len = (third tbl) for init = (fourth tbl)
          for ek = (sx-cd-kind-of-type et)
          for ename = (intern (format nil "SX-CODEC-TBL-~A" (symbol-name name)) :present)
          do (push (cons name (list ek len)) table-kinds)
             (push (cons name ename) table-idx)
             (push `(defun ,ename ()
                      (unless (= (aref *sx-codec-var-ids* ,idx) 0)
                        (return-from ,ename (aref *sx-codec-var-ids* ,idx)))
                      (let ((vid ,(if (integerp init)
                                      `(sx-priv-zero ,ek ,len)
                                      `(let* ((m *present-spv*)
                                              (arr-ty (sx-arr-type ,ek ,len))
                                              (ptr-ty (sx-arr-ptr ,ek ,len))
                                              (cid (isa.spirv::spv-id m)))
                                         (declare (type u32 arr-ty ptr-ty cid))
                                         ,@(loop for v in init for k from 0
                                                 collect `(setf (aref *sx-ccomp-tmp* ,k)
                                                                ,(if (= ek 5) `(sx-uconst ,v) `(sx-const ,v))))
                                         (let ((at (isa.spirv:spv-open m :types OpConstantComposite)))
                                           (declare (type u32 at))
                                           (isa.spirv::spv-put m :types arr-ty)
                                           (isa.spirv::spv-put m :types cid)
                                           (dotimes (k ,(length init))
                                             (isa.spirv::spv-put m :types (aref *sx-ccomp-tmp* k)))
                                           (isa.spirv:spv-close m :types at))
                                         (isa.spirv:spv-op-in m :types OpVariable ptr-ty :new 'Private cid)))))
                        (declare (type u32 vid))
                        (setf (aref *sx-codec-var-ids* ,idx) vid)
                        vid))
                   table-defs))
    ;; Compute parameter kinds and return kinds in definition order
    (dolist (fn fns)
      (let* ((name (first fn)) (params (second fn)) (decls (third fn)) (body (fourth fn))
             (pdecl (sx-cd-parse-decls decls))
             (pks (mapcar (lambda (p) (or (cdr (assoc p pdecl)) 5)) params))
             (kenv (mapcar #'cons params pks))
             (norm (sx-cd-alpha (sx-cd-seq body) nil consts))
             (rk (let ((k (sx-cd-infer norm kenv table-kinds fn-ret-kinds consts)))
                   (cond ((or (eq k :void) (eq k :term)) :void)
                         ((eql k 0) 0)
                         ((eql k 2) 2)
                         (t 5))))
             (ename (intern (format nil "SX-CODEC-FN-~A" (symbol-name name)) :present)))
        (push (cons name rk) fn-ret-kinds)
        (push (cons name ename) fn-emitters)
        (push (cons name (list rk pks)) fn-sigs)))
    (setq *sx-codec-registry* (list table-idx fn-emitters fn-sigs))
    ;; Emit each codec function as a standalone SPIR-V OpFunction builder
    (loop for fn in fns for fidx from 0
          for name = (first fn) for params = (second fn) for decls = (third fn) for body = (fourth fn)
          for sig = (cdr (assoc name fn-sigs))
          for rk = (first sig) for pks = (second sig)
          for p-syms = (loop for p in params collect (gensym (symbol-name p)))
          for p-env = (mapcar #'cons params p-syms)
          for norm = (sx-cd-alpha (sx-cd-seq body) p-env consts)
          for mutated = (sx-cd-find-mutated norm nil)
          for kenv = (mapcar #'cons p-syms pks)
          for extra-allocas = (list nil)
          for lowered = (sx-cd-lower norm kenv mutated extra-allocas rk rk (not (eq rk :void))
                                     table-idx table-kinds fn-emitters fn-sigs fn-ret-kinds consts)
          for ename = (cdr (assoc name fn-emitters))
          for pt-syms = (mapcar (lambda (ps) (declare (ignore ps)) (gensym "PT")) p-syms)
          for mut-params = (loop for ps in p-syms for pk in pks
                                 when (member ps mutated) collect (list ps pk (gensym (symbol-name ps))))
          do (multiple-value-bind (trefs frefs) (sx-cd-refs (sx-cd-seq body) fn-syms table-syms)
               (setq frefs (remove name frefs))
               (push `(defun ,ename ()
                        (unless (= (aref *sx-codec-fn-ids* ,fidx) 0)
                          (return-from ,ename (aref *sx-codec-fn-ids* ,fidx)))
                        ,@(mapcar (lambda (tr) `(,(cdr (assoc tr table-idx)))) trefs)
                        ,@(mapcar (lambda (fr) `(,(cdr (assoc fr fn-emitters)))) frefs)
                        (let* ((m *present-spv*)
                               (fid (isa.spirv::spv-id m))
                               (rty ,(if (eq rk :void) '*sx-void* `(sx-type ,rk)))
                               ,@(loop for pk in pks for pt in pt-syms
                                       collect `(,pt ,(if (consp pk)
                                                          `(sx-arr-ptr ,(second pk) ,(third pk))
                                                          `(sx-type ,pk))))
                               (fty (progn
                                      ,@(loop for pt in pt-syms for k from 0
                                              collect `(setf (aref *sx-ccomp-tmp* ,k) ,pt))
                                      (sx-fn-type-find rty ,(length pt-syms)))))
                          (declare (type u32 fid rty fty ,@pt-syms))
                          (isa.spirv:spv-op m OpFunction rty fid 'None fty)
                          (let (,@(loop for ps in p-syms for pt in pt-syms for pk in pks
                                        for mp = (assoc ps mut-params)
                                        collect `(,(if mp (third mp) ps)
                                                  (sx-note (isa.spirv:spv-op m OpFunctionParameter ,pt :new)
                                                           ,(if (consp pk) 5 pk)))))
                            (declare (type u32 ,@(loop for ps in p-syms for mp = (assoc ps mut-params)
                                                       collect (if mp (third mp) ps))))
                            (isa.spirv:spv-op m OpLabel :new)
                            (setq *sx-terminated* 0)
                            (let (,@(mapcar (lambda (al) `(,(car al) (sx-alloca ,(cdr al))))
                                            (nreverse (car extra-allocas)))
                                  ,@(mapcar (lambda (mp) `(,(first mp) (sx-alloca ,(second mp)))) mut-params))
                              ,@(when (or (car extra-allocas) mut-params)
                                  `((declare (type u32 ,@(mapcar #'car (car extra-allocas))
                                                   ,@(mapcar #'first mut-params)))))
                              ,@(mapcar (lambda (mp) `(sx-store ,(first mp) ,(second mp) ,(third mp))) mut-params)
                              ,(if (eq rk :void)
                                   `(progn ,lowered (when (= *sx-terminated* 0) (sx-ret-void)))
                                   `(let ((res ,lowered))
                                      (declare (type u32 res))
                                      (when (= *sx-terminated* 0) (sx-ret-val ,rk res))))
                              (isa.spirv:spv-op m OpFunctionEnd)))
                          (setf (aref *sx-codec-fn-ids* ,fidx) fid)
                          fid))
                     fn-defs)))
    `(progn ,@(nreverse table-defs) ,@(nreverse fn-defs))))

(defmacro sx-codec-prepare (fn-sym)
  "emit helper SPIR-V OpFunctions and Private tables needed by FN-SYM (call before DETILE-BEGIN-MAIN)"
  `(,(cdr (assoc fn-sym (second *sx-codec-registry*)))))

(defmacro sx-codec-table (tbl-sym)
  "SPIR-V Private variable id of codec table TBL-SYM (must already be prepared)"
  `(,(cdr (assoc tbl-sym (first *sx-codec-registry*)))))

(defmacro sx-codec-call (fn-sym &rest args)
  "emit OpFunctionCall to pre-emitted codec function FN-SYM with compiled SX argument ids"
  (let* ((emitter (cdr (assoc fn-sym (second *sx-codec-registry*))))
         (sig (cdr (assoc fn-sym (third *sx-codec-registry*))))
         (rk (first sig))
         (pks (second sig))
         (avars (mapcar (lambda (a) (declare (ignore a)) (gensym "CA")) args)))
    `(let ((fid (,emitter))
           ,@(mapcar (lambda (av a pk) `(,av (sx-cast ,pk ,a))) avars args pks)
           (m *present-spv*)
           (rty ,(if (eq rk :void) '*sx-void* `(sx-type ,rk)))
           (res (isa.spirv::spv-id *present-spv*)))
       (declare (type u32 fid rty res ,@avars))
       (let ((at (isa.spirv:spv-open m :code OpFunctionCall)))
         (declare (type u32 at))
         (isa.spirv::spv-put m :code rty)
         (isa.spirv::spv-put m :code res)
         (isa.spirv::spv-put m :code fid)
         ,@(mapcar (lambda (av) `(isa.spirv::spv-put m :code ,av)) avars)
         (isa.spirv:spv-close m :code at))
       ,(if (eq rk :void) 0 `(sx-note res ,rk)))))
