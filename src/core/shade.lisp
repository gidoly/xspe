;;;; shade.lisp - the abstract programmable pipeline: stages, interfaces, 4-lane values, the shading machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GFX.LISP is the vocabulary of a GPU's fixed state; this file is that of
;;;; its programmable stages. A guest's shader programs (the RSX's vertex and
;;;; fragment programs, later the GameCube/Wii TEV, a fixed-function
;;;; combiner written as a program) and a host's shading language (SPIR-V)
;;;; both map to it, so ctil can match one against the other
;;;; (docs/shade.md).
;;;;
;;;; Values. A shading value is a VEC4: four IEEE single floats as a v128,
;;;; component i (x y z w) in lane i of width 32 (lane 0 most significant,
;;;; vec.lisp), each its bits. That is also how src/isa/spirv models a
;;;; v4f32, so a lane-wise operation of a guest and of SPIR-V are the same
;;;; VMAP over the same IEEE primitives (src/core/float.lisp):
;;;;
;;;;   (fmap (a b) (fmul :f32 :rne a b) x y)     ; lane-wise, on the bits
;;;;   ==> (vmap 32 (lambda (a b) (fmul :f32 :rne a b)) x y)
;;;;
;;;; Float constants are written (fconst :f32 1.0), the bits of 1.0.
;;;;
;;;; Swizzles (VEC4-SWIZZLE, 2 bits per component, component k of the
;;;; result from (ldb (byte 2 (* 2 k)) sel)), write masks (VEC4-MERGE, bit k
;;;; = component k), saturation (FSAT), condition codes (SHADE-COND-MASK:
;;;; which lanes of a condition register compare with 0 as asked).
;;;;
;;;; Stages and interfaces. A stage (SHADE-STAGE: vertex, fragment, ...) reads
;;;; inputs and writes outputs through slots whose meaning is a SHADE-SLOT:
;;;; a vertex attribute, a value interpolated from the previous stage (a
;;;; varying, with an interpolation mode), the position, point size, clip
;;;; distances, the fragment's window position and facing, colour targets,
;;;; depth. It reads uniform banks (constants) and samples textures
;;;; (SHADE-DIM, projection, LOD bias or explicit LOD or gradients, shadow
;;;; compare). A guest translator records what a program uses in a
;;;; SHADE-IFACE; the host realises the declarations from it.
;;;;
;;;; The machine. SHADE is the state of one invocation of a stage, for
;;;; reference interpreters (the semantics executed in Lisp and C):
;;;; temporaries, inputs, outputs, constants, condition registers, address
;;;; registers (relative constant indexing), a program counter, a call
;;;; stack, loop counters, the kill flag. A guest ISA's instructions are
;;;; DEFINSNs over it (src/isa/rsx/vp.lisp, fp.lisp). Texture sampling and
;;;; derivatives are hooks (SHADE-SAMPLE, SHADE-DERIVATIVE) a harness
;;;; defines again.

(in-package :core)

;;; ---- enumerations: canonical codes (gfx-code reads them) -------------------------------------------

;; the stages: the first 6 match the PROGRAM group's elements (gfx.lisp); task and mesh follow
(defgfxenum shade-stage vertex fragment tess-control tess-eval geometry compute task mesh)

;; what an input or output slot carries
(defgfxenum shade-slot
  none
  attribute                             ; vertex input: an attribute (index = location)
  varying                               ; out of one stage, interpolated into the next (index = location)
  position                              ; vertex output: clip-space position
  point-size                            ; vertex output: x
  clip-distance                         ; vertex output: one distance (index = plane)
  frag-coord                            ; fragment input: window x y z, 1/w
  front-facing                          ; fragment input: 0xFFFFFFFF (-1) front-facing, 0 back-facing
  color                                 ; fragment output: colour target (index = target)
  depth                                 ; fragment output: depth
  vertex-id                             ; vertex input: VertexIndex (uint bits in every component)
  instance-id                           ; vertex input: InstanceIndex (uint bits in every component)
  point-coord                           ; fragment input: PointCoord (x, y, 0, 1)
  y-direction                           ; fragment input: window Y direction (+1.0 top-left, -1.0 bottom-left)
  local-id                              ; compute input: LocalInvocationId (x, y, z, packed)
  group-id                              ; compute input: WorkgroupId (x, y, z, 0)
  primitive-id                          ; geometry/tess/fragment built-in: primitive index
  layer                                 ; geometry/tess/fragment built-in: render-target array layer
  viewport-index                        ; geometry/tess/fragment built-in: viewport index
  invocation-id                         ; geometry/tess-control input: invocation index within primitive/patch
  sample-id                             ; fragment input: MSAA sample index (BuiltIn SampleId / SV_SampleIndex)
  tess-coord                            ; tess-eval input: domain coordinates (u, v, w, 0)
  tess-level-outer                      ; tess-control output / tess-eval input: outer tessellation levels (4)
  tess-level-inner                      ; tess-control output / tess-eval input: inner tessellation levels (2)
  patch-vertices-in                     ; tess-control / tess-eval input: input patch vertex count
  patch-varying                         ; tess-control output / tess-eval input: per-patch varying (index = location)
  mesh-prim-indices                     ; mesh output: per-primitive vertex indices (1/2/3 indices per primitive)
  mesh-prim-count                       ; mesh output: active vertex and primitive output counts
  mesh-cull-prim                        ; mesh output: per-primitive cull flag (non-zero culls primitive)
  task-payload)                         ; task output / mesh input: workgroup payload passed from task to mesh

(defgfxenum shade-interp smooth flat noperspective)

;; tessellation domain, spacing, and output winding (none = 0 when unset)
(defgfxenum tess-domain none tri quad isoline)
(defgfxenum tess-spacing none equal frac-even frac-odd)
(defgfxenum tess-winding none cw ccw)

;; mesh shader output primitive topology (0 = none/unset)
(defgfxenum mesh-topo none points lines triangles)

;; texture dimensionality (a 1D texture is a 2D one of height 1 on hosts that prefer it)
(defgfxenum shade-dim dim-1d dim-2d dim-3d dim-cube)

;; how a texture is sampled; projection and shadow compare are flags (SHADE-SAMPLE-...)
(defgfxenum shade-lod implicit bias explicit gradient)

(defconstant +shade-sample-project+ 1)  ; coordinates divided by w (or the last component) first
(defconstant +shade-sample-shadow+ 2)   ; a depth compare against the reference in the coordinates
(defconstant +shade-sample-texels+ 8)   ; of a plain sample: coordinates in texels, not from 0 to 1
(defconstant +shade-sample-array+ 4)    ; a layered texture: the coordinate after the last of DIM is the layer
(defconstant +shade-sample-raw+ 16)     ; of a texel fetch: read raw texel bits via matching-width UINT view

;;; ---- float constants and transcendental functions: LOCAL HELPERS --------------------------
;;; Not (yet) in src/core/float.lisp, asked of its owner (docs/float.md):
;;;  - FCONST, a float literal as its bits, resolved when it expands;
;;;  - the transcendental functions IEEE 754-2019 9.2 recommends (exp, exp2,
;;;    log2, sin, cos, pow), which SPIR-V (GLSL.std.450), the RSX and the
;;;;   VUs' EFU use. Here each is the host's function on the value as a CL
;;;;   float of the format, as before the primitives: not correctly rounded,
;;;;   which none of those ISAs is either (their precision is their own
;;;;   rule: [VKSPEC]'s bounds, the RSX's and the EFU's approximations).

(defmacro fconst (fmt x)
  "the bits of the float literal X in FMT (:f16, :f32, :f64), a constant"
  (ecase fmt
    (:f16 (f16-bits (f32-bits (float x 1.0))))
    (:f32 (f32-bits (float x 1.0)))
    (:f64 (f64-bits (float x 1d0)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun host-float-form (fmt fn args)
    "FN (a function of float forms to a float form) on the bits ARGS in FMT, as bits: a half is widened to a
     single, which holds it exactly, and the single FN gives is rounded to a half"
    (ecase fmt
      (:f16 `(f16-bits (f32-bits ,(apply fn (mapcar (lambda (a) `(bits-f32 (fcvt :f32 :f16 :rne ,a))) args)))))
      (:f32 `(f32-bits ,(apply fn (mapcar (lambda (a) `(bits-f32 ,a)) args))))
      (:f64 `(f64-bits ,(apply fn (mapcar (lambda (a) `(bits-f64 ,a)) args)))))))

;; IEEE 754-2019 9.2's special values are exact, around the host's
;; function: exp2(+inf) = +inf, exp2(-inf) = +0, a result past the format's
;; range its infinity or +0; log2(+-0) = -inf, log2 of a negative number a
;; NaN, log2(+inf) = +inf; sin and cos of an infinity a NaN; a NaN operand
;; the operand. GLSL.std.450 rev 17 gives the same values ([GLSL450R17], its
;; Exp2, Log2, Sin and Cos), and so does PTX's table of each function
;; ([PTXISA]). The host's function is not called on them (C's exp2 and log2
;; give them too; CL's EXPT and LOG signal)
(defmacro fexp2 (fmt a)
  "2^A (local helper), exact at the special values"
  (let ((v (gensym "V")) (hi (ecase fmt (:f16 16) (:f32 128) (:f64 1024)))
        (lo (ecase fmt (:f16 -26) (:f32 -151) (:f64 -1076))))
    `(let ((,v ,a))
       (cond ((fnan-p ,fmt ,v) ,v)
             ((finf-p ,fmt ,v) (if (= (fsign ,fmt ,v) 1) 0 ,v))
             ((= (fle ,fmt (fconst ,fmt ,hi) ,v) 1) ,(ecase fmt (:f16 #x7C00) (:f32 #x7F800000) (:f64 #x7FF0000000000000)))
             ((= (fle ,fmt ,v (fconst ,fmt ,lo)) 1) 0)
             (t ,(host-float-form fmt (lambda (x) `(expt 2 ,x)) (list v)))))))
(defmacro fexp (fmt a) "e^A (local helper)" (host-float-form fmt (lambda (x) `(exp ,x)) (list a)))
(defmacro flog2 (fmt a)
  "log2(A) (local helper), exact at the special values"
  (let ((v (gensym "V")))
    `(let ((,v ,a))
       (cond ((fnan-p ,fmt ,v) ,v)
             ((fzero-p ,fmt ,v) ,(ecase fmt (:f16 #xFC00) (:f32 #xFF800000) (:f64 #xFFF0000000000000)))
             ((= (fsign ,fmt ,v) 1) (fdefault-nan ,fmt))
             ((finf-p ,fmt ,v) ,v)
             (t ,(host-float-form fmt (lambda (x) `(log ,x 2)) (list v)))))))
(defmacro fsin (fmt a)
  "sin(A) (local helper), a NaN for an infinity"
  (let ((v (gensym "V")))
    `(let ((,v ,a))
       (cond ((fnan-p ,fmt ,v) ,v)
             ((finf-p ,fmt ,v) (fdefault-nan ,fmt))
             (t ,(host-float-form fmt (lambda (x) `(sin ,x)) (list v)))))))
(defmacro fcos (fmt a)
  "cos(A) (local helper), a NaN for an infinity"
  (let ((v (gensym "V")))
    `(let ((,v ,a))
       (cond ((fnan-p ,fmt ,v) ,v)
             ((finf-p ,fmt ,v) (fdefault-nan ,fmt))
             (t ,(host-float-form fmt (lambda (x) `(cos ,x)) (list v)))))))

;; (fapprox fmt unit bound x): a value of FMT that a function of an ISA
;; computes within a declared error of X, the function's exact value in
;; primitives and the helpers above (step 9's gap G7: SM53's MUFU). UNIT and
;; BOUND, constants: :ulp and the bound in tenths of an ULP; :abs or :rel
;; and the error's base-2 exponent in tenths (:abs -220 is an absolute error
;; of 2^-22); :none 0, no bound. Where X is an infinity, a NaN or a zero, the
;; value is X exactly: the special values of each function, which its ISA
;; states (PTX's tables). The reference gives X. isel reads the form as it
;; is (docs/isel.md): a target function matches it only with a bound that
;; the policy of the pair accepts
(defmacro fapprox (fmt unit bound x)
  "a value of FMT within BOUND (in UNIT) of X; X itself where X is an infinity, a NaN or a zero"
  (declare (ignore fmt))
  (check-type unit (member :ulp :abs :rel :none))
  (check-type bound integer)
  x)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun grv-fapprox-exact-ok-p (fmt unit bound op)
    "True when grvexp's exact/bounded expansion of OP provably meets (FAPPROX FMT UNIT BOUND OP)."
    (cond
      ((eq fmt :f64) (eq unit :none))
      ((and (eq fmt :f32) (consp op))
       (let ((k (car op)))
         (cond
           ((and (eq k 'fdiv) (= (length op) 5) (eq (second op) :f32) (member (third op) '(0 :rne))
                 (or (eql (fourth op) #x3F800000) (equal (fourth op) '(fconst :f32 1.0))))
            (if (and (consp (fifth op)) (eq (car (fifth op)) 'fsqrt) (eq (second (fifth op)) :f32))
                (or (eq unit :none) (and (eq unit :ulp) (>= bound 15)) (and (eq unit :rel) (>= bound -230)))
                (or (eq unit :none) (and (eq unit :ulp) (>= bound 5)) (and (eq unit :rel) (>= bound -240)))))
           ((and (eq k 'fsqrt) (= (length op) 4) (eq (second op) :f32) (member (third op) '(0 :rne)))
            (or (eq unit :none) (and (eq unit :ulp) (>= bound 5)) (and (eq unit :rel) (>= bound -240))))
           ((and (eq k 'fexp2) (= (length op) 3) (eq (second op) :f32))
            (or (eq unit :none) (and (eq unit :ulp) (>= bound 11)) (and (eq unit :rel) (>= bound -230))))
           ((and (eq k 'flog2) (= (length op) 3) (eq (second op) :f32))
            (or (eq unit :none) (and (eq unit :abs) (>= bound -230)) (and (eq unit :rel) (>= bound -230))
                (and (eq unit :ulp) (>= bound 18))))
           ((and (member k '(fsin fcos)) (= (length op) 3) (eq (second op) :f32))
            (or (eq unit :none) (and (eq unit :abs) (>= bound -220))))
           (t nil))))
      (t nil)))

  (defun grv-flush-fapprox-form (expr)
    "Rewrite FAPPROX over binary32 ops to their flushed-input/flushed-output forms, or nil if unchanged."
    (labels ((daz-wrap (x)
               (cond ((integerp x) x)
                     ((and (consp x) (eq (car x) 'wrap) (eql (second x) 31) (= (length x) 3))
                      `(fdaz :f32 (fftz :f32 (wrap 31 ,(daz-wrap (third x))))))
                     ((and (consp x) (eq (car x) 'logxor) (= (length x) 3) (eql (third x) #x80000000))
                      `(fdaz :f32 (fftz :f32 (logxor ,(daz-wrap (second x)) #x80000000))))
                     (t `(fdaz :f32 ,x))))
             (flush-op (x)
               (cond ((atom x) x)
                     ((and (member (car x) '(fcos fsin fexp2 flog2)) (eq (second x) :f32) (= (length x) 3))
                      `(,(car x) :f32 ,(daz-wrap (third x))))
                     ((and (eq (car x) 'fsqrt) (eq (second x) :f32) (= (length x) 4))
                      `(fsqrt :f32 ,(third x) ,(daz-wrap (fourth x))))
                     ((and (eq (car x) 'fdiv) (eq (second x) :f32) (= (length x) 5))
                      (let ((a (fourth x)) (b (fifth x)))
                        (if (and (consp b) (eq (car b) 'fsqrt) (eq (second b) :f32))
                            `(fdiv :f32 ,(third x) ,a ,(flush-op b))
                            `(fdiv :f32 ,(third x) ,(daz-wrap a) ,(daz-wrap b)))))
                     (t x)))
             (rewrite (x)
               (cond ((or (atom x) (eq (car x) 'quote)) x)
                     ((and (eq (car x) 'fapprox) (= (length x) 5) (eq (second x) :f32))
                      (let* ((op (fifth x)) (fo (flush-op op)))
                        (if (equal fo op) x `(fftz :f32 ,fo))))
                     (t (cons (rewrite (car x)) (mapcar #'rewrite (cdr x)))))))
      (let ((r (rewrite expr)))
        (unless (equal r expr) r))))

  (defun grv-fapprox-exact-form (expr)
    "Rewrite EXPR by unwrapping FAPPROX nodes whose bounds grvexp provably meets, and collapsing identical IF arms."
    (labels ((walk (x)
               (if (or (atom x) (eq (car x) 'quote))
                   x
                   (let ((e (mapcar #'walk x)))
                     (cond ((and (eq (car e) 'fapprox) (= (length e) 5)
                                 (grv-fapprox-exact-ok-p (second e) (third e) (fourth e) (fifth e)))
                            (fifth e))
                           ((and (eq (car e) 'if) (= (length e) 4) (equal (third e) (fourth e)))
                            (third e))
                           (t e))))))
      (let ((r (walk expr)))
        (unless (equal r expr) r)))))

(defmacro fpow (fmt a b) "A^B (local helper)" (host-float-form fmt (lambda (x y) `(expt ,x ,y)) (list a b)))

;;; ---- 4-lane float values --------------------------------------------------------------------------

(deftype vec4 () '(unsigned-byte 128))

;; (deflane name (x p ...) "doc" body): a lane function of the shading
;; vocabulary, X a lane's bits and the other parameters choices of the
;; instruction (a precision, a scale): the function NAME, and its body kept
;; in *SHADE-LANES* for the pairs, which cover it as they cover an
;; operation's lane map (a test on the choices alone is the translator's,
;; made when it translates). Its body is written as a cover reads it: IF
;; over comparisons, the IEEE primitives, integer operations on the bits,
;; and other lane functions.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *shade-lanes* nil "((name params body) ...): the DEFLANEs, the last first"))

(defmacro deflane (name params &body body)
  (let* ((doc (and (stringp (car body)) (cdr body) (car body))) (forms (if doc (cdr body) body)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *shade-lanes* (cons (list ',name ',params ',(if (cdr forms) `(progn ,@forms) (car forms)))
                                   (remove ',name *shade-lanes* :key #'first))))
       (defun ,name ,params
         ,@(and doc (list doc))
         (declare (type u32 ,@params))
         ,@forms))))

;; (defvec name ((v vec4) (choice (unsigned-byte n)) ...) "doc" body): a
;; vec4 function of the shading vocabulary, the translator's steps on whole
;; vectors (an operand's swizzle and modifiers, a result's masked and
;; conditional write): the function NAME, and its body kept in *SHADE-VECS*
;; for the pairs, which cover it with their vector operations. Its body is
;; written as a cover reads it: VEC4-SWIZZLE and VEC4-MERGE with masks of
;; choices or SHADE-COND-MASK, VMAPs of lane functions, and IF over the
;; choices alone.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *shade-vecs* nil "((name params body) ...): the DEFVECs, the last first; a parameter (name type)"))

(defmacro defvec (name params &body body)
  (let* ((doc (and (stringp (car body)) (cdr body) (car body))) (forms (if doc (cdr body) body)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *shade-vecs* (cons (list ',name ',params ',(if (cdr forms) `(progn ,@forms) (car forms)))
                                  (remove ',name *shade-vecs* :key #'first))))
       (defun ,name ,(mapcar #'first params)
         ,@(and doc (list doc))
         (declare ,@(mapcar (lambda (p) `(type ,(second p) ,(first p))) params))
         ,@forms))))

;; (fmap (a b ...) expr va vb ...): a lane-wise float operation; each
;; parameter is lane i of its vector (single float bits), EXPR gives the
;; lane's bits, written with the IEEE primitives
(defmacro fmap (params expr &rest vectors)
  `(vmap 32 (lambda ,params ,expr) ,@vectors))

;; (vec4-bits x y z w): four floats' bits
(defmacro vec4-bits (x y z w)
  `(logior (ash ,x 96) (ash ,y 64) (ash ,z 32) ,w))

;; (vec4 x y z w): four CL floats (for harnesses and tests)
(defmacro vec4 (x y z w)
  `(vec4-bits (f32-bits ,x) (f32-bits ,y) (f32-bits ,z) (f32-bits ,w)))

;; the bits f in every component
(defmacro vec4-splat (f) `(vsplat 32 ,f))

;; component i: its bits; its value as a CL float (for listings and harnesses)
(defmacro vec4-ref (v i) `(lane 32 ,v ,i))
(defmacro vec4-float (v i) `(bits-f32 (lane 32 ,v ,i)))

(defun vec4-swizzle (v sel)
  "component k of the result is component (ldb (byte 2 (* 2 k)) sel) of V"
  (declare (type vec4 v) (type (unsigned-byte 8) sel))
  (vlanes 32 (k) (lane 32 v (ldb (byte 2 (* 2 k)) sel))))

(defun vec4-merge (old new mask)
  "NEW in the components whose bit is set in MASK (bit k = component k), OLD elsewhere"
  (declare (type vec4 old new) (type (unsigned-byte 4) mask))
  (vlanes 32 (k) (if (logbitp k mask) (lane 32 new k) (lane 32 old k))))

(defun vec4-dot (n a b)
  "the dot product of the first N components (bits), summed in order x y z w, each step rounded"
  (declare (type vec4 a b) (type (unsigned-byte 3) n))
  (let ((s (fmul :f32 :rne (lane 32 a 0) (lane 32 b 0))))
    (declare (type u32 s))
    (dotimes (k (- n 1) s)
      (setq s (fadd :f32 :rne s (fmul :f32 :rne (lane 32 a (+ k 1)) (lane 32 b (+ k 1))))))))

(defun fsat (x)
  "the float X clamped to [0, 1]; a NaN becomes 0, -0 becomes +0"
  (declare (type u32 x))
  (cond ((= (flt :f32 (fconst :f32 1.0) x) 1) (fconst :f32 1.0))
        ((= (flt :f32 0 x) 1) x)
        (t 0)))

(defun fmax2 (a b)
  "B if A < B, else A: the maximum of C (a > b ? a : b), CL's MAX on floats; A when either is a NaN"
  (declare (type u32 a b))
  (if (= (flt :f32 a b) 1) b a))

(defun fmin2 (a b)
  "B if B < A, else A: CL's MIN on floats; A when either is a NaN"
  (declare (type u32 a b))
  (if (= (flt :f32 b a) 1) b a))

(defun fclamp (x lo hi)
  "min(max(X, LO), HI) as FMAX2 and FMIN2 (a NaN X stays a NaN)"
  (declare (type u32 x lo hi))
  (fmin2 (fmax2 x lo) hi))

(defun f32-floor (x)
  "the float bits of floor(X) (X float bits): exact, -0 kept"
  (declare (type (unsigned-byte 32) x))
  (fround-int :f32 :rdn x))

(defun f32-fract (x)
  "x - floor(x), as float bits"
  (declare (type (unsigned-byte 32) x))
  (fsub :f32 :rne x (fround-int :f32 :rdn x)))

(defun f32-sign (x)
  "-1, 0 or 1 by the sign of X (float bits); a zero stays itself, a NaN gives 0"
  (declare (type (unsigned-byte 32) x))
  (cond ((= (flt :f32 0 x) 1) (fconst :f32 1.0))
        ((= (flt :f32 x 0) 1) (fconst :f32 -1.0))
        (t (if (fnan-p :f32 x) 0 x))))

(deflane shade-cond-lane (f code)
  "1 when the lane F compares with 0 as CODE asks (bit 0 less, 1 equal, 2
   greater; 1 to 6), else 0. Ordered: a NaN is in no relation, and less or
   greater is not equal and not a NaN."
  (if (= code 1) (flt :f32 f 0)
      (if (= code 2) (feq :f32 f 0)
          (if (= code 3) (fle :f32 f 0)
              (if (= code 4) (flt :f32 0 f)
                  (if (= code 5) (- 1 (logior (funord :f32 f 0) (feq :f32 f 0)))
                      (fle :f32 0 f)))))))

(defun shade-cond-mask (cc sel lt eq gt)
  "the 4-bit lane mask of the condition register CC (swizzled by SEL): lane k
   is set when its value compares with 0 as LT, EQ, GT ask (SHADE-COND-LANE;
   all three: always, none: never)"
  (declare (type vec4 cc) (type (unsigned-byte 8) sel) (type (unsigned-byte 1) lt eq gt))
  (let ((code (logior lt (ash eq 1) (ash gt 2))) (c (vec4-swizzle cc sel)) (m 0))
    (declare (type (unsigned-byte 4) m))
    (cond ((= code 7) 15)
          ((= code 0) 0)
          (t (dotimes (k 4 m)
               (when (= (shade-cond-lane (lane 32 c k) code) 1)
                 (setq m (logior m (ash 1 k)))))))))

(defvec shade-write-merge ((old vec4) (new vec4) (mask (unsigned-byte 4)) (cc vec4) (csel (unsigned-byte 8))
                           (code (unsigned-byte 3)) (condp (unsigned-byte 1)))
  "a masked write's register: NEW in the lanes of MASK where the condition
   holds, OLD elsewhere; the condition is CC (swizzled by CSEL) against 0 as
   CODE asks (SHADE-COND-MASK), and none when CONDP is 0"
  (if (or (= condp 0) (= code 7))
      (vec4-merge old new mask)
      (if (= code 0)
          old
          (vec4-merge old new (logand mask (shade-cond-mask cc csel (ldb (byte 1 0) code) (ldb (byte 1 1) code)
                                                            (ldb (byte 1 2) code)))))))

;;; ---- the interface of a stage ---------------------------------------------------------------------

(defmacro shade-slots () 32)            ; input and output slots per stage
(defmacro shade-samplers () 32)         ; texture units a stage may sample

(defstruct (shade-iface (:conc-name sif-))
  (stage 0 :type u8)
  ;; slot i: what it carries (a shade-slot code), its index, interpolation
  (in-kind (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (in-index (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (in-interp (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (in-used 0 :type u32)                 ; bit i: slot i is read
  (out-kind (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (out-index (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (out-used 0 :type u32)                ; bit i: slot i is written
  ;; uniform banks: vec4 counts (bank 0 the program's constants, bank 1 parameters)
  (bank-size (make-array 2 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (2)))
  ;; texture units: dimensionality (shade-dim), flags (+shade-sample-...+ ever used)
  (sampler-used 0 :type u32)
  (sampler-dim (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (sampler-flags (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  ;; what the program does: discards, exports depth, uses derivatives, reads its pixel's colour (colour
  ;; target 0 as input attachment 0: set 0 binding 20, src/isa/spirv/shade.lisp's sps-pixel-color)
  (kills 0 :type u1)
  (derivatives 0 :type u1)
  (reads-color 0 :type u1)
  (early-z 0 :type u1)
  ;; geometry stage header: input/output primitive topology (topology code), max output vertices,
  ;; invocations per input primitive, and active output stream bitmask
  (gs-in-prim 0 :type u8)
  (gs-out-prim 0 :type u8)
  (gs-max-verts 0 :type u16)
  (gs-invocations 0 :type u8)
  (gs-stream-mask 0 :type u8)
  ;; tessellation stage header: domain (tess-domain), spacing (tess-spacing), winding (tess-winding),
  ;; point-mode flag, patch output control point count (1..32), and per-patch attribute count
  (tess-domain 0 :type u8)
  (tess-spacing 0 :type u8)
  (tess-winding 0 :type u8)
  (tess-point-mode 0 :type u1)
  (tess-patch-verts 0 :type u8)
  (tess-patch-attrs 0 :type u8)
  ;; task/mesh stage header: mesh output topology (mesh-topo code), max output vertices/primitives,
  ;; workgroup local size (x/y/z), and task->mesh payload size in bytes
  (mesh-out-topo 0 :type u8)
  (mesh-max-verts 0 :type u16)
  (mesh-max-prims 0 :type u16)
  (mesh-local-size-x 0 :type u16)
  (mesh-local-size-y 0 :type u16)
  (mesh-local-size-z 0 :type u16)
  (task-payload-bytes 0 :type u32))

(defun shade-iface-reset (f stage)
  "make F the empty interface of STAGE (a shade-stage code)"
  (declare (type shade-iface f) (type u8 stage))
  (setf (sif-stage f) stage (sif-in-used f) 0 (sif-out-used f) 0 (sif-sampler-used f) 0
        (sif-kills f) 0 (sif-derivatives f) 0 (sif-reads-color f) 0 (sif-early-z f) 0
        (sif-gs-in-prim f) 0 (sif-gs-out-prim f) 0 (sif-gs-max-verts f) 0
        (sif-gs-invocations f) 0 (sif-gs-stream-mask f) 0
        (sif-tess-domain f) 0 (sif-tess-spacing f) 0 (sif-tess-winding f) 0
        (sif-tess-point-mode f) 0 (sif-tess-patch-verts f) 0 (sif-tess-patch-attrs f) 0
        (sif-mesh-out-topo f) 0 (sif-mesh-max-verts f) 0 (sif-mesh-max-prims f) 0
        (sif-mesh-local-size-x f) 0 (sif-mesh-local-size-y f) 0 (sif-mesh-local-size-z f) 0
        (sif-task-payload-bytes f) 0)
  (dotimes (i 32)
    (setf (aref (sif-in-kind f) i) 0 (aref (sif-in-index f) i) 0 (aref (sif-in-interp f) i) 0
          (aref (sif-out-kind f) i) 0 (aref (sif-out-index f) i) 0))
  (dotimes (i 2) (setf (aref (sif-bank-size f) i) 0))
  (dotimes (i 32) (setf (aref (sif-sampler-dim f) i) 0 (aref (sif-sampler-flags f) i) 0))
  nil)

(defun shade-iface-copy (dst src)
  "copy shade-iface SRC into DST in place"
  (declare (type shade-iface dst src))
  (setf (sif-stage dst) (sif-stage src)
        (sif-in-used dst) (sif-in-used src) (sif-out-used dst) (sif-out-used src)
        (sif-sampler-used dst) (sif-sampler-used src)
        (sif-kills dst) (sif-kills src) (sif-derivatives dst) (sif-derivatives src)
        (sif-reads-color dst) (sif-reads-color src) (sif-early-z dst) (sif-early-z src)
        (sif-gs-in-prim dst) (sif-gs-in-prim src)
        (sif-gs-out-prim dst) (sif-gs-out-prim src)
        (sif-gs-max-verts dst) (sif-gs-max-verts src)
        (sif-gs-invocations dst) (sif-gs-invocations src)
        (sif-gs-stream-mask dst) (sif-gs-stream-mask src)
        (sif-tess-domain dst) (sif-tess-domain src)
        (sif-tess-spacing dst) (sif-tess-spacing src)
        (sif-tess-winding dst) (sif-tess-winding src)
        (sif-tess-point-mode dst) (sif-tess-point-mode src)
        (sif-tess-patch-verts dst) (sif-tess-patch-verts src)
        (sif-tess-patch-attrs dst) (sif-tess-patch-attrs src)
        (sif-mesh-out-topo dst) (sif-mesh-out-topo src)
        (sif-mesh-max-verts dst) (sif-mesh-max-verts src)
        (sif-mesh-max-prims dst) (sif-mesh-max-prims src)
        (sif-mesh-local-size-x dst) (sif-mesh-local-size-x src)
        (sif-mesh-local-size-y dst) (sif-mesh-local-size-y src)
        (sif-mesh-local-size-z dst) (sif-mesh-local-size-z src)
        (sif-task-payload-bytes dst) (sif-task-payload-bytes src))
  (dotimes (i 32)
    (setf (aref (sif-in-kind dst) i) (aref (sif-in-kind src) i)
          (aref (sif-in-index dst) i) (aref (sif-in-index src) i)
          (aref (sif-in-interp dst) i) (aref (sif-in-interp src) i)
          (aref (sif-out-kind dst) i) (aref (sif-out-kind src) i)
          (aref (sif-out-index dst) i) (aref (sif-out-index src) i)))
  (dotimes (i 2) (setf (aref (sif-bank-size dst) i) (aref (sif-bank-size src) i)))
  (dotimes (i 32)
    (setf (aref (sif-sampler-dim dst) i) (aref (sif-sampler-dim src) i)
          (aref (sif-sampler-flags dst) i) (aref (sif-sampler-flags src) i)))
  nil)

(defun shade-iface-input (f slot kind index interp)
  "slot SLOT of F's inputs carries KIND (shade-slot) INDEX, interpolated as INTERP"
  (declare (type shade-iface f) (type u8 slot kind index interp))
  (setf (aref (sif-in-kind f) slot) kind (aref (sif-in-index f) slot) index
        (aref (sif-in-interp f) slot) interp)
  nil)

(defun shade-iface-output (f slot kind index)
  "slot SLOT of F's outputs carries KIND (shade-slot) INDEX"
  (declare (type shade-iface f) (type u8 slot kind index))
  (setf (aref (sif-out-kind f) slot) kind (aref (sif-out-index f) slot) index)
  nil)

(defun shade-iface-clear-use (f)
  "forget what a stage of F used, not what its slots are: a compiler marks the use again"
  (declare (type shade-iface f))
  (setf (sif-in-used f) 0 (sif-out-used f) 0 (sif-sampler-used f) 0
        (sif-kills f) 0 (sif-derivatives f) 0 (sif-reads-color f) 0)
  nil)

(defun shade-iface-default (f stage)
  "F as the interface of a STAGE nobody described: slot S an attribute or a varying S, slot 0 the position; a
   fragment's outputs 0-7 the colours, 8 and 16 the depth"
  (declare (type shade-iface f) (type u8 stage))
  (shade-iface-reset f stage)
  (cond ((= stage (gfx-code shade-stage vertex))
         (dotimes (s (shade-slots))
           (shade-iface-input f s (gfx-code shade-slot attribute) s 0)
           (shade-iface-output f s (if (= s 0) (gfx-code shade-slot position) (gfx-code shade-slot varying)) s)))
        ((= stage (gfx-code shade-stage geometry))
         (setf (sif-gs-in-prim f) (gfx-code topology triangle-list)
               (sif-gs-out-prim f) (gfx-code topology triangle-strip)
               (sif-gs-max-verts f) 3 (sif-gs-invocations f) 1 (sif-gs-stream-mask f) 1)
         (dotimes (s (shade-slots))
           (let ((kind (if (= s 0) (gfx-code shade-slot position) (gfx-code shade-slot varying))))
             (declare (type u8 kind))
             (shade-iface-input f s kind s 0)
             (shade-iface-output f s kind s))))
        ((= stage (gfx-code shade-stage fragment))
         (dotimes (s (shade-slots))
           (shade-iface-input f s (if (= s 0) (gfx-code shade-slot frag-coord) (gfx-code shade-slot varying)) s 0))
         (dotimes (s 8) (shade-iface-output f s (gfx-code shade-slot color) s))
         (shade-iface-output f 8 (gfx-code shade-slot depth) 0)
         (shade-iface-output f 16 (gfx-code shade-slot depth) 0)))
  nil)

;;; ---- the shading machine (reference interpretation) -----------------------------------------------

(defmacro shade-temps () 64)
(defmacro shade-consts () 512)
(defmacro shade-stack () 16)

;; registers are vec4s stored as 4 u32 words, component x first
(defstruct (shade (:conc-name sh-))
  (temp (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (in (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (out (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (const (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2048)))
  (cc (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (addr (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) ; s32 lanes
   :type (simple-array (unsigned-byte 32) (8)))
  ;; control
  (ip 0 :type u32)
  (next 0 :type u32)                    ; the instruction after this one (set by the runner)
  (stack (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (sp 0 :type u8)
  (loop-count (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (loop-index (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) ; s32
   :type (simple-array (unsigned-byte 32) (4)))
  (loop-step (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)  ; s32
   :type (simple-array (unsigned-byte 32) (4)))
  (loop-start (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (loop-end (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (loops 0 :type u8)                    ; loop depth
  ;; structured ifs: where the taken branch's code ends (else) and the construct ends
  (if-else (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (if-end (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (ifs 0 :type u8)
  (base 0 :type u32)                    ; where the program is (a guest address), for programs in memory
  (branch-bits 0 :type u32)             ; static branch booleans (the RSX's transform branch bits)
  (facing 1 :type u1)                   ; fragment: 1 front-facing
  (killed 0 :type u1)
  (done 0 :type u1)
  (steps 0 :type u32)
  ;; which register lanes went through a NaN or an infinity on their way (bit k = component
  ;; k of temporary register i; cc-taint bit i, any lane of condition register i): a lane is
  ;; tainted when an instruction that read a tainted value, or that made a NaN or an infinity
  ;; in it, wrote it. Kept by the fragment-program interpreter for the differential GPU tests,
  ;; which compare such lanes no closer than Vulkan's float environment promises
  (taint (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (cc-taint 0 :type u8)
  (src-taint 0 :type u1))                ; the instruction being run read a tainted value

(defmacro define-shade-bank (name slot)
  (let ((get (intern (format nil "SHADE-~A" name) :core))
        (set (intern (format nil "SHADE-SET-~A" name) :core)))
    `(progn
       (defun ,get (sh i)
         ,(format nil "~(~A~) register I as a vec4" name)
         (declare (type shade sh) (type u32 i))
         (let ((a (,slot sh)) (b (* 4 i)))
           (logior (ash (aref a b) 96) (ash (aref a (+ b 1)) 64) (ash (aref a (+ b 2)) 32) (aref a (+ b 3)))))
       (defun ,set (sh i v)
         ,(format nil "~(~A~) register I := V" name)
         (declare (type shade sh) (type u32 i) (type vec4 v))
         (let ((a (,slot sh)) (b (* 4 i)))
           (setf (aref a b) (lane 32 v 0) (aref a (+ b 1)) (lane 32 v 1)
                 (aref a (+ b 2)) (lane 32 v 2) (aref a (+ b 3)) (lane 32 v 3)))
         nil))))

(define-shade-bank temp sh-temp)
(define-shade-bank in sh-in)
(define-shade-bank out sh-out)
(define-shade-bank const sh-const)
(define-shade-bank cc sh-cc)
(define-shade-bank addr sh-addr)

(defun shade-reset (sh)
  "a fresh invocation: every register 0, outputs (0 0 0 1), control at slot 0"
  (declare (type shade sh))
  (dotimes (i 256) (setf (aref (sh-temp sh) i) 0))
  (dotimes (i 16) (shade-set-out sh i (vec4 0.0 0.0 0.0 1.0)))
  (dotimes (i 8) (setf (aref (sh-cc sh) i) 0 (aref (sh-addr sh) i) 0))
  (setf (sh-ip sh) 0 (sh-next sh) 0 (sh-sp sh) 0 (sh-loops sh) 0 (sh-ifs sh) 0 (sh-killed sh) 0 (sh-done sh) 0
        (sh-steps sh) 0)
  (dotimes (i 64) (setf (aref (sh-taint sh) i) 0))
  (setf (sh-cc-taint sh) 0 (sh-src-taint sh) 0)
  nil)

;;; Hooks: a harness that has textures or neighbouring fragments defines
;;; them again.
(declaim (notinline shade-sample shade-derivative))

(defun shade-sample (sh unit dim coords lod-kind lod dx dy flags)
  "texture UNIT (of dimensionality DIM, a shade-dim code) sampled at COORDS
   (a vec4) with LOD-KIND (shade-lod) and LOD (a float's bits: bias or level) or
   the gradients DX DY (vec4s), FLAGS +shade-sample-...+ -> a vec4. Here: (0 0 0 0)."
  (declare (type shade sh) (type u8 unit dim lod-kind flags) (type vec4 coords dx dy) (type u32 lod)
           (ignorable sh unit dim coords lod-kind lod dx dy flags))
  0)

;;; Textures by a machine's handle. A GPU whose programs name a texture
;;; and its sampler by a number of its own (Maxwell's handle: a texture
;;; header's index and a sampler's, src/dev/gpu/nvgpu/tic.lisp) samples
;;; through these, one component at a time: K (0 to 3, x y z w) of the
;;; result, as its bits (a float's, or an integer's for an integer
;;; texture). DIM is a shade-dim code, FLAGS +shade-sample-...+; X Y Z are
;;; the coordinates (the layer of an array after the last of DIM), REF the
;;; depth reference of a shadow compare, LOD the bias or the level that
;;; LOD-KIND names (floats' bits). A FETCH takes integer coordinates and an
;;; integer level (OpImageFetch, [SPIRV] 3.37.10); a GATHER the component
;;; COMP of the four texels a bilinear sample reads (OpImageGather). They
;;; are pure: the same arguments give the same bits, so a translator takes
;;; the four components of one sample from one host sample. Here each is 0;
;;; a harness with textures defines them again.
(declaim (notinline shade-tex-sample shade-tex-sample4 shade-tex-fetch shade-tex-gather shade-tex-query shade-tex-grad shade-tex-lod shade-surf-load shade-surf-store shade-surf-atom
                    shade-mesh-set-counts shade-mesh-emit-prim shade-mesh-out-store shade-mesh-prim-store shade-task-emit-mesh
                    shade-atomic-global shade-atomic-global-cas shade-atomic-shared shade-atomic-shared-cas
                    shade-atomic-global-void shade-atomic-global-cas-void shade-atomic-shared-void shade-atomic-shared-cas-void))
(defun shade-atomic-global-void (op lo hi off val)
  "Effect-only 32-bit global integer atomic (RED or RZ-discarded ATOM/ATOMG)."
  (shade-atomic-global op lo hi off val) nil)
(defun shade-atomic-global-cas-void (lo hi off cmp val)
  "Effect-only 32-bit global atomic CAS (RZ-discarded ATOM.CAS)."
  (shade-atomic-global-cas lo hi off cmp val) nil)
(defun shade-atomic-shared-void (op addr val)
  "Effect-only 32-bit shared-memory integer atomic (RZ-discarded ATOMS)."
  (shade-atomic-shared op addr val) nil)
(defun shade-atomic-shared-cas-void (addr cmp val)
  "Effect-only 32-bit shared-memory atomic CAS (RZ-discarded ATOMS.CAS)."
  (shade-atomic-shared-cas addr cmp val) nil)

(declaim (type (simple-array (unsigned-byte 32) (25600)) *shade-shared*)
         (type (unsigned-byte 32) *shade-shared-words*))
(defvar *shade-shared* (make-array 25600 :element-type '(unsigned-byte 32) :initial-element 0)
  "backing workgroup shared memory for reference atomic interpreters")
(defvar *shade-shared-words* 25600 "active word count of *SHADE-SHARED*")

(defun shade-atomic-step (op old val)
  "32-bit integer atomic RMW op (0 ADD, 1 AND, 2 OR, 3 XOR, 4 SMIN, 5 SMAX, 6 UMIN, 7 UMAX, 8 EXCH, 9 INC, 10 DEC) -> new u32."
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) old val))
  (case op
    (0 (rmw-op :add 32 old val))
    (1 (rmw-op :and 32 old val))
    (2 (rmw-op :or 32 old val))
    (3 (rmw-op :xor 32 old val))
    (4 (rmw-op :smin 32 old val))
    (5 (rmw-op :smax 32 old val))
    (6 (rmw-op :umin 32 old val))
    (7 (rmw-op :umax 32 old val))
    (8 val)
    (9 (if (>= old val) 0 (wrap 32 (+ old 1))))
    (10 (if (or (= old 0) (> old val)) val (wrap 32 (- old 1))))
    (t val)))

(defvar *shade-atomic-readonly* nil
  "When non-NIL (during isel verify plan evaluation before guest execution), shade-atomic-* return old without mutating memory.")

(declaim (notinline shade-global-ea))
(defmacro define-shade-global-ea ()
  "Define SHADE-GLOBAL-EA for the active build's :host-map (:flat, (:xor k), or :r4o28 + :mem-alias-check)."
  (let ((map (host-map-kind)))
    `(defun shade-global-ea (ea)
       (declare (type (unsigned-byte 64) ea))
       ,(cond ((eq map :flat) 'ea)
              ((consp map) `(ldb (byte 32 0) (logxor ea ,(second map))))
              ((member :mem-alias-check (build-features))
               `(progn (unless (= (ldb (byte 32 28) ea) 0) (host-mem-alias ea))
                       (host-ea-r4o28 ea)))
              (t '(host-ea-r4o28 ea))))))
(define-shade-global-ea)

(defun shade-atomic-global (op lo hi off val)
  "32-bit global atomic RMW OP (0..10: ADD/AND/OR/XOR/SMIN/SMAX/UMIN/UMAX/EXCH/INC/DEC) at 64-bit byte address (LO + (HI<<32) + sext32(OFF)) -> old u32."
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) lo hi off val))
  (let* ((ea (logand (wrap 64 (+ (logior lo (ash (the (unsigned-byte 64) hi) 32)) (sext 32 off))) #xFFFFFFFFFFFFFFFC))
         (ha (shade-global-ea ea))
         (old (mem-read 32 ha :le))
         (new (shade-atomic-step op old val)))
    (declare (type (unsigned-byte 64) ea) (type (unsigned-byte 32) old new))
    (unless *shade-atomic-readonly* (mem-write 32 ha new :le))
    old))

(defun shade-atomic-global-cas (lo hi off cmp val)
  "32-bit global atomic CAS at 64-bit byte address (LO + (HI<<32) + sext32(OFF)) -> old u32."
  (declare (type (unsigned-byte 32) lo hi off cmp val))
  (let* ((ea (logand (wrap 64 (+ (logior lo (ash (the (unsigned-byte 64) hi) 32)) (sext 32 off))) #xFFFFFFFFFFFFFFFC))
         (ha (shade-global-ea ea))
         (old (mem-read 32 ha :le)))
    (declare (type (unsigned-byte 64) ea) (type (unsigned-byte 32) old))
    (when (and (not *shade-atomic-readonly*) (= old cmp)) (mem-write 32 ha val :le))
    old))

(defun shade-atomic-shared (op addr val)
  "32-bit workgroup shared atomic RMW OP (0..10: ADD/AND/OR/XOR/SMIN/SMAX/UMIN/UMAX/EXCH/INC/DEC) at byte address ADDR -> old u32."
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) addr val))
  (let* ((i (mod (ash addr -2) *shade-shared-words*))
         (old (aref *shade-shared* i))
         (new (shade-atomic-step op old val)))
    (declare (type (unsigned-byte 32) i old new))
    (unless *shade-atomic-readonly* (setf (aref *shade-shared* i) new))
    old))

(defun shade-atomic-shared-cas (addr cmp val)
  "32-bit workgroup shared atomic CAS at byte address ADDR -> old u32."
  (declare (type (unsigned-byte 32) addr cmp val))
  (let* ((i (mod (ash addr -2) *shade-shared-words*))
         (old (aref *shade-shared* i)))
    (declare (type (unsigned-byte 32) i old))
    (when (and (not *shade-atomic-readonly*) (= old cmp)) (setf (aref *shade-shared* i) val))
    old))

(defun shade-surf-load (k handle dim raw x y z)
  "component K of surface HANDLE at integer X Y Z (DIM: 1 buffer, 3 2d, 4 2d-array, 5 3d; RAW 1 for unformatted) -> its bits. Here 0"
  (declare (type u8 k dim raw) (type u32 handle x y z) (ignorable k handle dim raw x y z))
  0)

(defun shade-surf-store (handle dim mask x y z c0 c1 c2 c3)
  "store components C0..C3 masked by MASK into surface HANDLE at integer X Y Z (DIM: 1 1d, 3 2d, 4 2d-array, 5 3d) -> nil"
  (declare (type u8 dim mask) (type u32 handle x y z c0 c1 c2 c3) (ignorable handle dim mask x y z c0 c1 c2 c3))
  nil)

(defun shade-surf-atom (handle dim op dtype x y z val)
  "atomic OP (0..8) of DTYPE (0/6 u32, 1 s32) with VAL on surface HANDLE at integer X Y Z (DIM: 1/3/4/5) -> old u32. Here 0"
  (declare (type u8 dim op dtype) (type u32 handle x y z val) (ignorable handle dim op dtype x y z val))
  0)

(defun shade-mesh-set-counts (verts prims)
  "declare active output vertex and primitive counts VERTS, PRIMS for a mesh workgroup -> nil"
  (declare (type u32 verts prims) (ignorable verts prims))
  nil)

(defun shade-mesh-emit-prim (pidx v0 v1 v2 n flags)
  "emit primitive PIDX with N (1..3) vertex indices V0..V2 and FLAGS in a mesh workgroup -> nil"
  (declare (type u32 pidx v0 v1 v2 n flags) (ignorable pidx v0 v1 v2 n flags))
  nil)

(defun shade-mesh-out-store (attr vidx val)
  "store word VAL to per-vertex output attribute word ATTR at vertex index VIDX -> nil"
  (declare (type u32 attr vidx val) (ignorable attr vidx val))
  nil)

(defun shade-mesh-prim-store (attr pidx val)
  "store word VAL to per-primitive output attribute word ATTR at primitive index PIDX -> nil"
  (declare (type u32 attr pidx val) (ignorable attr pidx val))
  nil)

(defun shade-task-emit-mesh (gx gy gz payload-bytes)
  "dispatch (GX, GY, GZ) mesh workgroups with PAYLOAD-BYTES of task payload -> nil"
  (declare (type u32 gx gy gz payload-bytes) (ignorable gx gy gz payload-bytes))
  nil)

(defun shade-task-header-ok-p (f)
  "1 when task/mesh SHADE-IFACE F has valid workgroup size (1..128 invocations, z<=64) and payload (<=16384 bytes), else 0."
  (declare (type shade-iface f))
  (let ((lx (sif-mesh-local-size-x f)) (ly (sif-mesh-local-size-y f)) (lz (sif-mesh-local-size-z f))
        (pb (sif-task-payload-bytes f)))
    (declare (type u32 lx ly lz pb))
    (if (and (> lx 0) (<= lx 128) (> ly 0) (<= ly 128) (> lz 0) (<= lz 64)
             (<= (* (* lx ly) lz) 128) (<= pb 16384))
        1 0)))

(defun shade-mesh-header-ok-p (f allow-points)
  "1 when mesh SHADE-IFACE F has valid output topology, 1..256 vertex/primitive bounds, and host-safe workgroup/payload, else 0."
  (declare (type shade-iface f) (type u32 allow-points))
  (let ((topo (sif-mesh-out-topo f)) (mv (sif-mesh-max-verts f)) (mp (sif-mesh-max-prims f)))
    (declare (type u32 topo mv mp))
    (if (and (= (shade-task-header-ok-p f) 1)
             (or (= topo (gfx-code mesh-topo lines)) (= topo (gfx-code mesh-topo triangles))
                 (and (= allow-points 1) (= topo (gfx-code mesh-topo points))))
             (> mv 0) (<= mv 256) (> mp 0) (<= mp 256))
        1 0)))

(defun shade-mesh-slot-ok-p (prim-p kind)
  "1 when SHADE-SLOT KIND is a supported mesh per-vertex (PRIM-P=0) or per-primitive (PRIM-P=1) output, else 0."
  (declare (type u32 prim-p kind))
  (if (if (= prim-p 0)
          (or (= kind (gfx-code shade-slot position)) (= kind (gfx-code shade-slot point-size))
              (= kind (gfx-code shade-slot varying)))
          (or (= kind (gfx-code shade-slot mesh-cull-prim)) (= kind (gfx-code shade-slot layer))
              (= kind (gfx-code shade-slot viewport-index)) (= kind (gfx-code shade-slot varying))))
      1 0))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(shade-task-header-ok-p shade-mesh-slot-ok-p) :core))

(defun shade-tex-sample (k handle dim lod-kind flags x y z ref lod)
  "component K of texture HANDLE sampled at X Y Z (REF, LOD: above) -> its bits. Here 0"
  (declare (type u8 k dim lod-kind flags) (type u32 handle x y z ref lod)
           (ignorable k handle dim lod-kind flags x y z ref lod))
  0)

(defun shade-tex-sample4 (k handle dim lod-kind flags x y z w ref lod)
  "component K of cube-array / 4-coordinate texture HANDLE sampled at X Y Z W (REF, LOD: above) -> its bits. Here 0"
  (declare (type u8 k dim lod-kind flags) (type u32 handle x y z w ref lod)
           (ignorable k handle dim lod-kind flags x y z w ref lod))
  0)

(defun shade-tex-fetch (k handle dim flags x y z lod)
  "component K of the texel of HANDLE at the integer X Y Z of level LOD (integers) -> its bits. Here 0"
  (declare (type u8 k dim flags) (type u32 handle x y z lod) (ignorable k handle dim flags x y z lod))
  0)

(defun shade-tex-gather (k handle dim flags comp x y z ref)
  "component COMP of texel K (of the four a bilinear sample at X Y Z reads, in OpImageGather's order) of HANDLE
   -> its bits (a shadow compare's result with +shade-sample-shadow+). Here 0"
  (declare (type u8 k dim flags comp) (type u32 handle x y z ref) (ignorable k handle dim flags comp x y z ref))
  0)

(defun shade-tex-query (k handle lod)
  "component K (0 width, 1 height, 2 depth/layers, 3 mipmap levels) of texture HANDLE at integer level LOD -> its
   uint bits. Here 0"
  (declare (type u8 k) (type u32 handle lod) (ignorable k handle lod))
  0)

(defun shade-tex-grad (k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2)
  "component K of texture HANDLE sampled at float coords X Y Z with explicit derivatives DX0..DX2 along X
   and DY0..DY2 along Y -> its bits. Here 0 (UNVERIFIED)"
  (declare (type u8 k dim flags) (type u32 handle x y z dx0 dx1 dx2 dy0 dy1 dy2)
           (ignorable k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2))
  0)

(defun shade-tex-lod (k handle dim flags x y z)
  "component K (0 unclamped lambda 8.8, 1 clamped mip 8.8, 2..3 zero) of texture HANDLE LOD query at
   float coords X Y Z -> its uint bits. Here 0 (UNVERIFIED)"
  (declare (type u8 k dim flags) (type u32 handle x y z) (ignorable k handle dim flags x y z))
  0)

(defun shade-derivative (sh v axis)
  "the screen-space derivative of V along AXIS (0 x, 1 y) -> a vec4. One
   invocation alone has no neighbours: here 0."
  (declare (type shade sh) (type vec4 v) (type u1 axis) (ignorable sh v axis))
  0)

;;; Quad-lane exchange primitives (2x2 pixel/subgroup quad). Reference interpreters
;;; populate *SHADE-LANE*, *SHADE-WARP-LANES* and *SHADE-WARP-VALS* before running a
;;; warp step; a standalone lane (*SHADE-WARP-LANES* = 0) gets its own value X back.
(declaim (type (unsigned-byte 5) *shade-lane*)
         (type (unsigned-byte 32) *shade-warp-lanes*)
         (type (simple-array (unsigned-byte 32) (32)) *shade-warp-vals*))
(defvar *shade-lane* 0 "current invocation lane id (0..31) for reference warp interpreters")
(defvar *shade-warp-lanes* 0 "active lane mask for the current warp exchange (0 for a lone lane)")
(defvar *shade-warp-vals* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
  "per-lane 32-bit operand values for the current warp exchange")

(declaim (notinline shade-quad-swap shade-quad-bcast shade-warp-shfl shade-input-v shade-warp-ballot shade-warp-active shade-bar-red))

(defun shade-quad-swap (x dir)
  "32-bit value X exchanged with the 2x2 quad neighbour in direction DIR (0 horiz ^1, 1 vert ^2, 2 diag ^3)"
  (declare (type u32 x) (type u8 dir))
  (let ((src (logxor *shade-lane* (+ (logand dir 3) 1))))
    (declare (type (unsigned-byte 5) src))
    (if (= (bit-at *shade-warp-lanes* src) 1) (aref *shade-warp-vals* src) x)))

(defun shade-quad-bcast (x idx)
  "32-bit value X broadcast from quad lane IDX (0..3) of the current 2x2 quad"
  (declare (type u32 x) (type u8 idx))
  (let ((src (logior (logand *shade-lane* #x1C) (logand idx 3))))
    (declare (type (unsigned-byte 5) src))
    (if (= (bit-at *shade-warp-lanes* src) 1) (aref *shade-warp-vals* src) x)))

(defun shade-warp-shfl (x src)
  "32-bit value X read from lane (SRC & 31) of the 32-lane warp; returns X when that lane is inactive"
  (declare (type u32 x src))
  (let ((s (logand src 31)))
    (declare (type (unsigned-byte 5) s))
    (if (= (bit-at *shade-warp-lanes* s) 1) (aref *shade-warp-vals* s) x)))

(defun shade-input-v (word vertex)
  "32-bit input attribute WORD (0..255) at input VERTEX index (geometry stage; 0 in single-lane interpreter)"
  (declare (type u32 word vertex) (ignore word vertex))
  0)

(defun shade-warp-ballot (pred)
  "32-bit mask of active lanes in the 32-lane warp where PRED is non-zero"
  (declare (type u32 pred))
  (if (= *shade-warp-lanes* 0)
      (if (/= pred 0) (ash 1 *shade-lane*) 0)
      (let ((m 0))
        (declare (type u32 m))
        (dotimes (i 32)
          (when (and (= (bit-at *shade-warp-lanes* i) 1) (/= (aref *shade-warp-vals* i) 0))
            (setq m (logior m (ash 1 i)))))
        m)))

(defun shade-warp-active ()
  "32-bit mask of active lanes in the 32-lane warp"
  (if (= *shade-warp-lanes* 0) (ash 1 *shade-lane*) *shade-warp-lanes*))

(defun shade-bar-red (op pred)
  "Workgroup barrier + predicate reduction (OP: 0 POPC, 1 AND, 2 OR) on PRED (non-zero = true); single-lane reference returns 1 or 0"
  (declare (type u32 op pred) (ignore op))
  (if (/= pred 0) 1 0))

;; the accessors of the two structs are vocabulary too
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sif-stage sif-in-kind sif-in-index sif-in-interp sif-in-used sif-out-kind sif-out-index
            sif-out-used sif-bank-size sif-sampler-used sif-sampler-dim sif-sampler-flags sif-kills
            sif-derivatives sif-reads-color sif-early-z
            sif-gs-in-prim sif-gs-out-prim sif-gs-max-verts sif-gs-invocations sif-gs-stream-mask
            sif-tess-domain sif-tess-spacing sif-tess-winding sif-tess-point-mode
            sif-tess-patch-verts sif-tess-patch-attrs
            sif-mesh-out-topo sif-mesh-max-verts sif-mesh-max-prims
            sif-mesh-local-size-x sif-mesh-local-size-y sif-mesh-local-size-z sif-task-payload-bytes
            sh-temp sh-in sh-out sh-const sh-cc sh-addr sh-ip sh-next sh-stack sh-sp sh-loop-count
            sh-loop-index sh-loop-step sh-loop-start sh-loop-end sh-loops sh-if-else sh-if-end sh-ifs sh-base
            sh-branch-bits sh-facing
            sh-killed sh-done sh-steps sh-taint sh-cc-taint sh-src-taint)
          :core))

;;; ---- packing: four or two components in one 32-bit word, component x lowest -----------------
;;; As GLSL.std.450's Pack/Unpack instructions define them [GLSL450]; sRGB [SRGB].

(defun f32-round-even (x)
  "the float X (bits) rounded to the nearest whole number, ties to even, as an integer (|X| < 2^31)"
  (declare (type u32 x))
  (fcvt-to-int :f32 :rne x -2147483648 2147483647))

(defun shade-pack-unorm8 (v)
  "GLSL packUnorm4x8: round(clamp(c, 0, 1) * 255) per component, x in bits 0..7"
  (declare (type vec4 v))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (k 4 r)
      (setq r (logior r (ash (f32-round-even (fmul :f32 :rne (fsat (vec4-ref v k)) (fconst :f32 255.0)))
                             (* 8 k)))))))

(defun shade-pack-snorm8 (v)
  "GLSL packSnorm4x8: round(clamp(c, -1, 1) * 127) per component, two's complement bytes; a NaN as 0"
  (declare (type vec4 v))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (k 4 r)
      (let* ((x (vec4-ref v k))
             (c (if (fnan-p :f32 x) 0 (fclamp x (fconst :f32 -1.0) (fconst :f32 1.0)))))
        (setq r (logior r (ash (wrap 8 (f32-round-even (fmul :f32 :rne c (fconst :f32 127.0)))) (* 8 k))))))))

(defun shade-pack-unorm16 (v)
  "GLSL packUnorm2x16 of x and y"
  (declare (type vec4 v))
  (logior (f32-round-even (fmul :f32 :rne (fsat (vec4-ref v 0)) (fconst :f32 65535.0)))
          (ash (f32-round-even (fmul :f32 :rne (fsat (vec4-ref v 1)) (fconst :f32 65535.0))) 16)))

(defun shade-pack-half (v)
  "GLSL packHalf2x16 of x and y"
  (declare (type vec4 v))
  (logior (fcvt :f16 :f32 :rne (vec4-ref v 0)) (ash (fcvt :f16 :f32 :rne (vec4-ref v 1)) 16)))

;; the unsigned integer I over D (a constant), a float
(defmacro shade-unorm (i d) `(fdiv :f32 :rne (int-to-f :f32 :rne ,i) (fconst :f32 ,d)))

(defun shade-unpack-unorm8 (u)
  (declare (type u32 u))
  (vec4-bits (shade-unorm (ldb (byte 8 0) u) 255.0) (shade-unorm (ldb (byte 8 8) u) 255.0)
        (shade-unorm (ldb (byte 8 16) u) 255.0) (shade-unorm (ldb (byte 8 24) u) 255.0)))

(defun shade-unpack-snorm8 (u)
  "max(-1, b / 127) per signed byte"
  (declare (type u32 u))
  (vlanes 32 (k) (let ((q (fdiv :f32 :rne (int-to-f :f32 :rne (sext 8 (ldb (byte 8 (* 8 k)) u))) (fconst :f32 127.0))))
                   (if (= (flt :f32 q (fconst :f32 -1.0)) 1) (fconst :f32 -1.0) q))))

(defun shade-unpack-unorm16 (u)
  "x y x y"
  (declare (type u32 u))
  (let ((x (shade-unorm (ldb (byte 16 0) u) 65535.0)) (y (shade-unorm (ldb (byte 16 16) u) 65535.0)))
    (vec4-bits x y x y)))

(defun shade-unpack-half (u)
  "x y x y"
  (declare (type u32 u))
  (let ((x (fcvt :f32 :f16 :rne (ldb (byte 16 0) u))) (y (fcvt :f32 :f16 :rne (ldb (byte 16 16) u))))
    (vec4-bits x y x y)))

(defun shade-srgb-encode (c)
  "linear to sRGB of one component (bits), clamped to [0, 1] first"
  (declare (type u32 c))
  (let ((c (fsat c)))
    (if (= (fle :f32 c (fconst :f32 0.0031308)) 1)
        (fmul :f32 :rne c (fconst :f32 12.92))
        (fsub :f32 :rne (fmul :f32 :rne (fconst :f32 1.055) (fpow :f32 c (fdiv :f32 :rne (fconst :f32 1.0) (fconst :f32 2.4))))
              (fconst :f32 0.055)))))

(defun shade-srgb-decode (c)
  "sRGB to linear of one component (bits)"
  (declare (type u32 c))
  (if (= (fle :f32 c (fconst :f32 0.04045)) 1)
      (fdiv :f32 :rne c (fconst :f32 12.92))
      (fpow :f32 (fdiv :f32 :rne (fadd :f32 :rne c (fconst :f32 0.055)) (fconst :f32 1.055)) (fconst :f32 2.4))))
