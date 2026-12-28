;;;; shade.lisp - the abstract programmable pipeline (src/core/shade.lisp) spelled in SPIR-V, at run time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/isa/vk says what Vulkan commands do to the abstract graphics state;
;;;; this file says how SPIR-V realises the abstract programmable pipeline,
;;;; for any guest: a SPV-SHADER is one stage's module being written, and its
;;;; functions are the vocabulary of core/shade.lisp as SPIR-V instructions:
;;;;
;;;;   values      vec4s are v4f32 ids; swizzles are OpVectorShuffle,
;;;;               write masks a shuffle of old and new, conditional lanes an
;;;;               OpSelect on a v4bool, constants cached OpConstant(Composite)s
;;;;   registers   banks of Private v4f32 variables made on first use
;;;;               (temporaries, condition registers, outputs), address
;;;;               registers v4i32
;;;;   interface   input and output slots (SHADE-IFACE) become Input/Output
;;;;               variables with Location or BuiltIn decorations, made on
;;;;               first use and listed by the entry point at the end;
;;;;               uniform banks are Uniform blocks of vec4 arrays in
;;;;               descriptor set 1 (binding = bank); texture unit u is a
;;;;               combined image sampler in set 0, binding u
;;;;   control     labels, structured selections and loops, discard
;;;;
;;;; A guest translator (src/isel/rsxspv.lisp) drives it; what each guest
;;;; operation becomes is matched there. Everything here is static Lisp: it
;;;; runs (lowered to C) whenever a program is translated. SPIR-V 1.0,
;;;; Logical/GLSL450, for Vulkan 1.0.

(in-package :isa.spirv)

;; per module: constants cached, Private variables per bank, interface slots
(defmacro sps-consts () 128)
(defmacro sps-images () 16)

(defstruct (spv-shader (:conc-name sps-))
  (m (make-spv-module) :type spv-module)
  (iface (make-shade-iface) :type shade-iface)
  (stage 0 :type u8)
  (main 0 :type u32)
  (glsl-id 0 :type u32)
  ;; types
  (t-void 0 :type u32) (t-fn 0 :type u32) (t-bool 0 :type u32) (t-f32 0 :type u32) (t-i32 0 :type u32)
  (t-u32 0 :type u32) (t-v2f32 0 :type u32) (t-v3f32 0 :type u32) (t-v4f32 0 :type u32)
  (t-v4bool 0 :type u32) (t-v4i32 0 :type u32) (t-v2u32 0 :type u32) (t-v2i32 0 :type u32) (t-v3u32 0 :type u32)
  (t-v4u32 0 :type u32) (t-u32-pair 0 :type u32) (t-f64 0 :type u32)
  (p-priv-v4f32 0 :type u32) (p-priv-v4i32 0 :type u32) (p-priv-i32 0 :type u32) (p-priv-bool 0 :type u32)
  (p-in-v4f32 0 :type u32) (p-out-v4f32 0 :type u32) (p-in-bool 0 :type u32) (p-in-u32 0 :type u32) (p-out-f32 0 :type u32)
  (p-uni-v4f32 0 :type u32) (p-func-v4f32 0 :type u32)
  ;; constants: (kind << 32 | bits) -> id; kind 0 f32, 1 v4f32 splat, 2 i32, 3 u32, 4 bool
  (const-key (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (128)))
  (const-id (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (const-n 0 :type u32)
  ;; banks of Private variables (0: not made yet)
  (temp (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (temp-mixed (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (cc (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2)))
  (addr (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2)))
  (out (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (half (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (96)))
  ;; interface variables per slot (0: not made yet)
  (in-var (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (out-var (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (bank-var (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2)))
  ;; texture units: the variable, its OpVariable position in :types, its sampled-image type,
  ;; and whether the unit has only been declared provisionally by SPS-TEX-QUERY
  (sampler-var (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (sampler-var-pos (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (sampler-type (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (image-type (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (sampler-query-only (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  ;; provisional TXQ sites awaiting a later SPS-TEX-UNIT on the same unit (at most 32)
  (txq-n 0 :type u32)
  (txq-unit (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (txq-load-pos (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (txq-img-pos (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (txq-qsz-pos (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (txq-h-pos (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (txq-d-pos (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (txq-sz-id (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (txq-h-id (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (txq-d-id (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  ;; image types are declared once per dimensionality, depth and layering: (arrayed * 8 + dim * 2 + shadow) ->
  ;; image, sampled image
  (dim-image (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (dim-sampled (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  ;; the block being written is terminated (a branch was emitted); a function is open
  (closed 0 :type u1)
  (fn-open 0 :type u1)
  (clip-capability 0 :type u1)
  ;; a test harness: the stage runs as a compute shader whose invocation g
  ;; reads input slot s from d[64 g + s] and writes output slot s to
  ;; d[64 g + 32 + s] of a storage buffer (set 2, binding 0); a kill sets
  ;; d[64 g + 63] to 1 and returns. Fragment stages without derivatives or
  ;; implicit levels can then be compared with a reference interpreter.
  (harness 0 :type u1)
  ;; declare SignedZeroInfNanPreserve for f32 (SPV_KHR_float_controls): the
  ;; guest's IEEE infinities and NaNs kept, as the translator matched them
  (nan-preserve 0 :type u1)
  ;; declare a denormal mode for f32 (SPV_KHR_float_controls): 0 none (the
  ;; device's default, either), 1 DenormPreserve, 2 DenormFlushToZero
  (denorm 0 :type u8)
  ;; declare the capability FMAKHR (SPV_KHR_fma, [SPVFMA]): the module may compute with OpFmaKHR
  (fma 0 :type u1)
  ;; a compute stage (SPS-BEGIN-COMPUTE): GLCompute with LocalSize LOCAL-X/Y/Z; its storage images
  ;; (SPS-STORAGE-IMAGE: set 0, binding 20 + k) and their image types
  (compute 0 :type u1)
  (local-x 1 :type u32) (local-y 1 :type u32) (local-z 1 :type u32)
  (storage-var (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (storage-type (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (storage-format (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (ssbo 0 :type u32)
  (gid 0 :type u32)
  (failed 0 :type u1))                  ; something the guest asked for cannot be expressed

(defun sps-clear-module (m)
  (declare (type spv-module m))
  (setf (spvm-cap-n m) 0 (spvm-ext-n m) 0 (spvm-import-n m) 0 (spvm-model-n m) 0 (spvm-entry-n m) 0
        (spvm-mode-n m) 0 (spvm-debug-n m) 0 (spvm-annot-n m) 0 (spvm-types-n m) 0 (spvm-code-n m) 0
        (spvm-bound m) 1 (spvm-pv-in m) 0 (spvm-pv-out m) 0 (spvm-pv-caps m) 0 (spvm-overflow m) 0)
  nil)

;; (glsl-inst Name): the GLSL.std.450 instruction number, at expansion time
(defmacro glsl-inst (name) (spvi-opcode (spv-find-inst (symbol-name name) "GLSL.std.450")))

;; (sps-glsl sh Name type args...): an extended instruction -> its id
(defmacro sps-glsl (sh name type &rest args)
  (let ((s (gensym "SH")))
    `(let ((,s ,sh))
       (spv-op (sps-m ,s) OpExtInst ,type :new (sps-glsl-set ,s) (glsl-inst ,name) ,@args))))

(defun sps-glsl-set (sh) (declare (type spv-shader sh)) (sps-glsl-id sh))

(defun sps-begin (sh stage)
  "start the module of a STAGE (a shade-stage code) shader: header, types, main"
  (declare (type spv-shader sh) (type u8 stage))
  (let ((m (sps-m sh)))
    (sps-clear-module m)
    (shade-iface-reset (sps-iface sh) stage)
    (setf (sps-stage sh) stage (sps-const-n sh) 0 (sps-closed sh) 0 (sps-clip-capability sh) 0 (sps-failed sh) 0
          (sps-ssbo sh) 0 (sps-gid sh) 0 (sps-compute sh) 0 (sps-txq-n sh) 0)
    (dotimes (i 4) (setf (aref (sps-storage-var sh) i) 0 (aref (sps-storage-type sh) i) 0))
    (dotimes (i 64) (setf (aref (sps-temp sh) i) 0 (aref (sps-temp-mixed sh) i) 0))
    (dotimes (i 2) (setf (aref (sps-cc sh) i) 0 (aref (sps-addr sh) i) 0 (aref (sps-bank-var sh) i) 0))
    (dotimes (i 16) (setf (aref (sps-out sh) i) 0))
    (dotimes (i 96) (setf (aref (sps-half sh) i) 0))
    (dotimes (i 32) (setf (aref (sps-in-var sh) i) 0 (aref (sps-out-var sh) i) 0))
    (dotimes (i 32) (setf (aref (sps-sampler-var sh) i) 0 (aref (sps-sampler-var-pos sh) i) 0
                          (aref (sps-sampler-type sh) i) 0 (aref (sps-image-type sh) i) 0
                          (aref (sps-sampler-query-only sh) i) 0))
    (dotimes (i 32) (setf (aref (sps-dim-image sh) i) 0 (aref (sps-dim-sampled sh) i) 0))
    (spv-op m OpCapability 'Shader)
    (setf (sps-glsl-id sh) (spv-op m OpExtInstImport :new "GLSL.std.450"))
    (spv-op m OpMemoryModel 'Logical 'GLSL450)
    (setf (sps-main sh) (spv-id m))
    (let* ((void (spv-op m OpTypeVoid :new)) (f32 (spv-op m OpTypeFloat :new 32))
           (i32 (spv-op m OpTypeInt :new 32 1)) (u32 (spv-op m OpTypeInt :new 32 0))
           (bool (spv-op m OpTypeBool :new)) (v4 (spv-op m OpTypeVector :new f32 4))
           (v4i (spv-op m OpTypeVector :new i32 4)))
      (setf (sps-t-void sh) void (sps-t-fn sh) (spv-op m OpTypeFunction :new void)
            (sps-t-bool sh) bool (sps-t-f32 sh) f32 (sps-t-i32 sh) i32 (sps-t-u32 sh) u32
            (sps-t-v2f32 sh) (spv-op m OpTypeVector :new f32 2) (sps-t-v3f32 sh) (spv-op m OpTypeVector :new f32 3)
            (sps-t-v4f32 sh) v4 (sps-t-v4bool sh) (spv-op m OpTypeVector :new bool 4) (sps-t-v4i32 sh) v4i
            (sps-t-v2u32 sh) (spv-op m OpTypeVector :new u32 2) (sps-t-v2i32 sh) (spv-op m OpTypeVector :new i32 2)
            (sps-t-v3u32 sh) 0 (sps-t-v4u32 sh) 0 (sps-t-u32-pair sh) 0 (sps-t-f64 sh) 0
            (sps-p-priv-v4f32 sh) (spv-op m OpTypePointer :new 'Private v4)
            (sps-p-priv-v4i32 sh) (spv-op m OpTypePointer :new 'Private v4i)
            (sps-p-priv-i32 sh) (spv-op m OpTypePointer :new 'Private i32)
            (sps-p-priv-bool sh) (spv-op m OpTypePointer :new 'Private bool)
            (sps-p-in-v4f32 sh) (spv-op m OpTypePointer :new 'Input v4)
            (sps-p-out-v4f32 sh) (spv-op m OpTypePointer :new 'Output v4)
            (sps-p-in-bool sh) (spv-op m OpTypePointer :new 'Input bool)
            (sps-p-in-u32 sh) 0
            (sps-p-out-f32 sh) (spv-op m OpTypePointer :new 'Output f32)
            (sps-p-uni-v4f32 sh) (spv-op m OpTypePointer :new 'Uniform v4)
            (sps-p-func-v4f32 sh) (spv-op m OpTypePointer :new 'Function v4)))
    (spv-op m OpFunction (sps-t-void sh) (sps-main sh) 'None (sps-t-fn sh))
    (spv-op m OpLabel :new)
    (setf (sps-fn-open sh) 1)
    nil))

(defun sps-begin-compute (sh x y z)
  "start the module of a compute shader of X x Y x Z invocations a workgroup (GLCompute, LocalSize).
   Its stage is the vertex stage's for what the vocabulary asks of a stage (samples take explicit levels)"
  (declare (type spv-shader sh) (type u32 x y z))
  (sps-begin sh (gfx-code shade-stage vertex))
  (setf (sps-compute sh) 1 (sps-local-x sh) (max x 1) (sps-local-y sh) (max y 1) (sps-local-z sh) (max z 1))
  nil)

(defun sps-end-function (sh)
  "end the function being written (a return if its last block is open)"
  (declare (type spv-shader sh))
  (when (= (sps-fn-open sh) 1)
    (when (= (sps-closed sh) 0) (spv-op (sps-m sh) OpReturn))
    (spv-op (sps-m sh) OpFunctionEnd)
    (setf (sps-fn-open sh) 0 (sps-closed sh) 1))
  nil)

(defun sps-begin-function (sh id)
  "start the function ID (void, no parameters), after the one being written"
  (declare (type spv-shader sh) (type u32 id))
  (sps-end-function sh)
  (spv-op (sps-m sh) OpFunction (sps-t-void sh) id 'None (sps-t-fn sh))
  (spv-op (sps-m sh) OpLabel :new)
  (setf (sps-fn-open sh) 1 (sps-closed sh) 0)
  nil)

(defun sps-call (sh id)
  "call the function ID"
  (declare (type spv-shader sh) (type u32 id))
  (spv-op (sps-m sh) OpFunctionCall (sps-t-void sh) :new id)
  nil)

;;; ---- constants -----------------------------------------------------------------------------------

(defun sps-const (sh kind bits)
  "the id of a constant: KIND 0 f32, 1 v4f32 splat, 2 i32, 3 u32, 4 bool; BITS its value"
  (declare (type spv-shader sh) (type u8 kind) (type u32 bits))
  (let ((key (logior (ash kind 32) bits)) (m (sps-m sh)))
    (dotimes (i (sps-const-n sh))
      (when (= (aref (sps-const-key sh) i) key)
        (return-from sps-const (aref (sps-const-id sh) i))))
    (let ((id (case kind
                (0 (spv-op m OpConstant (sps-t-f32 sh) :new bits))
                (1 (let ((c (sps-const sh 0 bits)))
                     (spv-op m OpConstantComposite (sps-t-v4f32 sh) :new c c c c)))
                (2 (spv-op m OpConstant (sps-t-i32 sh) :new bits))
                (3 (spv-op m OpConstant (sps-t-u32 sh) :new bits))
                (otherwise (if (= bits 0)
                               (spv-op m OpConstantFalse (sps-t-bool sh) :new)
                               (spv-op m OpConstantTrue (sps-t-bool sh) :new))))))
      (when (< (sps-const-n sh) (sps-consts))
        (setf (aref (sps-const-key sh) (sps-const-n sh)) key (aref (sps-const-id sh) (sps-const-n sh)) id
              (sps-const-n sh) (+ (sps-const-n sh) 1)))
      id)))

(defun sps-iconst4 (sh bits)
  "the id of a v4i32 constant of BITS in every component (kept with SPS-CONST's, as kind 5)"
  (declare (type spv-shader sh) (type u32 bits))
  (let ((key (logior (ash 5 32) bits)))
    (dotimes (i (sps-const-n sh))
      (when (= (aref (sps-const-key sh) i) key)
        (return-from sps-iconst4 (aref (sps-const-id sh) i))))
    (let* ((c (sps-const sh 2 bits)) (id (spv-op (sps-m sh) OpConstantComposite (sps-t-v4i32 sh) :new c c c c)))
      (when (< (sps-const-n sh) (sps-consts))
        (setf (aref (sps-const-key sh) (sps-const-n sh)) key (aref (sps-const-id sh) (sps-const-n sh)) id
              (sps-const-n sh) (+ (sps-const-n sh) 1)))
      id)))

(defun sps-f32 (sh f) (declare (type spv-shader sh) (type single-float f)) (sps-const sh 0 (f32-bits f)))
(defun sps-splat (sh f) (declare (type spv-shader sh) (type single-float f)) (sps-const sh 1 (f32-bits f)))
(defun sps-i32 (sh i) (declare (type spv-shader sh) (type s32 i)) (sps-const sh 2 (wrap 32 i)))
(defun sps-u32 (sh u) (declare (type spv-shader sh) (type u32 u)) (sps-const sh 3 u))

(defun sps-vec4-const (sh x y z w)
  "a v4f32 constant of four floats"
  (declare (type spv-shader sh) (type single-float x y z w))
  (spv-op (sps-m sh) OpConstantComposite (sps-t-v4f32 sh) :new (sps-f32 sh x) (sps-f32 sh y) (sps-f32 sh z)
          (sps-f32 sh w)))

;;; ---- vec4 values ---------------------------------------------------------------------------------

(defun sps-swizzle (sh v sel)
  "V swizzled: component k from (ldb (byte 2 (* 2 k)) SEL); the identity costs nothing"
  (declare (type spv-shader sh) (type u32 v) (type (unsigned-byte 8) sel))
  (if (= sel #b11100100)
      v
      (spv-op (sps-m sh) OpVectorShuffle (sps-t-v4f32 sh) :new v v (ldb (byte 2 0) sel) (ldb (byte 2 2) sel)
              (ldb (byte 2 4) sel) (ldb (byte 2 6) sel))))

(defun sps-merge (sh old new mask)
  "NEW in the components of MASK (a constant mask, bit k = component k), OLD elsewhere"
  (declare (type spv-shader sh) (type u32 old new) (type (unsigned-byte 4) mask))
  (cond ((= mask 15) new)
        ((= mask 0) old)
        (t (spv-op (sps-m sh) OpVectorShuffle (sps-t-v4f32 sh) :new old new
                   (if (logbitp 0 mask) 4 0) (if (logbitp 1 mask) 5 1) (if (logbitp 2 mask) 6 2)
                   (if (logbitp 3 mask) 7 3)))))

(defun sps-select (sh cond a b)
  "A where the v4bool COND holds, B elsewhere"
  (declare (type spv-shader sh) (type u32 cond a b))
  (spv-op (sps-m sh) OpSelect (sps-t-v4f32 sh) :new cond a b))

(defun sps-abs (sh v) (declare (type spv-shader sh) (type u32 v)) (sps-glsl sh FAbs (sps-t-v4f32 sh) v))
(defun sps-neg (sh v)
  (declare (type spv-shader sh) (type u32 v))
  (spv-op (sps-m sh) OpFNegate (sps-t-v4f32 sh) :new v))
(defun sps-clamp (sh v lo hi)
  "V clamped to [LO, HI] (FClamp: a NaN is undefined)"
  (declare (type spv-shader sh) (type u32 v) (type single-float lo hi))
  (sps-glsl sh FClamp (sps-t-v4f32 sh) v (sps-splat sh lo) (sps-splat sh hi)))

(defun sps-sat (sh v)
  "V clamped to [0, 1], a NaN to 0: max(v, 0) as a select (false for a NaN), then min"
  (declare (type spv-shader sh) (type u32 v))
  (let* ((m (sps-m sh)) (zero (sps-splat sh 0.0)) (one (sps-splat sh 1.0))
         (pos (spv-op m OpFOrdGreaterThan (sps-t-v4bool sh) :new v zero))
         (lo (sps-select sh pos v zero))
         (big (spv-op m OpFOrdGreaterThan (sps-t-v4bool sh) :new lo one)))
    (sps-select sh big one lo)))

(defun sps-component (sh v k)
  "component K of V as an f32 id"
  (declare (type spv-shader sh) (type u32 v) (type (unsigned-byte 2) k))
  (spv-op (sps-m sh) OpCompositeExtract (sps-t-f32 sh) :new v k))

(defun sps-splat-of (sh f)
  "an f32 id in every component"
  (declare (type spv-shader sh) (type u32 f))
  (spv-op (sps-m sh) OpCompositeConstruct (sps-t-v4f32 sh) :new f f f f))

(defun sps-vec4-of (sh x y z w)
  "four f32 ids as a vec4"
  (declare (type spv-shader sh) (type u32 x y z w))
  (spv-op (sps-m sh) OpCompositeConstruct (sps-t-v4f32 sh) :new x y z w))

(defun sps-dot (sh n a b)
  "the dot product of the first N components, summed in order (x y z w) -> an f32 id"
  (declare (type spv-shader sh) (type u32 a b) (type (unsigned-byte 3) n))
  (let* ((m (sps-m sh)) (f (sps-t-f32 sh))
         (s (spv-op m OpFMul f :new (sps-component sh a 0) (sps-component sh b 0))))
    (dotimes (k (- n 1) s)
      (setq s (spv-op m OpFAdd f :new s (spv-op m OpFMul f :new (sps-component sh a (+ k 1))
                                                (sps-component sh b (+ k 1))))))))

(defun sps-cond-lanes (sh cc lt eq gt)
  "the v4bool of the lanes where CC (a swizzled vec4 id) compares with 0 as
   LT EQ GT ask; ordered, so a NaN is in no relation; 0 for never"
  (declare (type spv-shader sh) (type u32 cc) (type u1 lt eq gt))
  (let ((m (sps-m sh)) (b (sps-t-v4bool sh)) (z (sps-splat sh 0.0)))
    (case (logior lt (ash eq 1) (ash gt 2))
      (1 (spv-op m OpFOrdLessThan b :new cc z))
      (2 (spv-op m OpFOrdEqual b :new cc z))
      (3 (spv-op m OpFOrdLessThanEqual b :new cc z))
      (4 (spv-op m OpFOrdGreaterThan b :new cc z))
      (5 (spv-op m OpFOrdNotEqual b :new cc z))
      (6 (spv-op m OpFOrdGreaterThanEqual b :new cc z))
      (otherwise 0))))

(defun sps-any (sh lanes)
  "a bool id: any of the v4bool LANES"
  (declare (type spv-shader sh) (type u32 lanes))
  (spv-op (sps-m sh) OpAny (sps-t-bool sh) :new lanes))

(defun sps-bits (sh v)
  "a vec4 as v4i32 bits"
  (declare (type spv-shader sh) (type u32 v))
  (spv-op (sps-m sh) OpBitcast (sps-t-v4i32 sh) :new v))

(defun sps-float-of-bits (sh v)
  (declare (type spv-shader sh) (type u32 v))
  (spv-op (sps-m sh) OpBitcast (sps-t-v4f32 sh) :new v))

;;; ---- Private register banks ----------------------------------------------------------------------

(defun sps-private (sh type)
  "a new Private variable of pointer type TYPE"
  (declare (type spv-shader sh) (type u32 type))
  (spv-op-in (sps-m sh) :types OpVariable type :new 'Private))

(defun sps-private-init (sh type init)
  "a new Private variable of pointer type TYPE initialised to the constant INIT"
  (declare (type spv-shader sh) (type u32 type init))
  (spv-op-in (sps-m sh) :types OpVariable type :new 'Private init))

;; bank 0 temporaries, 1 condition registers, 2 outputs (vertex stage registers), 3 half temporaries
(defun sps-bank-slot (sh vars i init)
  "variable I of a bank whose ids are VARS, made on first use with the constant INIT"
  (declare (type spv-shader sh) (type u32 i init))
  (when (= (aref vars i) 0)
    (setf (aref vars i) (sps-private-init sh (sps-p-priv-v4f32 sh) init)))
  (aref vars i))

(defun sps-reg-var (sh bank i)
  (declare (type spv-shader sh) (type u8 bank) (type u32 i))
  (case bank
    (0 (sps-bank-slot sh (sps-temp sh) i (sps-splat sh 0.0)))
    (1 (sps-bank-slot sh (sps-cc sh) i (sps-splat sh 0.0)))
    (2 (sps-bank-slot sh (sps-out sh) i (sps-vec4-const sh 0.0 0.0 0.0 1.0)))
    (otherwise (sps-bank-slot sh (sps-half sh) i (sps-splat sh 0.0)))))

(defun sps-load (sh bank i)
  "register I of BANK (0 temporary, 1 condition, 2 output, 3 half) -> a vec4 id"
  (declare (type spv-shader sh) (type u8 bank) (type u32 i))
  (spv-op (sps-m sh) OpLoad (sps-t-v4f32 sh) :new (sps-reg-var sh bank i)))

(defun sps-store (sh bank i v)
  (declare (type spv-shader sh) (type u8 bank) (type u32 i v))
  (spv-op (sps-m sh) OpStore (sps-reg-var sh bank i) v)
  nil)

(defun sps-store-masked (sh bank i v mask lanes)
  "register I of BANK := V in the components of MASK where the v4bool LANES
   holds (0: everywhere)"
  (declare (type spv-shader sh) (type u8 bank) (type u32 i v lanes) (type (unsigned-byte 4) mask))
  (unless (= mask 0)
    (let ((new (if (and (= mask 15) (= lanes 0)) v (sps-merge sh (sps-load sh bank i) v mask))))
      (sps-store sh bank i (if (= lanes 0) new (sps-select sh lanes new (sps-load sh bank i))))))
  nil)

(defun sps-addr-var (sh i)
  (declare (type spv-shader sh) (type u32 i))
  (when (= (aref (sps-addr sh) i) 0)
    (let ((z (sps-i32 sh 0)))
      (setf (aref (sps-addr sh) i)
            (sps-private-init sh (sps-p-priv-v4i32 sh)
                              (spv-op (sps-m sh) OpConstantComposite (sps-t-v4i32 sh) :new z z z z)))))
  (aref (sps-addr sh) i))

;;; ---- the test harness's storage buffer ------------------------------------------------------------

(defun sps-v3u32 (sh)
  "the uvec3 type, declared at its first use"
  (declare (type spv-shader sh))
  (when (= (sps-t-v3u32 sh) 0) (setf (sps-t-v3u32 sh) (spv-op (sps-m sh) OpTypeVector :new (sps-t-u32 sh) 3)))
  (sps-t-v3u32 sh))

(defun sps-p-in-u32-of (sh)
  "the type of a pointer to an input uint (VertexIndex, InstanceIndex), declared at its first use: a shader with
   no such input has no unused type"
  (declare (type spv-shader sh))
  (when (= (sps-p-in-u32 sh) 0)
    (setf (sps-p-in-u32 sh) (spv-op (sps-m sh) OpTypePointer :new 'Input (sps-t-u32 sh))))
  (sps-p-in-u32 sh))

(defun sps-v4u32 (sh)
  "the uvec4 type, declared at its first use"
  (declare (type spv-shader sh))
  (when (= (sps-t-v4u32 sh) 0) (setf (sps-t-v4u32 sh) (spv-op (sps-m sh) OpTypeVector :new (sps-t-u32 sh) 4)))
  (sps-t-v4u32 sh))

(defun sps-u32-pair (sh)
  "the struct { u32, u32 } type for OpUMulExtended/OpSMulExtended, declared at first use"
  (declare (type spv-shader sh))
  (when (= (sps-t-u32-pair sh) 0)
    (setf (sps-t-u32-pair sh) (spv-op (sps-m sh) OpTypeStruct :new (sps-t-u32 sh) (sps-t-u32 sh))))
  (sps-t-u32-pair sh))

(defun sps-f64 (sh)
  "the 64-bit float type, declared at first use"
  (declare (type spv-shader sh))
  (when (= (sps-t-f64 sh) 0)
    (setf (sps-t-f64 sh) (spv-op (sps-m sh) OpTypeFloat :new 64)))
  (sps-t-f64 sh))

(defun sps-const64 (sh bits)
  "an f64 constant with 64-bit IEEE payload BITS"
  (declare (type spv-shader sh) (type u64 bits))
  (spv-op (sps-m sh) OpConstant (sps-f64 sh) :new (:u64 bits)))

(defun sps-harness-at (sh offset)
  "a pointer to vec4 64 g + OFFSET of the harness's storage buffer (g: this invocation)"
  (declare (type spv-shader sh) (type u32 offset))
  (let ((m (sps-m sh)))
    (when (= (sps-ssbo sh) 0)
      (let* ((rt (spv-op m OpTypeRuntimeArray :new (sps-t-v4f32 sh)))
             (st (spv-op m OpTypeStruct :new rt))
             (ptr (spv-op m OpTypePointer :new 'Uniform st))
             (v3 (sps-v3u32 sh))
             (pg (spv-op m OpTypePointer :new 'Input v3)))
        (spv-op m OpDecorate rt 'ArrayStride 16)
        (spv-op m OpMemberDecorate st 0 'Offset 0)
        (spv-op m OpDecorate st 'BufferBlock)
        (setf (sps-ssbo sh) (spv-op-in m :types OpVariable ptr :new 'Uniform)
              (sps-gid sh) (spv-op-in m :types OpVariable pg :new 'Input))
        (spv-op m OpDecorate (sps-ssbo sh) 'DescriptorSet 2)
        (spv-op m OpDecorate (sps-ssbo sh) 'Binding 0)
        (spv-op m OpDecorate (sps-gid sh) 'BuiltIn 'GlobalInvocationId)
        (setf (sps-t-v3u32 sh) v3)))
    (let* ((g (spv-op m OpCompositeExtract (sps-t-u32 sh) :new (spv-op m OpLoad (sps-t-v3u32 sh) :new (sps-gid sh)) 0))
           (i (spv-op m OpIAdd (sps-t-u32 sh) :new (spv-op m OpIMul (sps-t-u32 sh) :new g (sps-u32 sh 64))
                      (sps-u32 sh offset))))
      (spv-op m OpAccessChain (sps-p-uni-v4f32 sh) :new (sps-ssbo sh) (sps-u32 sh 0) i))))

;;; ---- the interface -------------------------------------------------------------------------------

(defun sps-decorate-slot (sh var kind index interp)
  (declare (type spv-shader sh) (type u32 var) (type u8 kind index interp))
  (let ((m (sps-m sh)))
    (cond ((= kind (gfx-code shade-slot position)) (spv-op m OpDecorate var 'BuiltIn 'Position))
          ((= kind (gfx-code shade-slot point-size)) (spv-op m OpDecorate var 'BuiltIn 'PointSize))
          ((= kind (gfx-code shade-slot frag-coord)) (spv-op m OpDecorate var 'BuiltIn 'FragCoord))
          ((= kind (gfx-code shade-slot front-facing)) (spv-op m OpDecorate var 'BuiltIn 'FrontFacing))
          ((= kind (gfx-code shade-slot vertex-id)) (spv-op m OpDecorate var 'BuiltIn 'VertexIndex))
          ((= kind (gfx-code shade-slot instance-id)) (spv-op m OpDecorate var 'BuiltIn 'InstanceIndex))
          ((= kind (gfx-code shade-slot point-coord)) (spv-op m OpDecorate var 'BuiltIn 'PointCoord))
          ((= kind (gfx-code shade-slot depth)) (spv-op m OpDecorate var 'BuiltIn 'FragDepth))
          (t (spv-op m OpDecorate var 'Location index)
             (when (= interp (gfx-code shade-interp flat)) (spv-op m OpDecorate var 'Flat))
             (when (= interp (gfx-code shade-interp noperspective)) (spv-op m OpDecorate var 'NoPerspective))))
    nil))

(defun sps-input-var (sh slot)
  "the Input variable of interface slot SLOT (described in the iface), made on first use"
  (declare (type spv-shader sh) (type u8 slot))
  (let ((f (sps-iface sh)))
    (when (= (aref (sps-in-var sh) slot) 0)
      (let* ((kind (aref (sif-in-kind f) slot))
             (type (cond ((= kind (gfx-code shade-slot front-facing)) (sps-p-in-bool sh))
                         ((or (= kind (gfx-code shade-slot vertex-id))
                              (= kind (gfx-code shade-slot instance-id)))
                          (sps-p-in-u32-of sh))
                         ((= kind (gfx-code shade-slot point-coord))
                          (spv-op-in (sps-m sh) :types OpTypePointer :new 'Input (sps-t-v2f32 sh)))
                         (t (sps-p-in-v4f32 sh))))
             (var (spv-op-in (sps-m sh) :types OpVariable type :new 'Input)))
        (sps-decorate-slot sh var kind (aref (sif-in-index f) slot) (aref (sif-in-interp f) slot))
        (setf (aref (sps-in-var sh) slot) var (sif-in-used f) (logior (sif-in-used f) (ash 1 slot)))))
    (aref (sps-in-var sh) slot)))

(defun sps-input (sh slot)
  "interface input SLOT as a vec4 id (front-facing: 1.0 or -1.0 in every component; vertex-id, instance-id:
   uint bits in every component)"
  (declare (type spv-shader sh) (type u8 slot))
  (when (= (sps-harness sh) 1)
    (let ((f (sps-iface sh)))
      (setf (sif-in-used f) (logior (sif-in-used f) (ash 1 slot))))
    (return-from sps-input (spv-op (sps-m sh) OpLoad (sps-t-v4f32 sh) :new (sps-harness-at sh slot))))
  (let ((var (sps-input-var sh slot)) (m (sps-m sh))
        (kind (aref (sif-in-kind (sps-iface sh)) slot)))
    (cond ((= kind (gfx-code shade-slot front-facing))
           (let ((b (spv-op m OpLoad (sps-t-bool sh) :new var)))
             (spv-op m OpSelect (sps-t-v4f32 sh) :new
                     (spv-op m OpCompositeConstruct (sps-t-v4bool sh) :new b b b b)
                     (sps-splat sh 1.0) (sps-splat sh -1.0))))
          ((or (= kind (gfx-code shade-slot vertex-id)) (= kind (gfx-code shade-slot instance-id)))
           (let ((f (spv-op m OpBitcast (sps-t-f32 sh) :new (spv-op m OpLoad (sps-t-u32 sh) :new var))))
             (spv-op m OpCompositeConstruct (sps-t-v4f32 sh) :new f f f f)))
          ((= kind (gfx-code shade-slot point-coord))
           (let* ((v (spv-op m OpLoad (sps-t-v2f32 sh) :new var))
                  (px (spv-op m OpCompositeExtract (sps-t-f32 sh) :new v 0))
                  (py (spv-op m OpCompositeExtract (sps-t-f32 sh) :new v 1)))
             (spv-op m OpCompositeConstruct (sps-t-v4f32 sh) :new px py (sps-f32 sh 0.0) (sps-f32 sh 1.0))))
          (t (spv-op m OpLoad (sps-t-v4f32 sh) :new var)))))

(defun sps-output-var (sh slot)
  "the Output variable of interface slot SLOT, made on first use"
  (declare (type spv-shader sh) (type u8 slot))
  (let ((f (sps-iface sh)))
    (when (= (aref (sps-out-var sh) slot) 0)
      (let* ((kind (aref (sif-out-kind f) slot))
             (scalar (or (= kind (gfx-code shade-slot point-size)) (= kind (gfx-code shade-slot depth))))
             (var (if (= kind (gfx-code shade-slot clip-distance))
                      (sps-clip-var sh)
                      (spv-op-in (sps-m sh) :types OpVariable (if scalar (sps-p-out-f32 sh) (sps-p-out-v4f32 sh))
                                 :new 'Output))))
        (unless (= kind (gfx-code shade-slot clip-distance))
          (sps-decorate-slot sh var kind (aref (sif-out-index f) slot) 0))
        (setf (aref (sps-out-var sh) slot) var (sif-out-used f) (logior (sif-out-used f) (ash 1 slot)))))
    (aref (sps-out-var sh) slot)))

(defun sps-clip-var (sh)
  "float ClipDistance[N], shared by every clip-distance slot (at least 6, up to 8)"
  (declare (type spv-shader sh))
  (let ((f (sps-iface sh)) (n 6))
    (declare (type u8 n))
    (dotimes (s 32)
      (when (= (aref (sif-out-kind f) s) (gfx-code shade-slot clip-distance))
        (when (/= (aref (sps-out-var sh) s) 0)
          (return-from sps-clip-var (aref (sps-out-var sh) s)))
        (let ((need (+ 1 (aref (sif-out-index f) s))))
          (when (> need n) (setq n need)))))
    (let* ((m (sps-m sh))
           (arr (spv-op m OpTypeArray :new (sps-t-f32 sh) (sps-u32 sh n)))
           (ptr (spv-op m OpTypePointer :new 'Output arr))
           (var (spv-op-in m :types OpVariable ptr :new 'Output)))
      (spv-op m OpCapability 'ClipDistance)
      (spv-op m OpDecorate var 'BuiltIn 'ClipDistance)
      var)))

(defun sps-output (sh slot v)
  "interface output SLOT := V (a vec4 id; a scalar slot takes x)"
  (declare (type spv-shader sh) (type u8 slot) (type u32 v))
  (when (= (sps-harness sh) 1)
    (let ((f (sps-iface sh)))
      (setf (sif-out-used f) (logior (sif-out-used f) (ash 1 slot))))
    (spv-op (sps-m sh) OpStore (sps-harness-at sh (+ 32 slot)) v)
    (return-from sps-output nil))
  (let* ((kind (aref (sif-out-kind (sps-iface sh)) slot)) (var (sps-output-var sh slot)) (m (sps-m sh)))
    (cond ((= kind (gfx-code shade-slot clip-distance))
           (let ((p (spv-op m OpAccessChain (spv-op m OpTypePointer :new 'Output (sps-t-f32 sh)) :new var
                            (sps-i32 sh (aref (sif-out-index (sps-iface sh)) slot)))))
             (spv-op m OpStore p (sps-component sh v 0))))
          ((or (= kind (gfx-code shade-slot point-size)) (= kind (gfx-code shade-slot depth)))
           (spv-op m OpStore var (sps-component sh v 0)))
          (t (spv-op m OpStore var v)))
    nil))

;;; ---- uniform banks -------------------------------------------------------------------------------

(defun sps-bank-block (sh bank)
  "the Uniform block of BANK: struct { vec4 c[size]; } in set 1, binding BANK"
  (declare (type spv-shader sh) (type (unsigned-byte 1) bank))
  (when (= (aref (sps-bank-var sh) bank) 0)
    (let* ((m (sps-m sh)) (n (max 1 (aref (sif-bank-size (sps-iface sh)) bank)))
           (arr (spv-op m OpTypeArray :new (sps-t-v4f32 sh) (sps-u32 sh n)))
           (st (spv-op m OpTypeStruct :new arr))
           (ptr (spv-op m OpTypePointer :new 'Uniform st))
           (var (spv-op-in m :types OpVariable ptr :new 'Uniform)))
      (spv-op m OpDecorate arr 'ArrayStride 16)
      (spv-op m OpMemberDecorate st 0 'Offset 0)
      (spv-op m OpDecorate st 'Block)
      (spv-op m OpDecorate var 'DescriptorSet 1)
      (spv-op m OpDecorate var 'Binding bank)
      (setf (aref (sps-bank-var sh) bank) var)))
  (aref (sps-bank-var sh) bank))

(defun sps-uniform (sh bank index)
  "vec4 INDEX (an i32 id) of uniform BANK -> its id"
  (declare (type spv-shader sh) (type (unsigned-byte 1) bank) (type u32 index))
  (let ((m (sps-m sh)))
    (spv-op m OpLoad (sps-t-v4f32 sh) :new
            (spv-op m OpAccessChain (sps-p-uni-v4f32 sh) :new (sps-bank-block sh bank) (sps-i32 sh 0) index))))

;;; ---- textures ------------------------------------------------------------------------------------

(defun sps-sampler (sh unit dim shadow)
  "the combined image sampler of texture UNIT (set 0, binding UNIT) of
   dimensionality DIM (shade-dim: 1D is sampled as 2D) -> the loaded
   sampled image id. A unit is declared once per module, its first use deciding."
  (declare (type spv-shader sh) (type u8 unit dim) (type u1 shadow))
  (sps-sampler-of sh unit dim shadow 0))

(defun sps-ensure-sampler-type (sh dim shadow arrayed &optional (ms 0))
  "declare (or reuse) OpTypeImage and OpTypeSampledImage for DIM, SHADOW, ARRAYED, MS -> index into SPS-DIM-*"
  (declare (type spv-shader sh) (type u8 dim) (type u1 shadow arrayed ms))
  (let* ((m (sps-m sh))
         (d (cond ((= dim (gfx-code shade-dim dim-3d)) (spv-enum Dim "3D"))
                  ((= dim (gfx-code shade-dim dim-cube)) (spv-enum Dim Cube))
                  (t (spv-enum Dim "2D"))))
         ;; 1D lowers to Dim="2D", so share the 2D slot to avoid duplicate OpTypeImage declarations
         (dim-k (if (= dim (gfx-code shade-dim dim-1d)) (gfx-code shade-dim dim-2d) (min dim 3)))
         (k (+ (* 16 ms) (* 8 arrayed) (* 2 dim-k) shadow)))
    (declare (type u32 d dim-k k))
    (when (= (aref (sps-dim-image sh) k) 0)
      (when (and (= ms 1) (= arrayed 1))
        (spv-op m OpCapability 'ImageMSArray))
      (setf (aref (sps-dim-image sh) k)
            (spv-op m OpTypeImage :new (sps-t-f32 sh) d shadow arrayed ms 1 'Unknown)))
    (when (= (aref (sps-dim-sampled sh) k) 0)
      (setf (aref (sps-dim-sampled sh) k)
            (spv-op m OpTypeSampledImage :new (aref (sps-dim-image sh) k))))
    k))

(defun sps-sampler-of (sh unit dim shadow arrayed &optional (ms 0))
  "SPS-SAMPLER's, of a layered image when ARRAYED is 1 and multisampled when MS is 1"
  (declare (type spv-shader sh) (type u8 unit dim) (type u1 shadow arrayed ms))
  (let ((m (sps-m sh)) (f (sps-iface sh)))
    (when (= (aref (sps-sampler-var sh) unit) 0)
      (let* ((k (sps-ensure-sampler-type sh dim shadow arrayed ms))
             (image (aref (sps-dim-image sh) k))
             (si (aref (sps-dim-sampled sh) k))
             (ptr (spv-op m OpTypePointer :new 'UniformConstant si))
             (vpos (spvm-types-n m))
             (var (spv-op-in m :types OpVariable ptr :new 'UniformConstant)))
        (declare (type u32 k image si ptr vpos var))
        (spv-op m OpDecorate var 'DescriptorSet 0)
        (spv-op m OpDecorate var 'Binding unit)
        (setf (aref (sps-sampler-var sh) unit) var (aref (sps-sampler-var-pos sh) unit) vpos
              (aref (sps-sampler-type sh) unit) si (aref (sps-image-type sh) unit) image
              (aref (sps-sampler-query-only sh) unit) 0
              (sif-sampler-used f) (logior (sif-sampler-used f) (ash 1 unit))
              (aref (sif-sampler-dim f) unit) dim
              (aref (sif-sampler-flags f) unit) (logior (if (= shadow 1) +shade-sample-shadow+ 0)
                                                        (if (= arrayed 1) +shade-sample-array+ 0)
                                                        (if (= ms 1) 8 0)))))
    (spv-op m OpLoad (aref (sps-sampler-type sh) unit) :new (aref (sps-sampler-var sh) unit))))

(defun sps-coords (sh dim c project)
  "the coordinate vector a sample of DIM takes from the vec4 C: 2D x y (and
   the divisor w when projecting: x y w), 3D and cube x y z (and w)"
  (declare (type spv-shader sh) (type u8 dim) (type u32 c) (type u1 project))
  (let ((m (sps-m sh)) (three (or (= dim (gfx-code shade-dim dim-3d)) (= dim (gfx-code shade-dim dim-cube)))))
    (cond ((and three (= project 1)) c)
          (three (spv-op m OpVectorShuffle (sps-t-v3f32 sh) :new c c 0 1 2))
          ((= project 1) (spv-op m OpVectorShuffle (sps-t-v3f32 sh) :new c c 0 1 3))
          (t (spv-op m OpVectorShuffle (sps-t-v2f32 sh) :new c c 0 1)))))

(defun sps-sample (sh unit dim coords lod-kind lod dx dy flags)
  "texture UNIT sampled at COORDS (a vec4 id): LOD-KIND (shade-lod) with LOD
   (an f32 id: bias or level) or the gradients DX DY (vec4 ids); FLAGS
   +shade-sample-project+, +shade-sample-shadow+ (the reference is the
   coordinates' z, or w for a cube) -> a vec4 id (a shadow compare in every
   component). In a vertex shader an implicit level is level 0."
  (declare (type spv-shader sh) (type u8 unit dim lod-kind flags) (type u32 coords lod dx dy))
  (let* ((m (sps-m sh)) (v4 (sps-t-v4f32 sh))
         ;; a cube has no projective sample (its direction needs no divide)
         (project (if (and (logtest flags +shade-sample-project+) (/= dim (gfx-code shade-dim dim-cube))) 1 0))
         (shadow (if (logtest flags +shade-sample-shadow+) 1 0))
         (si (sps-sampler sh unit dim shadow))
         (c (sps-coords sh dim coords project))
         (lod-kind (if (and (= (sps-stage sh) (gfx-code shade-stage vertex)) (= lod-kind (gfx-code shade-lod implicit)))
                       (gfx-code shade-lod explicit) lod-kind))
         (lod (if (= lod 0) (sps-f32 sh 0.0) lod)))
    (when (= (sps-stage sh) (gfx-code shade-stage fragment))
      (unless (= lod-kind (gfx-code shade-lod explicit)) (setf (sif-derivatives (sps-iface sh)) 1)))
    (if (= shadow 1)
        (let* ((ref (sps-component sh coords (if (= dim (gfx-code shade-dim dim-cube)) 3 2)))
               (r (cond ((= lod-kind (gfx-code shade-lod implicit))
                         (if (= project 1)
                             (spv-op m OpImageSampleProjDrefImplicitLod (sps-t-f32 sh) :new si c ref)
                             (spv-op m OpImageSampleDrefImplicitLod (sps-t-f32 sh) :new si c ref)))
                        ((= lod-kind (gfx-code shade-lod bias))
                         (if (= project 1)
                             (spv-op m OpImageSampleProjDrefImplicitLod (sps-t-f32 sh) :new si c ref 'Bias lod)
                             (spv-op m OpImageSampleDrefImplicitLod (sps-t-f32 sh) :new si c ref 'Bias lod)))
                        (t (if (= project 1)
                               (spv-op m OpImageSampleProjDrefExplicitLod (sps-t-f32 sh) :new si c ref 'Lod lod)
                               (spv-op m OpImageSampleDrefExplicitLod (sps-t-f32 sh) :new si c ref 'Lod lod))))))
          (sps-splat-of sh r))
        (cond ((= lod-kind (gfx-code shade-lod implicit))
               (if (= project 1)
                   (spv-op m OpImageSampleProjImplicitLod v4 :new si c)
                   (spv-op m OpImageSampleImplicitLod v4 :new si c)))
              ((= lod-kind (gfx-code shade-lod bias))
               (if (= project 1)
                   (spv-op m OpImageSampleProjImplicitLod v4 :new si c 'Bias lod)
                   (spv-op m OpImageSampleImplicitLod v4 :new si c 'Bias lod)))
              ((= lod-kind (gfx-code shade-lod gradient))
               (let ((gx (sps-coords sh dim dx 0)) (gy (sps-coords sh dim dy 0)))
                 (if (= project 1)
                     (spv-op m OpImageSampleProjExplicitLod v4 :new si c 'Grad gx gy)
                     (spv-op m OpImageSampleExplicitLod v4 :new si c 'Grad gx gy))))
              (t (if (= project 1)
                     (spv-op m OpImageSampleProjExplicitLod v4 :new si c 'Lod lod)
                     (spv-op m OpImageSampleExplicitLod v4 :new si c 'Lod lod)))))))

;;; A sample by scalar coordinates (a guest whose invocation is one lane, SM53: src/isel/spvxl.lisp). The
;;; coordinates X Y Z, the reference REF and the level or bias LOD are ids (floats; a fetch's integers); which of
;;; them a sample reads is DIM's and FLAGS' (src/core/shade.lisp SHADE-TEX-SAMPLE): 1D x (a 2D image's row,
;;; at y 0.5, the centre of its one row), 2D x y, 3D and cube x y z, an array's layer after them. Each -> a vec4
;;; id (a depth compare's result in every component), or 0 when the unit was declared with another dimension,
;;; depth or layering (the caller refuses the program).

(defun sps-upgrade-query-unit (sh unit dim shadow arrayed &optional (ms 0))
  "promote texture UNIT provisionally declared by SPS-TEX-QUERY to real DIM, SHADOW, ARRAYED and MS,
   moving its OpVariable after its new OpTypePointer and patching every recorded TXQ site in place"
  (declare (type spv-shader sh) (type u8 unit dim) (type u1 shadow arrayed ms))
  (let ((m (sps-m sh)) (f (sps-iface sh)))
    (setf (aref (sps-sampler-query-only sh) unit) 0)
    (unless (and (= dim (gfx-code shade-dim dim-2d)) (= shadow 0) (= arrayed 0) (= ms 0))
      (let* ((k (sps-ensure-sampler-type sh dim shadow arrayed ms))
             (image (aref (sps-dim-image sh) k))
             (si (aref (sps-dim-sampled sh) k))
             (ptr (spv-op m OpTypePointer :new 'UniformConstant si))
             (var (aref (sps-sampler-var sh) unit))
             (vpos (aref (sps-sampler-var-pos sh) unit))
             (is-1d (and (= dim (gfx-code shade-dim dim-1d)) (= arrayed 0)))
             (has-third (or (= dim (gfx-code shade-dim dim-3d)) (/= arrayed 0)))
             (sz-ty (if has-third (sps-v3u32 sh) (sps-t-v2u32 sh)))
             (c1 (if is-1d (sps-u32 sh 1) 0))
             (c0 (if is-1d (sps-u32 sh 0) 0)))
        (declare (type u32 k image si ptr var vpos sz-ty c1 c0))
        ;; move the 4-word OpVariable to the end of :types so the new OpTypePointer precedes it
        (when (and (<= (+ vpos 4) (spvm-types-n m))
                   (= (aref (spvm-types m) (+ vpos 2)) var))
          (let ((end (- (spvm-types-n m) 4)))
            (declare (type u32 end))
            (loop for p from vpos below end do
              (setf (aref (spvm-types m) p) (aref (spvm-types m) (+ p 4))))
            (setf (spvm-types-n m) end)
            (dotimes (j 32)
              (when (and (/= (aref (sps-sampler-var sh) j) 0)
                         (> (aref (sps-sampler-var-pos sh) j) vpos))
                (setf (aref (sps-sampler-var-pos sh) j) (- (aref (sps-sampler-var-pos sh) j) 4))))
            (setf (aref (sps-sampler-var-pos sh) unit) end)
            (spv-op-in m :types OpVariable ptr var 'UniformConstant)))
        (setf (aref (sps-sampler-type sh) unit) si (aref (sps-image-type sh) unit) image
              (aref (sif-sampler-dim f) unit) dim
              (aref (sif-sampler-flags f) unit) (logior (if (= shadow 1) +shade-sample-shadow+ 0)
                                                        (if (= arrayed 1) +shade-sample-array+ 0)
                                                        (if (= ms 1) 8 0)))
        (let ((code (spvm-code m)) (cn (spvm-code-n m)))
          (declare (type u32 cn))
          (dotimes (i (sps-txq-n sh))
            (when (= (aref (sps-txq-unit sh) i) unit)
              (let ((lpos (aref (sps-txq-load-pos sh) i))
                    (ipos (aref (sps-txq-img-pos sh) i))
                    (qpos (aref (sps-txq-qsz-pos sh) i))
                    (hpos (aref (sps-txq-h-pos sh) i))
                    (dpos (aref (sps-txq-d-pos sh) i)))
                (declare (type u32 lpos ipos qpos hpos dpos))
                (when (< (+ lpos 1) cn) (setf (aref code (+ lpos 1)) si))
                (when (< (+ ipos 1) cn) (setf (aref code (+ ipos 1)) image))
                (when (< (+ qpos 1) cn) (setf (aref code (+ qpos 1)) sz-ty))
                (when (and is-1d (<= (+ hpos 5) cn))
                  (setf (aref code hpos) (logior (ash 5 16) (spv-opcode OpIAdd))
                        (aref code (+ hpos 1)) (sps-t-u32 sh)
                        (aref code (+ hpos 2)) (aref (sps-txq-h-id sh) i)
                        (aref code (+ hpos 3)) c1
                        (aref code (+ hpos 4)) c0))
                (when (and has-third (<= (+ dpos 5) cn))
                  (setf (aref code dpos) (logior (ash 5 16) (spv-opcode OpCompositeExtract))
                        (aref code (+ dpos 1)) (sps-t-u32 sh)
                        (aref code (+ dpos 2)) (aref (sps-txq-d-id sh) i)
                        (aref code (+ dpos 3)) (aref (sps-txq-sz-id sh) i)
                        (aref code (+ dpos 4)) 2))))))))
    (spv-op m OpLoad (aref (sps-sampler-type sh) unit) :new (aref (sps-sampler-var sh) unit))))

(defun sps-tex-unit (sh unit dim flags)
  "texture UNIT's sampled image, loaded, for a sample of DIM and FLAGS -> its id, 0 when the unit is another's"
  (declare (type spv-shader sh) (type u8 unit dim flags))
  (let ((f (sps-iface sh)) (shadow (if (logtest flags +shade-sample-shadow+) 1 0))
        (arrayed (if (logtest flags +shade-sample-array+) 1 0))
        (ms (if (logtest flags 8) 1 0)))
    (cond ((and (/= (aref (sps-sampler-var sh) unit) 0)
                (= (aref (sps-sampler-query-only sh) unit) 1))
           (sps-upgrade-query-unit sh unit dim shadow arrayed ms))
          ((and (/= (aref (sps-sampler-var sh) unit) 0)
                (or (/= (aref (sif-sampler-dim f) unit) dim)
                    (/= (logand (aref (sif-sampler-flags f) unit)
                                (logior +shade-sample-shadow+ +shade-sample-array+ 8))
                        (logand flags (logior +shade-sample-shadow+ +shade-sample-array+ 8)))))
           0)
          (t (sps-sampler-of sh unit dim shadow arrayed ms)))))

(defun sps-tex-coords (sh dim flags x y z int)
  "the coordinate vector of a sample (INT 0: floats) or a fetch (INT 1: uints) of DIM and FLAGS from X Y Z"
  (declare (type spv-shader sh) (type u8 dim flags) (type u32 x y z) (type u1 int))
  (let* ((m (sps-m sh))
         (three (or (= dim (gfx-code shade-dim dim-3d)) (= dim (gfx-code shade-dim dim-cube))
                    (logtest flags +shade-sample-array+)))
         (y (if (= dim (gfx-code shade-dim dim-1d)) (if (= int 1) (sps-u32 sh 0) (sps-f32 sh 0.5)) y)))
    (if three
        (spv-op m OpCompositeConstruct (if (= int 1) (sps-v3u32 sh) (sps-t-v3f32 sh)) :new x y z)
        (spv-op m OpCompositeConstruct (if (= int 1) (sps-t-v2u32 sh) (sps-t-v2f32 sh)) :new x y))))

(defun sps-tex-sample (sh unit dim lod-kind flags x y z ref lod)
  "texture UNIT sampled (the header above); LOD-KIND implicit, bias or explicit (shade-lod). In a stage other
   than the fragment stage an implicit level is level 0, and a bias is refused (0)"
  (declare (type spv-shader sh) (type u8 unit dim lod-kind flags) (type u32 x y z ref lod))
  (let* ((m (sps-m sh)) (v4 (sps-t-v4f32 sh)) (si (sps-tex-unit sh unit dim flags))
         (frag (= (sps-stage sh) (gfx-code shade-stage fragment)))
         (kind (if (and (not frag) (= lod-kind (gfx-code shade-lod implicit))) (gfx-code shade-lod explicit) lod-kind))
         (lod (if (= lod-kind kind) lod (sps-f32 sh 0.0))))
    (declare (type u32 si) (type u8 kind))
    (cond ((or (= si 0) (= kind (gfx-code shade-lod gradient)) (and (not frag) (= kind (gfx-code shade-lod bias)))) 0)
          (t
           (when (and frag (/= kind (gfx-code shade-lod explicit))) (setf (sif-derivatives (sps-iface sh)) 1))
           (let ((c (sps-tex-coords sh dim flags x y z 0)))
             (if (logtest flags +shade-sample-shadow+)
                 (sps-splat-of sh (cond ((= kind (gfx-code shade-lod implicit))
                                         (spv-op m OpImageSampleDrefImplicitLod (sps-t-f32 sh) :new si c ref))
                                        ((= kind (gfx-code shade-lod bias))
                                         (spv-op m OpImageSampleDrefImplicitLod (sps-t-f32 sh) :new si c ref 'Bias lod))
                                        (t (spv-op m OpImageSampleDrefExplicitLod (sps-t-f32 sh) :new si c ref 'Lod lod))))
                 (cond ((= kind (gfx-code shade-lod implicit)) (spv-op m OpImageSampleImplicitLod v4 :new si c))
                       ((= kind (gfx-code shade-lod bias)) (spv-op m OpImageSampleImplicitLod v4 :new si c 'Bias lod))
                       (t (spv-op m OpImageSampleExplicitLod v4 :new si c 'Lod lod)))))))))

(defun sps-tex-grad (sh unit dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2)
  "texture UNIT sampled at float coords X Y Z with explicit gradients DX0..DX2 along X and
   DY0..DY2 along Y (OpImageSampleExplicitLod Grad) -> a vec4 id, 0 when refused (UNVERIFIED)"
  (declare (type spv-shader sh) (type u8 unit dim flags)
           (type u32 x y z dx0 dx1 dx2 dy0 dy1 dy2))
  (when (or (logtest flags (logior +shade-sample-shadow+ +shade-sample-project+ 8))
            (and (= dim (gfx-code shade-dim dim-3d)) (logtest flags +shade-sample-array+)))
    (return-from sps-tex-grad 0))
  (let* ((m (sps-m sh))
         (v4 (sps-t-v4f32 sh))
         (si (sps-tex-unit sh unit dim flags)))
    (declare (type u32 si))
    (if (= si 0)
        0
        ;; 1D textures are declared Dim="2D" (SPS-ENSURE-SAMPLER-TYPE), so 1D/1D-array Grad must build
        ;; v2f32 (d, 0.0) directly (SPS-TEX-COORDS replaces 1D float Y with 0.5 for texture coordinates);
        ;; 2D/2D-array take v2f32 and 3D/Cube take v3f32 (non-arrayed dimensionality).
        (let* ((c (sps-tex-coords sh dim flags x y z 0))
               (g-flags (logand flags (lognot +shade-sample-array+)))
               (is-1d (= dim (gfx-code shade-dim dim-1d)))
               (gx (if is-1d
                       (spv-op m OpCompositeConstruct (sps-t-v2f32 sh) :new dx0 (sps-f32 sh 0.0))
                       (sps-tex-coords sh dim g-flags dx0 dx1 dx2 0)))
               (gy (if is-1d
                       (spv-op m OpCompositeConstruct (sps-t-v2f32 sh) :new dy0 (sps-f32 sh 0.0))
                       (sps-tex-coords sh dim g-flags dy0 dy1 dy2 0))))
          (spv-op m OpImageSampleExplicitLod v4 :new si c 'Grad gx gy)))))

(defun sps-tex-fetch (sh unit dim flags x y z lod)
  "the texel of texture UNIT at the integer X Y Z (uint ids) of level LOD or sample LOD when MS flag bit 3 (8) is set -> a vec4 id, 0 (refused)"
  (declare (type spv-shader sh) (type u8 unit dim flags) (type u32 x y z lod))
  (let* ((m (sps-m sh)) (ms (logtest flags 8))
         (si (sps-tex-unit sh unit dim (logand flags (lognot +shade-sample-shadow+)))))
    (declare (type u32 si))
    (if (or (= si 0) (= dim (gfx-code shade-dim dim-cube)))
        0
        (let ((img (spv-op m OpImage (aref (sps-image-type sh) unit) :new si))
              (coords (sps-tex-coords sh dim flags x y z 1)))
          (if ms
              (spv-op m OpImageFetch (sps-t-v4f32 sh) :new img coords 'Sample lod)
              (spv-op m OpImageFetch (sps-t-v4f32 sh) :new img coords 'Lod lod))))))

(defun sps-tex-gather (sh unit dim flags comp x y z ref)
  "component COMP of the four texels a bilinear sample of texture UNIT at X Y Z reads (a depth compare's with
   +shade-sample-shadow+) -> a vec4 id, 0 (refused)"
  (declare (type spv-shader sh) (type u8 unit dim flags comp) (type u32 x y z ref))
  (let ((m (sps-m sh)) (si (sps-tex-unit sh unit dim flags)))
    (declare (type u32 si))
    (cond ((or (= si 0) (= dim (gfx-code shade-dim dim-1d)) (= dim (gfx-code shade-dim dim-3d))) 0)
          ((logtest flags +shade-sample-shadow+)
           (spv-op m OpImageDrefGather (sps-t-v4f32 sh) :new si (sps-tex-coords sh dim flags x y z 0) ref))
          (t (spv-op m OpImageGather (sps-t-v4f32 sh) :new si (sps-tex-coords sh dim flags x y z 0)
                     (sps-u32 sh comp))))))

(defun sps-tex-query (sh unit lod)
  "dimensions and mipmap count (uvec4: width height depth/layers levels) of texture UNIT at level LOD (uint id) ->
   a uvec4 id, 0 (refused)"
  (declare (type spv-shader sh) (type u8 unit) (type u32 lod))
  (let* ((m (sps-m sh))
         (f (sps-iface sh))
         (have (/= (aref (sps-sampler-var sh) unit) 0))
         (provisional (or (not have) (= (aref (sps-sampler-query-only sh) unit) 1))))
    (when (and provisional (>= (sps-txq-n sh) 32))
      (return-from sps-tex-query 0))
    (let* ((dim (if have (aref (sif-sampler-dim f) unit) (gfx-code shade-dim dim-2d)))
           (flags (if have (aref (sif-sampler-flags f) unit) 0))
           (shadow (if (logtest flags +shade-sample-shadow+) 1 0))
           (arrayed (if (logtest flags +shade-sample-array+) 1 0))
           (ms (if (logtest flags 8) 1 0))
           (lpos (spvm-code-n m))
           (si (sps-sampler-of sh unit dim shadow arrayed ms)))
      (declare (type u8 dim flags) (type u1 shadow arrayed ms) (type u32 lpos si))
      (when (not have)
        (setf (aref (sps-sampler-query-only sh) unit) 1))
      (let* ((ipos (spvm-code-n m))
             (img (spv-op m OpImage (aref (sps-image-type sh) unit) :new si))
             ;; 1D images are declared with Dim="2D" (SPS-SAMPLER-OF), so OpImageQuerySizeLod always yields
             ;; v2u32 (or v3u32 when 3D or arrayed)
             (is-1d (and (= dim (gfx-code shade-dim dim-1d)) (= arrayed 0)))
             (has-third (or (= dim (gfx-code shade-dim dim-3d)) (/= arrayed 0)))
             (qpos (spvm-code-n m))
             (sz (if (= ms 1)
                     (spv-op m OpImageQuerySize (if has-third (sps-v3u32 sh) (sps-t-v2u32 sh)) :new img)
                     (spv-op m OpImageQuerySizeLod (if has-third (sps-v3u32 sh) (sps-t-v2u32 sh)) :new img lod)))
             (w (spv-op m OpCompositeExtract (sps-t-u32 sh) :new sz 0))
             (c1 (if (or is-1d provisional) (sps-u32 sh 1) 0))
             (c0 (if provisional (sps-u32 sh 0) 0))
             (hpos (spvm-code-n m))
             (h (if is-1d c1 (spv-op m OpCompositeExtract (sps-t-u32 sh) :new sz 1)))
             (dpos (spvm-code-n m))
             (d (cond (has-third (spv-op m OpCompositeExtract (sps-t-u32 sh) :new sz 2))
                      ;; 5-word placeholder (1 + 0) overwritten in place if SPS-TEX-UNIT promotes to 3D/arrayed
                      (provisional (spv-op m OpIAdd (sps-t-u32 sh) :new c1 c0))
                      (t (sps-u32 sh 1))))
             (lvls (if (= ms 1) (sps-u32 sh 1) (spv-op m OpImageQueryLevels (sps-t-u32 sh) :new img))))
        (declare (type u32 ipos img qpos sz w c1 c0 hpos h dpos d lvls))
        (when provisional
          (let ((idx (sps-txq-n sh)))
            (declare (type u32 idx))
            (setf (aref (sps-txq-unit sh) idx) unit
                  (aref (sps-txq-load-pos sh) idx) lpos
                  (aref (sps-txq-img-pos sh) idx) ipos
                  (aref (sps-txq-qsz-pos sh) idx) qpos
                  (aref (sps-txq-h-pos sh) idx) hpos
                  (aref (sps-txq-d-pos sh) idx) dpos
                  (aref (sps-txq-sz-id sh) idx) sz
                  (aref (sps-txq-h-id sh) idx) h
                  (aref (sps-txq-d-id sh) idx) d
                  (sps-txq-n sh) (+ idx 1))))
        (spv-op m OpCapability 'ImageQuery)
        (spv-op m OpCompositeConstruct (sps-v4u32 sh) :new w h d lvls)))))

(defun sps-tex-lod (sh unit dim flags x y z)
  "texture UNIT queried for mipmap level and lambda (OpImageQueryLod) -> v4u32
   (int(unclamped*256), int(clamped*256), 0, 0), or 0 when UNIT mismatches or stage is not Fragment (UNVERIFIED)"
  (declare (type spv-shader sh) (type u8 unit dim flags) (type u32 x y z))
  (let ((si (if (= (sps-stage sh) (gfx-code shade-stage fragment))
                (sps-tex-unit sh unit dim flags)
                0)))
    (declare (type u32 si))
    (if (= si 0)
        0
        (let* ((m (sps-m sh))
               (co (sps-tex-coords sh dim (logand flags (lognot +shade-sample-array+)) x y z 0))
               (lod (spv-op m OpImageQueryLod (sps-t-v2f32 sh) :new si co))
               (scale (sps-f32 sh 256.0))
               (lam (spv-op m OpFMul (sps-t-f32 sh) :new
                            (spv-op m OpCompositeExtract (sps-t-f32 sh) :new lod 1) scale))
               (mip (spv-op m OpFMul (sps-t-f32 sh) :new
                            (spv-op m OpCompositeExtract (sps-t-f32 sh) :new lod 0) scale))
               (c0 (spv-op m OpBitcast (sps-t-u32 sh) :new (spv-op m OpConvertFToS (sps-t-i32 sh) :new lam)))
               (c1 (spv-op m OpBitcast (sps-t-u32 sh) :new (spv-op m OpConvertFToS (sps-t-i32 sh) :new mip)))
               (z0 (sps-u32 sh 0)))
          (spv-op m OpCapability 'ImageQuery)
          (spv-op m OpCompositeConstruct (sps-v4u32 sh) :new c0 c1 z0 z0)))))

(defun sps-texture-size (sh unit)
  "the level-0 size of texture UNIT (already declared) as a vec4 (w h 1 1) of floats"
  (declare (type spv-shader sh) (type u8 unit))
  (let* ((m (sps-m sh))
         (img (spv-op m OpImage (aref (sps-image-type sh) unit) :new
                      (spv-op m OpLoad (aref (sps-sampler-type sh) unit) :new (aref (sps-sampler-var sh) unit))))
         (size (spv-op m OpImageQuerySizeLod (sps-t-v2i32 sh) :new img (sps-i32 sh 0)))
         (sf (spv-op m OpConvertSToF (sps-t-v2f32 sh) :new size)))
    (spv-op m OpCapability 'ImageQuery)
    (spv-op m OpVectorShuffle (sps-t-v4f32 sh) :new sf (sps-vec4-const sh 1.0 1.0 1.0 1.0) 0 1 2 3)))

;; Storage images (compute): 2D, of a SPIR-V ImageFormat known to Vulkan without the extended formats
;; (Rgba32f 1, Rgba16f 2, R32f 3, Rgba8 4, Rgba8Snorm 5: floats read and written as vec4)
(defun sps-storage-image (sh k format)
  "storage image K (set 0, binding 20 + K) of ImageFormat FORMAT -> the loaded image id. Declared once
   per module, its first use deciding"
  (declare (type spv-shader sh) (type (unsigned-byte 2) k) (type u32 format))
  (let ((m (sps-m sh)))
    (when (= (aref (sps-storage-var sh) k) 0)
      (let ((image 0))
        (declare (type u32 image))
        ;; one type per format: a type declared twice is invalid
        (dotimes (j 4)
          (when (and (/= (aref (sps-storage-type sh) j) 0) (= (aref (sps-storage-format sh) j) format))
            (setq image (aref (sps-storage-type sh) j))))
        (when (= image 0)
          (setq image (spv-op m OpTypeImage :new (sps-t-f32 sh) (spv-enum Dim "2D") 0 0 0 2 format)))
       (let* ((ptr (spv-op m OpTypePointer :new 'UniformConstant image))
             (var (spv-op-in m :types OpVariable ptr :new 'UniformConstant)))
        (spv-op m OpDecorate var 'DescriptorSet 0)
        (spv-op m OpDecorate var 'Binding (+ 32 k))
        (setf (aref (sps-storage-var sh) k) var (aref (sps-storage-type sh) k) image
              (aref (sps-storage-format sh) k) format))))
    (spv-op m OpLoad (aref (sps-storage-type sh) k) :new (aref (sps-storage-var sh) k))))

(defun sps-image-read (sh k format x y)
  "texel (X, Y) (i32 ids) of storage image K -> a vec4 id"
  (declare (type spv-shader sh) (type (unsigned-byte 2) k) (type u32 format x y))
  (let* ((m (sps-m sh)) (img (sps-storage-image sh k format)))
    (spv-op m OpImageRead (sps-t-v4f32 sh) :new img (spv-op m OpCompositeConstruct (sps-t-v2i32 sh) :new x y))))

(defun sps-image-write (sh k format x y v)
  "texel (X, Y) (i32 ids) of storage image K := V (a vec4 id)"
  (declare (type spv-shader sh) (type (unsigned-byte 2) k) (type u32 format x y v))
  (let* ((m (sps-m sh)) (img (sps-storage-image sh k format)))
    (spv-op m OpImageWrite img (spv-op m OpCompositeConstruct (sps-t-v2i32 sh) :new x y) v)
    nil))

;; The pixel's colour: colour target 0 read in place as input attachment 0 (set 0, binding 20, the
;; fragment stage; Vulkan's dynamic rendering reads it with VK_KHR_dynamic_rendering_local_read)
(defun sps-pixel-color (sh)
  "the colour this fragment's pixel holds in colour target 0 -> a vec4 id"
  (declare (type spv-shader sh))
  (let* ((m (sps-m sh))
         (image (spv-op m OpTypeImage :new (sps-t-f32 sh) (spv-enum Dim SubpassData) 0 0 0 2 'Unknown))
         (ptr (spv-op m OpTypePointer :new 'UniformConstant image))
         (var (spv-op-in m :types OpVariable ptr :new 'UniformConstant)))
    (spv-op m OpCapability 'InputAttachment)
    (spv-op m OpDecorate var 'DescriptorSet 0)
    (spv-op m OpDecorate var 'Binding 32)
    (spv-op m OpDecorate var 'InputAttachmentIndex 0)
    (setf (sif-reads-color (sps-iface sh)) 1)
    ;; the coordinate of a SubpassData read is the constant (0, 0) (VUID-StandaloneSpirv-SubpassData-04660)
    (spv-op m OpImageRead (sps-t-v4f32 sh) :new (spv-op m OpLoad image :new var)
            (spv-op m OpConstantComposite (sps-t-v2i32 sh) :new (sps-i32 sh 0) (sps-i32 sh 0)))))

;;; ---- control -------------------------------------------------------------------------------------

(defun sps-label (sh label)
  "start the block LABEL"
  (declare (type spv-shader sh) (type u32 label))
  (spv-op (sps-m sh) OpLabel label)
  (setf (sps-closed sh) 0)
  nil)

(defun sps-branch (sh label)
  "end the block with a branch to LABEL"
  (declare (type spv-shader sh) (type u32 label))
  (spv-op (sps-m sh) OpBranch label)
  (setf (sps-closed sh) 1)
  nil)

(defun sps-if (sh cond then else merge)
  "end the block: a selection on the bool COND to THEN or ELSE, joining at MERGE"
  (declare (type spv-shader sh) (type u32 cond then else merge))
  (spv-op (sps-m sh) OpSelectionMerge merge 'None)
  (spv-op (sps-m sh) OpBranchConditional cond then else)
  (setf (sps-closed sh) 1)
  nil)

(defun sps-kill (sh)
  (declare (type spv-shader sh))
  (if (= (sps-harness sh) 1)
      (progn (spv-op (sps-m sh) OpStore (sps-harness-at sh 63) (sps-splat sh 1.0))
             (spv-op (sps-m sh) OpReturn))
      (spv-op (sps-m sh) OpKill))
  (setf (sps-closed sh) 1 (sif-kills (sps-iface sh)) 1)
  nil)

(defun sps-emit-no-contraction (sh)
  "decorate every floating-point arithmetic and conversion result in SH with NoContraction so the driver
   neither fuses, reassociates, nor collapses conversions across rounding or denormal-flush boundaries"
  (declare (type spv-shader sh))
  (let* ((m (sps-m sh))
         (code (spvm-code m))
         (n (spvm-code-n m))
         (i 0))
    (declare (type u32 n i))
    (loop while (< i n) do
      (let* ((w (aref code i))
             (wc (ash w -16))
             (op (logand w #xFFFF)))
        (declare (type u32 w wc op))
        (when (= wc 0) (return))
        (when (and (>= wc 3) (<= (+ i wc) n)
                   (or (= op (spv-opcode OpFAdd))
                       (= op (spv-opcode OpFSub))
                       (= op (spv-opcode OpFMul))
                       (= op (spv-opcode OpFDiv))
                       (= op (spv-opcode OpFRem))
                       (= op (spv-opcode OpFMod))
                       (= op (spv-opcode OpFmaKHR))
                       (= op (spv-opcode OpFNegate))
                       (= op (spv-opcode OpFConvert))
                       (= op (spv-opcode OpConvertSToF))
                       (= op (spv-opcode OpConvertUToF))
                       (= op (spv-opcode OpConvertFToS))
                       (= op (spv-opcode OpConvertFToU))))
          (let ((res (aref code (+ i 2))))
            (declare (type u32 res))
            (unless (= res 0)
              (spv-op m OpDecorate res 'NoContraction))))
        (setq i (+ i wc)))))
  nil)

(defmacro define-sps-finish (&body body)
  `(defun sps-finish (sh out)
     "end main, write the entry point (its interface: every Input and Output
      variable made) and modes, and the module into OUT -> its word count, 0 on overflow"
     (declare (type spv-shader sh) (type (simple-array (unsigned-byte 32) (,(spv-total-words))) out))
     ,@body))

(define-sps-finish
  (let ((m (sps-m sh)) (frag (= (sps-stage sh) (gfx-code shade-stage fragment))))
    (sps-end-function sh)
    (let ((at (spv-open m :entry OpEntryPoint)))
      (spv-put m :entry (cond ((or (= (sps-harness sh) 1) (= (sps-compute sh) 1)) (spv-enum ExecutionModel GLCompute))
                              (frag (spv-enum ExecutionModel Fragment))
                              (t (spv-enum ExecutionModel Vertex))))
      (spv-put m :entry (sps-main sh))
      (spv-put m :entry #x6E69616D)       ; "main"
      (spv-put m :entry 0)
      (unless (= (sps-gid sh) 0) (spv-put m :entry (sps-gid sh)))
      (dotimes (i 32) (unless (= (aref (sps-in-var sh) i) 0) (spv-put m :entry (aref (sps-in-var sh) i))))
      (dotimes (i 32)
        (let ((v (aref (sps-out-var sh) i)))
          ;; clip distances share one variable: list it once
          (unless (or (= v 0) (dotimes (j i nil) (when (= (aref (sps-out-var sh) j) v) (return t))))
            (spv-put m :entry v))))
      (spv-close m :entry at))
    (when (= (sps-harness sh) 1)
      (spv-op m OpExecutionMode (sps-main sh) 'LocalSize 64 1 1))
    (when (= (sps-compute sh) 1)
      (spv-op m OpExecutionMode (sps-main sh) 'LocalSize (sps-local-x sh) (sps-local-y sh) (sps-local-z sh)))
    (when (/= (sps-t-f64 sh) 0)
      (spv-op m OpCapability 'Float64))
    (when (= (sps-nan-preserve sh) 1)
      (spv-op m OpCapability 'SignedZeroInfNanPreserve)
      (spv-op m OpExecutionMode (sps-main sh) 'SignedZeroInfNanPreserve 32)
      (when (/= (sps-t-f64 sh) 0)
        (spv-op m OpExecutionMode (sps-main sh) 'SignedZeroInfNanPreserve 64)))
    (case (sps-denorm sh)
      (1 (spv-op m OpCapability 'DenormPreserve)
         (spv-op m OpExecutionMode (sps-main sh) 'DenormPreserve 32))
      (2 (spv-op m OpCapability 'DenormFlushToZero)
         (spv-op m OpExecutionMode (sps-main sh) 'DenormFlushToZero 32)))
    (when (or (= (sps-nan-preserve sh) 1) (/= (sps-denorm sh) 0))
      (spv-op m OpExtension "SPV_KHR_float_controls")
      (sps-emit-no-contraction sh))
    (when (= (sps-fma sh) 1)
      (spv-op m OpCapability 'FMAKHR)
      (spv-op m OpExtension "SPV_KHR_fma"))
    (when (and frag (= (sps-harness sh) 0))
      (spv-op m OpExecutionMode (sps-main sh) 'OriginUpperLeft)
      (dotimes (i 32)
        (when (and (/= (aref (sps-out-var sh) i) 0)
                   (= (aref (sif-out-kind (sps-iface sh)) i) (gfx-code shade-slot depth)))
          (spv-op m OpExecutionMode (sps-main sh) 'DepthReplacing))))
    (spv-finish m out #x00010000)))

;;; ---- Declarative stage / slot / capability helpers shared by grvspv ----

(defun spv-decorate-slot (m var kind idx interp)
  "Decorate SPIR-V Input/Output variable VAR for core:shade-slot KIND, location IDX, interpolation INTERP."
  (declare (type spv-module m) (type u32 var kind idx interp))
  (macrolet ((bi (&rest pairs)
               `(cond ,@(loop for (s b . ex) in pairs
                              collect `((= kind (gfx-code shade-slot ,s)) (spv-op m OpDecorate var 'BuiltIn ',b)
                                        ,@(loop for d in ex collect `(spv-op m OpDecorate var ',d))))
                      (t (spv-op m OpDecorate var 'Location idx)
                         (when (= interp (gfx-code shade-interp flat)) (spv-op m OpDecorate var 'Flat))
                         (when (= interp (gfx-code shade-interp noperspective)) (spv-op m OpDecorate var 'NoPerspective))))))
    (bi (position Position) (point-size PointSize) (frag-coord FragCoord)
        (front-facing FrontFacing) (vertex-id VertexIndex) (instance-id InstanceIndex)
        (point-coord PointCoord) (sample-id SampleId Flat) (depth FragDepth) (primitive-id PrimitiveId)
        (layer Layer) (viewport-index ViewportIndex) (invocation-id InvocationId)
        (tess-coord TessCoord) (tess-level-outer TessLevelOuter Patch)
        (tess-level-inner TessLevelInner Patch) (patch-vertices-in PatchVertices)))
  (when (= kind (gfx-code shade-slot patch-varying))
    (spv-op m OpDecorate var 'Patch))
  nil)

(defun spv-stage-exec-model (stage harness)
  "SPIR-V ExecutionModel enum word for core:shade-stage STAGE (or GLCompute when HARNESS=1)."
  (declare (type u32 stage harness))
  (cond ((or (= stage (gfx-code shade-stage compute)) (= harness 1)) (spv-enum ExecutionModel GLCompute))
        ((= stage (gfx-code shade-stage fragment)) (spv-enum ExecutionModel Fragment))
        ((= stage (gfx-code shade-stage geometry)) (spv-enum ExecutionModel Geometry))
        ((= stage (gfx-code shade-stage task)) (spv-enum ExecutionModel TaskEXT))
        ((= stage (gfx-code shade-stage mesh)) (spv-enum ExecutionModel MeshEXT))
        ((= stage (gfx-code shade-stage tess-control)) (spv-enum ExecutionModel TessellationControl))
        ((= stage (gfx-code shade-stage tess-eval)) (spv-enum ExecutionModel TessellationEvaluation))
        (t (spv-enum ExecutionModel Vertex))))

(defun spv-gs-in-prim-verts (in-prim)
  "Vertex count per input primitive for a Geometry Shader input topology code."
  (declare (type u32 in-prim))
  (cond ((= in-prim (gfx-code topology point-list)) 1)
        ((or (= in-prim (gfx-code topology line-list)) (= in-prim (gfx-code topology line-strip))) 2)
        ((or (= in-prim (gfx-code topology line-list-with-adjacency)) (= in-prim (gfx-code topology line-strip-with-adjacency))) 4)
        ((or (= in-prim (gfx-code topology triangle-list-with-adjacency)) (= in-prim (gfx-code topology triangle-strip-with-adjacency))) 6)
        (t 3)))

(defun spv-emit-gs-modes (m main f)
  "Emit OpCapability Geometry and Geometry Shader OpExecutionMode declarations from shade-iface F."
  (declare (type spv-module m) (type u32 main) (type shade-iface f))
  (let ((in-prim (sif-gs-in-prim f)) (out-prim (sif-gs-out-prim f))
        (max-v (sif-gs-max-verts f)) (inv (sif-gs-invocations f)))
    (declare (type u32 in-prim out-prim max-v inv))
    (spv-op m OpCapability 'Geometry)
    (cond ((= in-prim (gfx-code topology point-list))
           (spv-op m OpExecutionMode main 'InputPoints))
          ((or (= in-prim (gfx-code topology line-list)) (= in-prim (gfx-code topology line-strip)))
           (spv-op m OpExecutionMode main 'InputLines))
          ((or (= in-prim (gfx-code topology line-list-with-adjacency)) (= in-prim (gfx-code topology line-strip-with-adjacency)))
           (spv-op m OpExecutionMode main 'InputLinesAdjacency))
          ((or (= in-prim (gfx-code topology triangle-list-with-adjacency)) (= in-prim (gfx-code topology triangle-strip-with-adjacency)))
           (spv-op m OpExecutionMode main 'InputTrianglesAdjacency))
          (t (spv-op m OpExecutionMode main 'Triangles)))
    (cond ((= out-prim (gfx-code topology point-list))
           (spv-op m OpExecutionMode main 'OutputPoints))
          ((or (= out-prim (gfx-code topology line-list)) (= out-prim (gfx-code topology line-strip)))
           (spv-op m OpExecutionMode main 'OutputLineStrip))
          (t (spv-op m OpExecutionMode main 'OutputTriangleStrip)))
    (spv-op m OpExecutionMode main 'OutputVertices (if (> max-v 0) max-v 1))
    (spv-op m OpExecutionMode main 'Invocations (if (> inv 0) inv 1)))
  nil)

(defun spv-emit-entry-point (m model main wgid lid gid sg-lid in-vars out-vars clip-var)
  "Emit OpEntryPoint for MAIN with ExecutionModel MODEL and all populated interface variables."
  (declare (type spv-module m) (type u32 model main wgid lid gid sg-lid clip-var)
           (type (simple-array u32 (32)) in-vars out-vars))
  (let ((at (spv-open m :entry OpEntryPoint)))
    (declare (type u32 at) (ignore clip-var))
    (spv-put m :entry model)
    (spv-put m :entry main)
    (spv-put m :entry #x6E69616D) ; "main"
    (spv-put m :entry 0)
    (unless (= wgid 0) (spv-put m :entry wgid))
    (unless (= lid 0) (spv-put m :entry lid))
    (unless (= gid 0) (spv-put m :entry gid))
    (unless (= sg-lid 0) (spv-put m :entry sg-lid))
    (dotimes (i 32)
      (let ((v (aref in-vars i)) (dup 0))
        (declare (type u32 v dup))
        (when (/= v 0)
          (dotimes (j i) (when (= (aref in-vars j) v) (setq dup 1)))
          (when (= dup 0) (spv-put m :entry v)))))
    (dotimes (i 32)
      (let ((v (aref out-vars i)) (dup 0))
        (declare (type u32 v dup))
        (when (/= v 0)
          (dotimes (j i) (when (= (aref out-vars j) v) (setq dup 1)))
          (when (= dup 0) (spv-put m :entry v)))))
    (spv-close m :entry at))
  nil)

(defun spv-emit-stage-caps (m main int64 float64 ext-img clip-cap cap-1d cap-cube-arr cap-query
                            subgroup quad shfl ballot demote fma reconverge cap-mv cap-streams cap-geom-psize)
  "Emit optional OpCapability, OpExtension, and reconvergence OpExecutionMode declarations."
  (declare (type spv-module m)
           (type u32 main int64 float64 ext-img clip-cap cap-1d cap-cube-arr cap-query
                 subgroup quad shfl ballot demote fma reconverge cap-mv cap-streams cap-geom-psize))
  (macrolet ((cap (v c) `(when (= ,v 1) (spv-op m OpCapability ',c))))
    (cap int64 Int64) (cap float64 Float64)
    (cap ext-img StorageImageExtendedFormats)
    (when (and (= clip-cap 1) (not (logbitp 1 (spvm-pv-caps m)))) (spv-op m OpCapability 'ClipDistance))
    (cap cap-1d Sampled1D) (cap cap-cube-arr SampledCubeArray) (cap cap-query ImageQuery)
    (cap subgroup GroupNonUniform) (cap quad GroupNonUniformQuad)
    (cap shfl GroupNonUniformShuffle) (cap ballot GroupNonUniformBallot)
    (cap cap-streams GeometryStreams) (cap cap-geom-psize GeometryPointSize))
  (when (logbitp 0 cap-mv) (spv-op m OpCapability 'MultiViewport))
  (when (logbitp 1 cap-mv)
    (spv-op m OpCapability 'ShaderViewportIndexLayerEXT)
    (spv-op m OpExtension "SPV_EXT_shader_viewport_index_layer"))
  (when (= demote 1)
    (spv-op m OpCapability 'DemoteToHelperInvocation)
    (spv-op m OpExtension "SPV_EXT_demote_to_helper_invocation"))
  (when (= fma 1)
    (spv-op m OpCapability 'FMAKHR)
    (spv-op m OpExtension "SPV_KHR_fma"))
  (when (= reconverge 1)
    (spv-op m OpExtension "SPV_KHR_maximal_reconvergence")
    (spv-op m OpExecutionMode main 'MaximallyReconvergesKHR))
  nil)

(defun spv-emit-float-controls (m main spvxl has-float float64 nan-preserve denorm denorm-preserve)
  "Emit SPV_KHR_float_controls capabilities and execution modes for MAIN."
  (declare (type spv-module m) (type u32 main spvxl has-float float64 nan-preserve denorm denorm-preserve))
  (if (= spvxl 1)
      (when (and (= has-float 1) (or (= nan-preserve 1) (/= denorm 0)))
        (when (= nan-preserve 1)
          (spv-op m OpCapability 'SignedZeroInfNanPreserve)
          (spv-op m OpExecutionMode main 'SignedZeroInfNanPreserve 32)
          (when (= float64 1) (spv-op m OpExecutionMode main 'SignedZeroInfNanPreserve 64)))
        (cond ((= denorm 1)
               (spv-op m OpCapability 'DenormPreserve)
               (spv-op m OpExecutionMode main 'DenormPreserve 32))
              ((= denorm 2)
               (spv-op m OpCapability 'DenormFlushToZero)
               (spv-op m OpExecutionMode main 'DenormFlushToZero 32)))
        (spv-op m OpExtension "SPV_KHR_float_controls"))
      (when (and (= has-float 1) (or (= denorm-preserve 1) (= nan-preserve 1)))
        (when (= denorm-preserve 1) (spv-op m OpCapability 'DenormPreserve))
        (when (= nan-preserve 1) (spv-op m OpCapability 'SignedZeroInfNanPreserve))
        (spv-op m OpExtension "SPV_KHR_float_controls")
        (when (= denorm-preserve 1) (spv-op m OpExecutionMode main 'DenormPreserve 32))
        (when (= nan-preserve 1) (spv-op m OpExecutionMode main 'SignedZeroInfNanPreserve 32))))
  nil)

(defun spv-emit-ballot-word (m t-u32 t-v4u32 t-bool val lane c-0 c-1 c-2 c-3 c-5)
  "Emit Wave64/Wave128-safe 32-lane sub-warp ballot of (VAL /= 0) via OpGroupNonUniformBallot."
  (declare (type spv-module m) (type u32 t-u32 t-v4u32 t-bool val lane c-0 c-1 c-2 c-3 c-5))
  (let* ((cond (spv-op m OpINotEqual t-bool :new val c-0))
         (mask (spv-op m OpGroupNonUniformBallot t-v4u32 :new c-3 cond))
         (word (spv-op m OpShiftRightLogical t-u32 :new lane c-5))
         (r0 (spv-op m OpCompositeExtract t-u32 :new mask 0))
         (r1 (spv-op m OpSelect t-u32 :new (spv-op m OpIEqual t-bool :new word c-1)
                     (spv-op m OpCompositeExtract t-u32 :new mask 1) r0))
         (r2 (spv-op m OpSelect t-u32 :new (spv-op m OpIEqual t-bool :new word c-2)
                     (spv-op m OpCompositeExtract t-u32 :new mask 2) r1)))
    (declare (type u32 cond mask word r0 r1 r2))
    (spv-op m OpSelect t-u32 :new (spv-op m OpIEqual t-bool :new word c-3)
            (spv-op m OpCompositeExtract t-u32 :new mask 3) r2)))

(defun spv-gs-emit-vertex (m stream stream-id)
  "Emit OpEmitVertex (STREAM=0) or OpEmitStreamVertex STREAM-ID (STREAM>0)."
  (declare (type spv-module m) (type u32 stream stream-id))
  (if (= stream 0)
      (spv-op m OpEmitVertex)
      (spv-op m OpEmitStreamVertex stream-id))
  nil)

(defun spv-gs-end-primitive (m stream stream-id)
  "Emit OpEndPrimitive (STREAM=0) or OpEndStreamPrimitive STREAM-ID (STREAM>0)."
  (declare (type spv-module m) (type u32 stream stream-id))
  (if (= stream 0)
      (spv-op m OpEndPrimitive)
      (spv-op m OpEndStreamPrimitive stream-id))
  nil)

(defun spv-emit-tess-modes (m main f stage)
  "Emit OpCapability Tessellation and TCS/TES OpExecutionMode declarations from shade-iface F."
  (declare (type spv-module m) (type u32 main stage) (type shade-iface f))
  (spv-op m OpCapability 'Tessellation)
  (if (= stage (gfx-code shade-stage tess-control))
      (let ((nv (sif-tess-patch-verts f)))
        (declare (type u32 nv))
        (spv-op m OpExecutionMode main 'OutputVertices (if (> nv 0) nv 1)))
      (let ((dom (sif-tess-domain f)) (sp (sif-tess-spacing f)) (wd (sif-tess-winding f)))
        (declare (type u32 dom sp wd))
        (cond ((= dom (gfx-code tess-domain quad)) (spv-op m OpExecutionMode main 'Quads))
              ((= dom (gfx-code tess-domain isoline)) (spv-op m OpExecutionMode main 'Isolines))
              (t (spv-op m OpExecutionMode main 'Triangles)))
        (cond ((= sp (gfx-code tess-spacing frac-even)) (spv-op m OpExecutionMode main 'SpacingFractionalEven))
              ((= sp (gfx-code tess-spacing frac-odd)) (spv-op m OpExecutionMode main 'SpacingFractionalOdd))
              (t (spv-op m OpExecutionMode main 'SpacingEqual)))
        (when (/= dom (gfx-code tess-domain isoline))
          (if (= wd (gfx-code tess-winding cw))
              (spv-op m OpExecutionMode main 'VertexOrderCw)
              (spv-op m OpExecutionMode main 'VertexOrderCcw)))
        (when (= (sif-tess-point-mode f) 1)
          (spv-op m OpExecutionMode main 'PointMode))))
  nil)

(defun spv-emit-stage-modes (m main stage harness f spec-wg spec-wg-id spec-wg-default
                             local-x local-y local-z group-log2 depth-out t-u32 c-one v3u32)
  "Emit stage-specific OpExecutionMode (and extension/capability for GS/Tess/Task/Mesh) declarations."
  (declare (type spv-module m)
           (type u32 main stage harness spec-wg spec-wg-id spec-wg-default
                 local-x local-y local-z group-log2 depth-out t-u32 c-one v3u32)
           (type shade-iface f))
  (let ((is-compute (or (= stage (gfx-code shade-stage compute)) (= harness 1)))
        (is-frag (and (= stage (gfx-code shade-stage fragment)) (= harness 0)))
        (is-geom (and (= stage (gfx-code shade-stage geometry)) (= harness 0)))
        (is-tess (and (= harness 0)
                      (or (= stage (gfx-code shade-stage tess-control))
                          (= stage (gfx-code shade-stage tess-eval)))))
        (is-task (and (= stage (gfx-code shade-stage task)) (= harness 0)))
        (is-mesh (and (= stage (gfx-code shade-stage mesh)) (= harness 0))))
    (cond ((= harness 1)
           (spv-op m OpExecutionMode main 'LocalSize 64 1 1))
          (is-compute
           (if (/= spec-wg 0)
               (let* ((wg-def (if (= spec-wg-default 0) 1 spec-wg-default))
                      (wg-x (spv-op m OpSpecConstant t-u32 :new wg-def))
                      (wg-v (spv-op m OpSpecConstantComposite v3u32 :new wg-x c-one c-one)))
                 (declare (type u32 wg-def wg-x wg-v))
                 (spv-op m OpDecorate wg-x 'SpecId spec-wg-id)
                 (spv-op m OpDecorate wg-v 'BuiltIn 'WorkgroupSize))
               (if (> local-x 0)
                   (spv-op m OpExecutionMode main 'LocalSize local-x (max 1 local-y) (max 1 local-z))
                   (spv-op m OpExecutionMode main 'LocalSize (ash 1 group-log2) 1 1))))
          (is-frag
           (spv-op m OpExecutionMode main 'OriginUpperLeft)
           (when (= depth-out 1) (spv-op m OpExecutionMode main 'DepthReplacing))
           (when (and (= (sif-early-z f) 1) (= depth-out 0) (= (sif-kills f) 0))
             (spv-op m OpExecutionMode main 'EarlyFragmentTests)))
          (is-geom (spv-emit-gs-modes m main f))
          (is-tess (spv-emit-tess-modes m main f stage))
          ((or is-task is-mesh)
           (let ((lx (max 1 (if (> (sif-mesh-local-size-x f) 0) (sif-mesh-local-size-x f) local-x)))
                 (ly (max 1 (if (> (sif-mesh-local-size-y f) 0) (sif-mesh-local-size-y f) local-y)))
                 (lz (max 1 (if (> (sif-mesh-local-size-z f) 0) (sif-mesh-local-size-z f) local-z))))
             (declare (type u32 lx ly lz))
             (spv-op m OpExtension "SPV_EXT_mesh_shader")
             (spv-op m OpCapability 'MeshShadingEXT)
             (spv-op m OpExecutionMode main 'LocalSize lx ly lz)
             (when is-mesh
               (let ((topo (sif-mesh-out-topo f))
                     (mv (max 1 (sif-mesh-max-verts f)))
                     (mp (max 1 (sif-mesh-max-prims f))))
                 (declare (type u32 topo mv mp))
                 (spv-op m OpExecutionMode main 'OutputVertices mv)
                 (spv-op m OpExecutionMode main 'OutputPrimitivesEXT mp)
                 (cond ((= topo (gfx-code mesh-topo points))
                        (spv-op m OpExecutionMode main 'OutputPoints))
                       ((= topo (gfx-code mesh-topo lines))
                        (spv-op m OpExecutionMode main 'OutputLinesEXT))
                       (t (spv-op m OpExecutionMode main 'OutputTrianglesEXT)))))))))
  nil)

(defun spv-emit-entry-point-14 (m model main wgid lid gid sg-lid in-vars out-vars clip-var
                                lds-var mesh-idx-var task-pay-var priv-var pool-var params-var
                                prim-vars sb-vars cb-vars smp-vars sto-vars)
  "Emit SPIR-V 1.4 OpEntryPoint for TaskEXT/MeshEXT listing all referenced global variables."
  (declare (type spv-module m)
           (type u32 model main wgid lid gid sg-lid clip-var lds-var mesh-idx-var task-pay-var priv-var pool-var params-var)
           (type (simple-array u32 (32)) in-vars out-vars prim-vars smp-vars)
           (type (simple-array u32 (16)) sb-vars)
           (type (simple-array u32 (20)) cb-vars)
           (type (simple-array u32 (8)) sto-vars))
  (let ((at (spv-open m :entry OpEntryPoint)) (clip-done 0))
    (declare (type u32 at clip-done))
    (spv-put m :entry model)
    (spv-put m :entry main)
    (spv-put m :entry #x6E69616D) ; "main"
    (spv-put m :entry 0)
    (unless (= wgid 0) (spv-put m :entry wgid))
    (unless (= lid 0) (spv-put m :entry lid))
    (unless (= gid 0) (spv-put m :entry gid))
    (unless (= sg-lid 0) (spv-put m :entry sg-lid))
    (unless (= lds-var 0) (spv-put m :entry lds-var))
    (unless (= mesh-idx-var 0) (spv-put m :entry mesh-idx-var))
    (unless (= task-pay-var 0) (spv-put m :entry task-pay-var))
    (unless (= priv-var 0) (spv-put m :entry priv-var))
    (unless (= pool-var 0) (spv-put m :entry pool-var))
    (unless (= params-var 0) (spv-put m :entry params-var))
    (dotimes (i 32) (let ((v (aref in-vars i))) (declare (type u32 v)) (unless (= v 0) (spv-put m :entry v))))
    (dotimes (i 32)
      (let ((v (aref out-vars i)))
        (declare (type u32 v))
        (when (and (/= v 0) (not (and (= v clip-var) (= clip-done 1))))
          (when (= v clip-var) (setq clip-done 1))
          (spv-put m :entry v))))
    (dotimes (i 32) (let ((v (aref prim-vars i))) (declare (type u32 v)) (unless (= v 0) (spv-put m :entry v))))
    (dotimes (i 16) (let ((v (aref sb-vars i))) (declare (type u32 v)) (unless (= v 0) (spv-put m :entry v))))
    (dotimes (i 20) (let ((v (aref cb-vars i))) (declare (type u32 v)) (unless (= v 0) (spv-put m :entry v))))
    (dotimes (i 32) (let ((v (aref smp-vars i))) (declare (type u32 v)) (unless (= v 0) (spv-put m :entry v))))
    (dotimes (i 8) (let ((v (aref sto-vars i))) (declare (type u32 v)) (unless (= v 0) (spv-put m :entry v))))
    (spv-close m :entry at))
  nil)

(defun spv-mesh-out-var (m prim-p kind idx c-count t-f32 t-v4f32 t-i32 t-bool)
  "Declare a MeshEXT per-vertex (PRIM-P=0) or per-primitive (PRIM-P=1) Output array variable -> var id."
  (declare (type spv-module m) (type u32 prim-p kind idx c-count t-f32 t-v4f32 t-i32 t-bool))
  (cond ((and (= prim-p 0) (= kind (gfx-code shade-slot position)))
         (let* ((st (spv-op m OpTypeStruct :new t-v4f32))
                (arr (spv-op m OpTypeArray :new st c-count))
                (ptr (spv-op m OpTypePointer :new 'Output arr))
                (v (spv-op-in m :types OpVariable ptr :new 'Output)))
           (declare (type u32 st arr ptr v))
           (spv-op m OpDecorate st 'Block)
           (spv-op m OpMemberDecorate st 0 'BuiltIn 'Position)
           v))
        ((and (= prim-p 0) (= kind (gfx-code shade-slot point-size)))
         (let* ((arr (spv-op m OpTypeArray :new t-f32 c-count))
                (ptr (spv-op m OpTypePointer :new 'Output arr))
                (v (spv-op-in m :types OpVariable ptr :new 'Output)))
           (declare (type u32 arr ptr v))
           (spv-op m OpDecorate v 'BuiltIn 'PointSize)
           v))
        ((and (= prim-p 1) (= kind (gfx-code shade-slot mesh-cull-prim)))
         (let* ((arr (spv-op m OpTypeArray :new t-bool c-count))
                (ptr (spv-op m OpTypePointer :new 'Output arr))
                (v (spv-op-in m :types OpVariable ptr :new 'Output)))
           (declare (type u32 arr ptr v))
           (spv-op m OpDecorate v 'BuiltIn 'CullPrimitiveEXT)
           (spv-op m OpDecorate v 'PerPrimitiveEXT)
           v))
        ((and (= prim-p 1)
              (or (= kind (gfx-code shade-slot layer)) (= kind (gfx-code shade-slot viewport-index))
                  (= kind (gfx-code shade-slot primitive-id))))
         (let* ((arr (spv-op m OpTypeArray :new t-i32 c-count))
                (ptr (spv-op m OpTypePointer :new 'Output arr))
                (v (spv-op-in m :types OpVariable ptr :new 'Output)))
           (declare (type u32 arr ptr v))
           (cond ((= kind (gfx-code shade-slot layer)) (spv-op m OpDecorate v 'BuiltIn 'Layer))
                 ((= kind (gfx-code shade-slot viewport-index)) (spv-op m OpDecorate v 'BuiltIn 'ViewportIndex))
                 (t (spv-op m OpDecorate v 'BuiltIn 'PrimitiveId)))
           (spv-op m OpDecorate v 'PerPrimitiveEXT)
           v))
        (t
         (let* ((arr (spv-op m OpTypeArray :new t-v4f32 c-count))
                (ptr (spv-op m OpTypePointer :new 'Output arr))
                (v (spv-op-in m :types OpVariable ptr :new 'Output)))
           (declare (type u32 arr ptr v))
           (spv-op m OpDecorate v 'Location idx)
           (when (= prim-p 1) (spv-op m OpDecorate v 'PerPrimitiveEXT))
           v))))

(defun spv-mesh-indices-var (m topo c-max-prims t-u32 t-v2u32 t-v3u32)
  "Declare MeshEXT Primitive{Point,Line,Triangle}IndicesEXT output array -> (values var-id elem-ptr-type)."
  (declare (type spv-module m) (type u32 topo c-max-prims t-u32 t-v2u32 t-v3u32))
  (let* ((elem (cond ((= topo (gfx-code mesh-topo points)) t-u32)
                     ((= topo (gfx-code mesh-topo lines)) t-v2u32)
                     (t t-v3u32)))
         (arr (spv-op m OpTypeArray :new elem c-max-prims))
         (ptr (spv-op m OpTypePointer :new 'Output arr))
         (eptr (spv-op m OpTypePointer :new 'Output elem))
         (v (spv-op-in m :types OpVariable ptr :new 'Output)))
    (declare (type u32 elem arr ptr eptr v))
    (cond ((= topo (gfx-code mesh-topo points))
           (spv-op m OpDecorate v 'BuiltIn 'PrimitivePointIndicesEXT))
          ((= topo (gfx-code mesh-topo lines))
           (spv-op m OpDecorate v 'BuiltIn 'PrimitiveLineIndicesEXT))
          (t (spv-op m OpDecorate v 'BuiltIn 'PrimitiveTriangleIndicesEXT)))
    (values v eptr)))

(defun spv-task-payload-var (m c-nwords t-u32)
  "Declare TaskEXT TaskPayloadWorkgroupEXT struct { u32[nwords] } variable -> var id."
  (declare (type spv-module m) (type u32 c-nwords t-u32))
  (let* ((arr (spv-op m OpTypeArray :new t-u32 c-nwords))
         (st (spv-op m OpTypeStruct :new arr))
         (ptr (spv-op m OpTypePointer :new 'TaskPayloadWorkgroupEXT st)))
    (declare (type u32 arr st ptr))
    (spv-op-in m :types OpVariable ptr :new 'TaskPayloadWorkgroupEXT)))

(defun spv-mesh-emit-store (m var prim-p kind idx c-zero c-comp val p-out-f32 t-i32 t-bool c-u32-zero)
  "Emit OpAccessChain + OpStore for a MeshEXT per-vertex or per-primitive output component."
  (declare (type spv-module m) (type u32 var prim-p kind idx c-zero c-comp val p-out-f32 t-i32 t-bool c-u32-zero))
  (cond ((and (= prim-p 0) (= kind (gfx-code shade-slot position)))
         (let ((p (spv-op m OpAccessChain p-out-f32 :new var idx c-zero c-comp)))
           (declare (type u32 p))
           (spv-op m OpStore p val)))
        ((and (= prim-p 0) (= kind (gfx-code shade-slot point-size)))
         (let ((p (spv-op m OpAccessChain p-out-f32 :new var idx)))
           (declare (type u32 p))
           (spv-op m OpStore p val)))
        ((and (= prim-p 1) (= kind (gfx-code shade-slot mesh-cull-prim)))
         (let* ((p-bool (spv-op m OpTypePointer :new 'Output t-bool))
                (p (spv-op m OpAccessChain p-bool :new var idx))
                (b (spv-op m OpINotEqual t-bool :new val c-u32-zero)))
           (declare (type u32 p-bool p b))
           (spv-op m OpStore p b)))
        ((and (= prim-p 1)
              (or (= kind (gfx-code shade-slot layer)) (= kind (gfx-code shade-slot viewport-index))
                  (= kind (gfx-code shade-slot primitive-id))))
         (let* ((p-i32 (spv-op m OpTypePointer :new 'Output t-i32))
                (p (spv-op m OpAccessChain p-i32 :new var idx))
                (iv (spv-op m OpBitcast t-i32 :new val)))
           (declare (type u32 p-i32 p iv))
           (spv-op m OpStore p iv)))
        (t
         (let ((p (spv-op m OpAccessChain p-out-f32 :new var idx c-comp)))
           (declare (type u32 p))
           (spv-op m OpStore p val))))
  nil)

(defun spv-mesh-emit-prim (m var eptr topo pidx v0 v1 v2 t-v2u32 t-v3u32)
  "Emit OpAccessChain + OpStore into Primitive{Point,Line,Triangle}IndicesEXT[PIDX]."
  (declare (type spv-module m) (type u32 var eptr topo pidx v0 v1 v2 t-v2u32 t-v3u32))
  (let ((p (spv-op m OpAccessChain eptr :new var pidx))
        (val (cond ((= topo (gfx-code mesh-topo points)) v0)
                   ((= topo (gfx-code mesh-topo lines))
                    (spv-op m OpCompositeConstruct t-v2u32 :new v0 v1))
                   (t (spv-op m OpCompositeConstruct t-v3u32 :new v0 v1 v2)))))
    (declare (type u32 p val))
    (spv-op m OpStore p val))
  nil)

(defun spv-mesh-emit-set-counts (m verts prims)
  "Emit OpSetMeshOutputsEXT VERTS PRIMS."
  (declare (type spv-module m) (type u32 verts prims))
  (spv-op m OpSetMeshOutputsEXT verts prims)
  nil)

(defun spv-task-emit-mesh (m gx gy gz payload-var)
  "Emit OpEmitMeshTasksEXT GX GY GZ [PAYLOAD-VAR]."
  (declare (type spv-module m) (type u32 gx gy gz payload-var))
  (if (= payload-var 0)
      (spv-op m OpEmitMeshTasksEXT gx gy gz)
      (spv-op m OpEmitMeshTasksEXT gx gy gz payload-var))
  nil)

(defun spv-emit-bar-red (m t-u32 t-bool var op pred lid-x lid-y lid-z c0 c1 c2 sem-all sem-wg sem-rel merge-lbl)
  "Emit 3-barrier workgroup predicate reduction (OP: 0 POPC, 1 AND, 2 OR) via Workgroup scratch VAR.
   Ends in MERGE-LBL and returns the u32 result ID."
  (declare (type spv-module m)
           (type u32 t-u32 t-bool var op pred lid-x lid-y lid-z c0 c1 c2 sem-all sem-wg sem-rel merge-lbl))
  (let* ((pbool (spv-op m OpINotEqual t-bool :new pred c0))
         (pbit (spv-op m OpSelect t-u32 :new pbool c1 c0))
         (lxy (spv-op m OpBitwiseOr t-u32 :new lid-x lid-y))
         (lxyz (spv-op m OpBitwiseOr t-u32 :new lxy lid-z))
         (is0 (spv-op m OpIEqual t-bool :new lxyz c0))
         (init-lbl (spv-id m)))
    (declare (type u32 pbool pbit lxy lxyz is0 init-lbl))
    (spv-op m OpControlBarrier c2 c2 sem-all)
    (spv-op m OpSelectionMerge merge-lbl 'None)
    (spv-op m OpBranchConditional is0 init-lbl merge-lbl)
    (spv-op m OpLabel init-lbl)
    (spv-op m OpStore var (if (= op 1) c1 c0))
    (spv-op m OpBranch merge-lbl)
    (spv-op m OpLabel merge-lbl)
    (spv-op m OpControlBarrier c2 c2 sem-wg)
    (cond ((= op 0) (spv-op m OpAtomicIAdd t-u32 :new var c2 sem-rel pbit))
          ((= op 1) (spv-op m OpAtomicAnd t-u32 :new var c2 sem-rel pbit))
          (t (spv-op m OpAtomicOr t-u32 :new var c2 sem-rel pbit)))
    (spv-op m OpControlBarrier c2 c2 sem-wg)
    (spv-op m OpLoad t-u32 :new var)))

(defun spv-emit-tess-barrier (m c-exec c-mem c-sem)
  "Emit TCS control-point barrier (OpControlBarrier Workgroup Invocation None)."
  (declare (type spv-module m) (type u32 c-exec c-mem c-sem))
  (spv-op m OpControlBarrier c-exec c-mem c-sem)
  nil)

(defun spv-tess-var (m sc elem-ty arr-len)
  "Declare an Input (SC=0) or Output (SC=1) OpVariable of ELEM-TY (or ELEM-TY[ARR-LEN] if ARR-LEN /= 0)."
  (declare (type spv-module m) (type u32 sc elem-ty arr-len))
  (let ((ty (if (= arr-len 0) elem-ty (spv-op m OpTypeArray :new elem-ty arr-len))))
    (declare (type u32 ty))
    (if (= sc 0)
        (spv-op-in m :types OpVariable (spv-op m OpTypePointer :new 'Input ty) :new 'Input)
        (spv-op-in m :types OpVariable (spv-op m OpTypePointer :new 'Output ty) :new 'Output))))

(defun spv-tess-load-f32 (m t-u32 t-f32 p-f32 var idx1 idx2)
  "Load f32 from VAR via 1-index (IDX2=0) or 2-index OpAccessChain and bitcast to u32."
  (declare (type spv-module m) (type u32 t-u32 t-f32 p-f32 var idx1 idx2))
  (let* ((ptr (if (= idx2 0)
                  (spv-op m OpAccessChain p-f32 :new var idx1)
                  (spv-op m OpAccessChain p-f32 :new var idx1 idx2)))
         (fv (spv-op m OpLoad t-f32 :new ptr)))
    (declare (type u32 ptr fv))
    (spv-op m OpBitcast t-u32 :new fv)))

(defun spv-tess-store-f32 (m t-f32 p-f32 var val idx1 idx2)
  "Bitcast u32 VAL to f32 and store into VAR via 1-index (IDX2=0) or 2-index OpAccessChain."
  (declare (type spv-module m) (type u32 t-f32 p-f32 var val idx1 idx2))
  (let* ((fv (spv-op m OpBitcast t-f32 :new val))
         (ptr (if (= idx2 0)
                  (spv-op m OpAccessChain p-f32 :new var idx1)
                  (spv-op m OpAccessChain p-f32 :new var idx1 idx2))))
    (declare (type u32 fv ptr))
    (spv-op m OpStore ptr fv))
  nil)

(defun spv-clip-var (m f t-u32 t-f32)
  "Declare shared Output float[N] (at least 6) BuiltIn ClipDistance variable for non-TCS stages."
  (declare (type spv-module m) (type shade-iface f) (type u32 t-u32 t-f32))
  (let ((n 6))
    (declare (type u32 n))
    (dotimes (s 32)
      (when (= (aref (sif-out-kind f) s) (gfx-code shade-slot clip-distance))
        (let ((need (+ 1 (aref (sif-out-index f) s))))
          (declare (type u32 need))
          (when (> need n) (setq n need)))))
    (let* ((ar (spv-op m OpTypeArray :new t-f32 (spv-op-in m :types OpConstant t-u32 :new n)))
           (p (spv-op m OpTypePointer :new 'Output ar))
           (v (spv-op-in m :types OpVariable p :new 'Output)))
      (declare (type u32 ar p v))
      (spv-op m OpDecorate v 'BuiltIn 'ClipDistance)
      v)))

(defun spv-pv-kind-p (kind)
  "Non-nil when core:shade-slot KIND belongs in a TCS/TES gl_PerVertex interface block."
  (declare (type u32 kind))
  (or (= kind (gfx-code shade-slot position))
      (= kind (gfx-code shade-slot point-size))
      (= kind (gfx-code shade-slot clip-distance))))

(defun spv-emit-tess-psize-cap (m)
  "Emit OpCapability TessellationPointSize at most once per SPIR-V module."
  (declare (type spv-module m))
  (unless (logbitp 0 (spvm-pv-caps m))
    (setf (spvm-pv-caps m) (logior (spvm-pv-caps m) 1))
    (spv-op m OpCapability 'TessellationPointSize))
  nil)

(defun spv-pv-scan (f sc)
  "Scan shade-iface F inputs (SC=0) or outputs (SC=1) for gl_PerVertex members -> (values has-psize clip-n)."
  (declare (type shade-iface f) (type u32 sc))
  (let ((kinds (if (= sc 0) (sif-in-kind f) (sif-out-kind f)))
        (idxs (if (= sc 0) (sif-in-index f) (sif-out-index f)))
        (has-ps 0) (clip-n 0))
    (declare (type u32 has-ps clip-n))
    (dotimes (i 32)
      (let ((k (aref kinds i)))
        (declare (type u8 k))
        (cond ((= k (gfx-code shade-slot point-size)) (setq has-ps 1))
              ((= k (gfx-code shade-slot clip-distance))
               (let ((need (min 8 (max 6 (+ 1 (aref idxs i))))))
                 (declare (type u32 need))
                 (when (> need clip-n) (setq clip-n need)))))))
    (values has-ps clip-n)))

(defun spv-pv-member (f sc kind)
  "Member index of built-in KIND inside the TCS/TES gl_PerVertex block for SC (0=in, 1=out)."
  (declare (type shade-iface f) (type u32 sc kind))
  (cond ((= kind (gfx-code shade-slot position)) 0)
        ((= kind (gfx-code shade-slot point-size)) 1)
        (t (multiple-value-bind (has-ps clip-n) (spv-pv-scan f sc)
             (declare (type u32 has-ps clip-n) (ignore clip-n))
             (if (= has-ps 1) 2 1)))))

(defun spv-per-vertex-block (m sc f t-u32 t-f32 v4f32 arr-len)
  "Declare (or reuse) a Block-decorated gl_PerVertex[ARR-LEN] Input (SC=0) or Output (SC=1) variable."
  (declare (type spv-module m) (type shade-iface f) (type u32 sc t-u32 t-f32 v4f32 arr-len))
  (let ((cached (if (= sc 0) (spvm-pv-in m) (spvm-pv-out m))))
    (declare (type u32 cached))
    (when (/= cached 0) (return-from spv-per-vertex-block cached)))
  (multiple-value-bind (has-ps clip-n) (spv-pv-scan f sc)
    (declare (type u32 has-ps clip-n))
    (let* ((clip-arr (if (> clip-n 0)
                         (spv-op m OpTypeArray :new t-f32 (spv-op-in m :types OpConstant t-u32 :new clip-n))
                         0))
           (st (spv-id m))
           (at (spv-open m :types OpTypeStruct)))
      (declare (type u32 clip-arr st at))
      (spv-put m :types st)
      (spv-put m :types v4f32)
      (when (= has-ps 1) (spv-put m :types t-f32))
      (when (> clip-n 0) (spv-put m :types clip-arr))
      (spv-close m :types at)
      (spv-op m OpDecorate st 'Block)
      (spv-op m OpMemberDecorate st 0 'BuiltIn 'Position)
      (let ((mi 1))
        (declare (type u32 mi))
        (when (= has-ps 1)
          (spv-emit-tess-psize-cap m)
          (spv-op m OpMemberDecorate st mi 'BuiltIn 'PointSize)
          (setq mi (+ mi 1)))
        (when (> clip-n 0)
          (unless (logbitp 1 (spvm-pv-caps m))
            (setf (spvm-pv-caps m) (logior (spvm-pv-caps m) 2))
            (spv-op m OpCapability 'ClipDistance))
          (spv-op m OpMemberDecorate st mi 'BuiltIn 'ClipDistance)))
      (let ((v (spv-tess-var m sc st arr-len)))
        (declare (type u32 v))
        (if (= sc 0) (setf (spvm-pv-in m) v) (setf (spvm-pv-out m) v))
        v))))

(defun spv-tess-slot-load (m t-u32 t-f32 p-f32 var vid is-pv kind comp c-mem c-comp c-idx c-zero)
  "Load per-vertex f32 from VAR (gl_PerVertex block when IS-PV=1, else array) and bitcast to u32."
  (declare (type spv-module m) (type u32 t-u32 t-f32 p-f32 var vid is-pv kind comp c-mem c-comp c-idx c-zero))
  (cond ((and (= is-pv 1) (= kind (gfx-code shade-slot position)))
         (spv-op m OpBitcast t-u32 :new (spv-op m OpLoad t-f32 :new (spv-op m OpAccessChain p-f32 :new var vid c-mem c-comp))))
        ((and (= is-pv 1) (= kind (gfx-code shade-slot point-size)))
         (if (= comp 0) (spv-tess-load-f32 m t-u32 t-f32 p-f32 var vid c-mem) c-zero))
        ((and (= is-pv 1) (= kind (gfx-code shade-slot clip-distance)))
         (if (= comp 0)
             (spv-op m OpBitcast t-u32 :new (spv-op m OpLoad t-f32 :new (spv-op m OpAccessChain p-f32 :new var vid c-mem c-idx)))
             c-zero))
        (t (spv-tess-load-f32 m t-u32 t-f32 p-f32 var vid (if (= kind (gfx-code shade-slot point-size)) 0 c-comp)))))

(defun spv-tess-slot-store (m t-f32 p-f32 var val vid is-pv kind comp c-mem c-comp c-idx)
  "Bitcast u32 VAL to f32 and store into per-vertex VAR (gl_PerVertex block when IS-PV=1, else array)."
  (declare (type spv-module m) (type u32 t-f32 p-f32 var val vid is-pv kind comp c-mem c-comp c-idx))
  (cond ((and (= is-pv 1) (= kind (gfx-code shade-slot position)))
         (spv-op m OpStore (spv-op m OpAccessChain p-f32 :new var vid c-mem c-comp) (spv-op m OpBitcast t-f32 :new val)))
        ((and (= is-pv 1) (= kind (gfx-code shade-slot point-size)))
         (when (= comp 0) (spv-tess-store-f32 m t-f32 p-f32 var val vid c-mem)))
        ((and (= is-pv 1) (= kind (gfx-code shade-slot clip-distance)))
         (when (= comp 0)
           (spv-op m OpStore (spv-op m OpAccessChain p-f32 :new var vid c-mem c-idx) (spv-op m OpBitcast t-f32 :new val))))
        (t (spv-tess-store-f32 m t-f32 p-f32 var val vid (if (= kind (gfx-code shade-slot point-size)) 0 c-comp))))
  nil)

(defun spv-tcs-inv-var (m p-in-u32)
  "Declare an Input u32 OpVariable decorated with BuiltIn InvocationId."
  (declare (type spv-module m) (type u32 p-in-u32))
  (let ((v (spv-op-in m :types OpVariable p-in-u32 :new 'Input)))
    (declare (type u32 v))
    (spv-op-in m :annot OpDecorate v 'BuiltIn 'InvocationId)
    v))

(defun spv-emit-shfl (m t-u32 sg-lid val src c-mask c-31 c-3)
  "Emit 32-lane warp shuffle via OpGroupNonUniformShuffle."
  (declare (type spv-module m) (type u32 t-u32 sg-lid val src c-mask c-31 c-3))
  (let* ((base (spv-op m OpBitwiseAnd t-u32 :new sg-lid c-mask))
         (off (spv-op m OpBitwiseAnd t-u32 :new src c-31))
         (idx (spv-op m OpBitwiseOr t-u32 :new base off)))
    (declare (type u32 base off idx))
    (spv-op m OpGroupNonUniformShuffle t-u32 :new c-3 val idx)))

(defun spv-emit-raster-load (m t-u32 v2u32 v4u32 img-ty var u v)
  "Emit 2D integer raster image load returning component 0."
  (declare (type spv-module m) (type u32 t-u32 v2u32 v4u32 img-ty var u v))
  (let* ((coord (spv-op m OpCompositeConstruct v2u32 :new u v))
         (img (spv-op m OpLoad img-ty :new var))
         (v4 (spv-op m OpImageRead v4u32 :new img coord)))
    (declare (type u32 coord img v4))
    (spv-op m OpCompositeExtract t-u32 :new v4 0)))

(defun spv-emit-raster-store (m v2u32 v4u32 img-ty var u v val)
  "Emit 2D integer raster image store splatting VAL."
  (declare (type spv-module m) (type u32 v2u32 v4u32 img-ty var u v val))
  (let* ((coord (spv-op m OpCompositeConstruct v2u32 :new u v))
         (img (spv-op m OpLoad img-ty :new var))
         (v4 (spv-op m OpCompositeConstruct v4u32 :new val val val val)))
    (declare (type u32 coord img v4))
    (spv-op m OpImageWrite img coord v4))
  nil)

(defun spv-emit-srem (m t-u32 a0 a1)
  "Emit signed remainder a0 - (a0 / a1) * a1 when OpSRem is banned."
  (declare (type spv-module m) (type u32 t-u32 a0 a1))
  (let* ((q (spv-op m OpSDiv t-u32 :new a0 a1))
         (p (spv-op m OpIMul t-u32 :new q a1)))
    (declare (type u32 q p))
    (spv-op m OpISub t-u32 :new a0 p)))
