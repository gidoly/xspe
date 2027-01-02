;;;; shade.lisp - Realise src/core/shade.lisp in binary AIR 2.9 + MTLB.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates shade-stage (vertex, fragment, compute), shade-iface
;;;; (inputs, outputs, invariant position, [[color(n)]] programmable
;;;; blending, uniform banks, textures/samplers), and SSA shader operations
;;;; into binary AIR 2.9 LLVM bitcode wrapped in an MTLB v1.2.9 container
;;;; ready for MTLDevice.newLibraryWithData:error:. Static Lisp subset.

(in-package :isa.air)

;;; ---- Fixed type table indices in TYPE_BLOCK_ID --------------------------------------------

(defconstant +aty-void+ 0)
(defconstant +aty-f32+ 1)
(defconstant +aty-v4f32+ 2)
(defconstant +aty-v2f32+ 3)
(defconstant +aty-v3f32+ 4)
(defconstant +aty-i32+ 5)
(defconstant +aty-i64+ 6)
(defconstant +aty-i8+ 7)
(defconstant +aty-i1+ 8)
(defconstant +aty-f16+ 9)
(defconstant +aty-v4i32+ 10)
(defconstant +aty-v2i32+ 11)
(defconstant +aty-v4i1+ 12)
(defconstant +aty-ptr-f32-dev+ 13)
(defconstant +aty-ptr-v4f32-dev+ 14)
(defconstant +aty-ptr-v4f32-const+ 15)
(defconstant +aty-ptr-f16-dev+ 16)
(defconstant +aty-ptr-i32-dev+ 17)
(defconstant +aty-ptr-i8-dev+ 18)
(defconstant +aty-ptr-i8-const+ 19)
(defconstant +aty-metadata+ 20)
(defconstant +aty-ptr-i32-priv+ 21)  ; a private (address space 0) i32
;; { <4 x i32>, i8 }: what air.read_texture_2d returns ([AIRSPEC], measured).
(defconstant +aty-struct-v4i32-i8+ 22)
;; Types after the fixed base ones, emitted only when a shader asks for them (ASH-XTYPES: how many, a type's index
;; brings the ones before it); otherwise index 22 is the first extra type.
(defconstant +aty-v2f16+ 22)            ; a 32-bit vector of two f16 lanes (AIS-USE-V2F16)
(defconstant +aty-v3i32+ 23)            ; a 3D sample's offset
(defconstant +aty-clip+ 24)             ; [N x float], a vertex's clip distances (ASH-CLIP-N)
(defvar *air-tex-struct-ty* +aty-struct-v4i32-i8+
  "The type index of { <4 x i32>, i8 }, set when ais-finish emits it.")
(defvar *air-sample-struct-ty* +aty-struct-v4i32-i8+
  "The type index of { <4 x float>, i8 }, set when ais-finish emits it.")
(defvar *air-compare-struct-ty* +aty-struct-v4i32-i8+
  "The type index of { float, i8 }, set when ais-finish emits it.")
(defconstant +aty-base-count+ 22)

;;; ---- Handle namespaces --------------------------------------------------------------------
;;;   0          : void / none
;;;   1..64      : function parameter (idx = h - 1)
;;;   100..995   : local constant     (idx = h - 100)
;;;   1000..9191 : SSA instruction    (idx = h - 1000)

(defmacro ais-max-params () 64)
(defmacro ais-max-consts () 896)
(defmacro ais-max-insts () 8192)
(defmacro ais-max-bbs () 1024)
(defmacro ais-max-externs () 84)

;; Param kinds
(defconstant +ap-vertex-in+ 0)
(defconstant +ap-frag-in+ 1)
(defconstant +ap-frag-pos+ 2)
(defconstant +ap-color-in+ 3)
(defconstant +ap-buf-dev-ro+ 4)
(defconstant +ap-buf-dev-rw+ 5)
(defconstant +ap-buf-const+ 6)
(defconstant +ap-tex2d+ 7)
(defconstant +ap-sampler+ 8)
(defconstant +ap-tid+ 9)
(defconstant +ap-vid+ 10)
;; A 2D texture parameter.  The LLVM parameter type is a pointer in the device
;; address space, as Apple emits it; the metadata below says which texture it is.
;; 11 and 12 say the access; 7 stays as the read-write form older callers used.
(defconstant +ap-tex2d-rw+ 11)
(defconstant +ap-tex2d-ro+ 12)
(defconstant +ap-tex2d-sample+ 13)  ; the fragment's texture2d<float, sample>
(defconstant +ap-tex3d-sample+ 14)  ; the fragment's texture3d<float, sample>
(defconstant +ap-texcube-sample+ 15) ; the fragment's texturecube<float, sample>
(defconstant +ap-tex2d-shadow+ 16)   ; the fragment's depth2d<float, sample>
(defconstant +ap-texcube-shadow+ 17) ; the fragment's depthcube<float, sample>
(defconstant +ap-front-facing+ 18)   ; the fragment's bool [[front_facing]]
(defconstant +ap-point-coord+ 19)    ; the fragment's float2 [[point_coord]]
(defconstant +ap-tgid+ 20)           ; compute uint3 [[threadgroup_position_in_grid]]
(defconstant +ap-tid-in-tg+ 21)      ; compute uint3 [[thread_position_in_threadgroup]]
(defconstant +ap-tex2d-array-sample+ 22) ; texture2d_array<float, sample>
(defconstant +ap-tex2d-array-shadow+ 23) ; depth2d_array<float, sample>
;; The argument-table slots the constant banks occupy: 16 and 17, where the presenter binds them
;; (src/present/mtlframe.lisp). A texture unit below this base has a
;; slot of its own. A unit at or above it would take a bank's slot, so it is refused rather than bound
;; to the wrong argument: a pair that binds its banks elsewhere must add its base here.
(defconstant +air-param-bank-base+ 16)

;; The USSE VLDST data buffer's argument-table slot: clear of vertex streams 0..15 and the constant
;; banks at 16 and 17 (src/isa/air/shade.lisp's +air-param-bank-base+).
(defconstant +air-data-buffer-slot+ 30)

;; The compute dispatch's two input texture argument-table slots: the presenter binds a compute
;; kernel's textures at these slots (src/present/mtlframe.lisp's present-dispatch).
(defconstant +air-dispatch-tex0-slot+ 0)
(defconstant +air-dispatch-tex1-slot+ 2)

;; Constant kinds
(defconstant +ac-i32+ 0)
(defconstant +ac-i64+ 1)
(defconstant +ac-f32+ 2)
(defconstant +ac-v4f32+ 3)
(defconstant +ac-v4i32+ 4)
(defconstant +ac-i1+ 5)
(defconstant +ac-f16+ 6)
(defconstant +ac-undef+ 7)
(defconstant +ac-null+ 8)          ; the zero of the type (LLVM CST_CODE_NULL)

;; Instruction op kinds
(defconstant +ai-binop+ 1)
(defconstant +ai-unop+ 2)
(defconstant +ai-cast+ 3)
(defconstant +ai-icmp+ 4)
(defconstant +ai-fcmp+ 5)
(defconstant +ai-select+ 6)
(defconstant +ai-extractelt+ 7)
(defconstant +ai-insertelt+ 8)
(defconstant +ai-shuffle+ 9)
(defconstant +ai-gep+ 10)
(defconstant +ai-load+ 11)
(defconstant +ai-store+ 12)
(defconstant +ai-insertval+ 13)
(defconstant +ai-extractval+ 14)
(defconstant +ai-call+ 15)
(defconstant +ai-ret+ 16)
(defconstant +ai-br+ 17)
(defconstant +ai-condbr+ 18)
(defconstant +ai-phi+ 19)
(defconstant +ai-unreachable+ 20)
(defconstant +ai-alloca+ 21)
(defconstant +alloca-explicit-type+ 64)  ; AllocaPackedValues::ExplicitType, in the packed align field

;; Extern intrinsic IDs (1..(ais-max-externs))
(defconstant +ax-fma-f32+ 1)
(defconstant +ax-fma-v4f32+ 2)
(defconstant +ax-sqrt-f32+ 3)
(defconstant +ax-rsqrt-f32+ 4)
(defconstant +ax-exp2-f32+ 5)
(defconstant +ax-log2-f32+ 6)
(defconstant +ax-sin-f32+ 7)
(defconstant +ax-cos-f32+ 8)
(defconstant +ax-pow-f32+ 9)
(defconstant +ax-fabs-f32+ 10)
(defconstant +ax-fmin-f32+ 11)
(defconstant +ax-fmax-f32+ 12)
(defconstant +ax-dfdx-v4f32+ 13)
(defconstant +ax-dfdy-v4f32+ 14)
(defconstant +ax-sample2d-v4f32+ 15)
(defconstant +ax-wg-barrier+ 16)
(defconstant +ax-sg-barrier+ 17)
(defconstant +ax-discard+ 18)
;; A 2D texture read and write, and the sampler a read needs ([AIRSPEC]: the
;; signatures are those of Apple's own AIR 2.9 output, measured with llvm-dis).
(defconstant +ax-get-read-sampler+ 19)
(defconstant +ax-read-tex2d-u+ 20)
(defconstant +ax-write-tex2d-u+ 21)
(defconstant +ax-floor-f32+ 22)
(defconstant +ax-ceil-f32+ 23)
(defconstant +ax-trunc-f32+ 24)
(defconstant +ax-rint-f32+ 25)
(defconstant +ax-exp-f32+ 26)
(defconstant +ax-log-f32+ 27)
(defconstant +ax-clz-i32+ 28)
(defconstant +ax-ctz-i32+ 29)
(defconstant +ax-popcount-i32+ 30)
(defconstant +ax-reverse-bits-i32+ 31)
(defconstant +ax-gather-tex2d+ 32)
(defconstant +ax-sample-compare2d+ 33)
(defconstant +ax-sample1d+ 34)
(defconstant +ax-sample2d-bias+ 35)
(defconstant +ax-sample2d-grad+ 36)
;; not an AIR name: Air spells explicit lod as air.sample_texture_2d with the lod flag set
(defconstant +ax-sample2d-lod+ 37)
(defconstant +ax-sample3d+ 38)
(defconstant +ax-sample-cube+ 39)
;; vector overloads of the scalar intrinsics (the AIR names end .v4f32 / .v4i32)
(defconstant +ax-sqrt-v4f32+ 40)
(defconstant +ax-rsqrt-v4f32+ 41)
(defconstant +ax-exp2-v4f32+ 42)
(defconstant +ax-log2-v4f32+ 43)
(defconstant +ax-sin-v4f32+ 44)
(defconstant +ax-cos-v4f32+ 45)
(defconstant +ax-pow-v4f32+ 46)
(defconstant +ax-fabs-v4f32+ 47)
(defconstant +ax-fmin-v4f32+ 48)
(defconstant +ax-fmax-v4f32+ 49)
(defconstant +ax-floor-v4f32+ 50)
(defconstant +ax-ceil-v4f32+ 51)
(defconstant +ax-trunc-v4f32+ 52)
(defconstant +ax-rint-v4f32+ 53)
(defconstant +ax-exp-v4f32+ 54)
(defconstant +ax-log-v4f32+ 55)
(defconstant +ax-clz-v4i32+ 56)
(defconstant +ax-ctz-v4i32+ 57)
(defconstant +ax-popcount-v4i32+ 58)
(defconstant +ax-reverse-bits-v4i32+ 59)
(defconstant +ax-sample-compare-cube+ 60)
(defconstant +ax-sample-compare-2d-grad+ 61)
(defconstant +ax-sample-compare-cube-grad+ 62)
(defconstant +ax-sample-cube-grad+ 63)
(defconstant +ax-sample3d-grad+ 64)
;; a texture's size at a level, for coordinates in texels ([AIRSPEC], measured)
(defconstant +ax-width-2d+ 65)
(defconstant +ax-height-2d+ 66)
(defconstant +ax-width-3d+ 67)
(defconstant +ax-height-3d+ 68)
(defconstant +ax-depth-3d+ 69)
(defconstant +ax-width-depth2d+ 70)
(defconstant +ax-height-depth2d+ 71)
(defconstant +ax-dfdx-f32+ 72)
(defconstant +ax-dfdy-f32+ 73)
(defconstant +ax-atomic-add+ 74)
(defconstant +ax-atomic-and+ 75)
(defconstant +ax-atomic-or+ 76)
(defconstant +ax-sample2d-array+ 77)
(defconstant +ax-sample-compare2d-array+ 78)
(defconstant +ax-width-2d-array+ 79)
(defconstant +ax-height-2d-array+ 80)
(defconstant +ax-array-size-2d-array+ 81)
(defconstant +ax-width-depth2d-array+ 82)
(defconstant +ax-height-depth2d-array+ 83)
(defconstant +ax-array-size-depth2d-array+ 84)

(defparameter *air-float-rules*
  '((air-precision (w n x) (air-ulp w n x) x)
    (air-inherited (w x) (air-inexact w x) x)
    (air-same-format (f m x) (fcvt f f m x) x))
  "a bounded result's exact value (the tile is then :approx) and a conversion to its own format")

(defstruct (air-shader (:conc-name ash-))
  (bc (make-air-bc) :type air-bc)
  (mtlb (make-air-mtlb) :type air-mtlb)
  (iface (make-shade-iface) :type shade-iface)
  (reads-color 0 :type u1)
  (early-z 0 :type u1)                  ; Metal [[early_fragment_tests]] (UNVERIFIED on Apple Silicon HW)
  (has-kill 0 :type u1)
  (has-depth 0 :type u1)
  (stage 0 :type u8)                    ; 0=vertex, 1=fragment, 2=compute
  (strict 1 :type u1)                   ; 1 = strict IEEE (FMF=0, fast_math_disable)
  (invariant-pos 1 :type u1)            ; 1 = air.invariant on vertex position
  (failed 0 :type u1)
  (xtypes 0 :type u8)                   ; how many of the types from +ATY-V2F16+ on the module has
  (clip-n 0 :type u8)                   ; a vertex's clip distances: the length of its one array output, 0 for none
  (clip-at 0 :type u8)                  ; ... and which output it is
  ;; Entry name bytes
  (name (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (name-len 0 :type u32)
  ;; Function parameters (AIS-MAX-PARAMS)
  (param-n 0 :type u32)
  (param-kind (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (param-ty (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (64)))
  (param-slot (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (64)))
  (param-interp (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  ;; Outputs (max 16)
  (out-n 0 :type u32)
  (out-kind (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (out-idx (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (out-ty (make-array 32 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (32)))
  (out-val (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  ;; Input / bank / temp handles (mapped from shade.lisp slots)
  (in-handle (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (color-in-handle 0 :type u32)
  ;; the test harness's storage buffer and thread position
  (harness-buf 0 :type u32)
  (harness-tid 0 :type u32)
  (bank-handle (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2)))
  (tex-handle (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (samp-handle (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (temp-val (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  ;; Constants pool (max 896)
  (const-n 0 :type u32)
  (const-kind (make-array 896 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (896)))
  (const-ty (make-array 896 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (896)))
  (const-w0 (make-array 896 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (896)))
  (const-w1 (make-array 896 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (896)))
  (const-w2 (make-array 896 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (896)))
  (const-w3 (make-array 896 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (896)))
  ;; Basic blocks & SSA instructions (max 1024 BBs, 8192 insts)
  (bb-n 1 :type u32)
  (cur-bb 0 :type u32)
  (inst-n 0 :type u32)
  ;; each block's instructions as a list in order (AIS-ORDER-BLOCKS): an instruction's number + 1, 0 the end
  (bb-first (make-array 1024 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (1024)))
  (inst-next (make-array 8192 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (8192)))
  (inst-bb (make-array 8192 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (8192)))
  (inst-op (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8192)))
  (inst-ty (make-array 8192 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (8192)))
  (inst-sub (make-array 8192 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (8192)))
  (inst-fmf (make-array 8192 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (8192)))
  (inst-a0 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a1 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a2 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a3 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a4 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a5 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a6 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a7 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a8 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a9 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a10 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a11 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  (inst-a12 (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8192)))
  ;; Extern intrinsics used (arrays for 1..95)
  (ext-used (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (96)))
  (ext-val (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (96)))
  (ext-ty (make-array 96 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (96)))
  ;; Handle -> final LLVM value ID table
  (val-id (make-array 9216 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (9216)))
  ;; Scratch buffers for emission (strtab, md ints, etc.)
  (strtab (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (1024)))
  (strtab-len 0 :type u32)
  ;; output slots whose +ATY-V4I32+ value is signed: metadata says int4, else uint4
  (out-sint 0 :type u32)
  (scratch (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (md-idx 0 :type u32)
  (md-const-base 0 :type u32)
  (md-fn-val 0 :type u32)
  (out-md-ids (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (in-md-ids (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64))))

(defun ais-failed (sh) (ash-failed sh))

(defmacro ais-set-lit-name (sh str)
  (let ((n (length str)))
    `(progn
       ,@(loop for i below n
               collect `(setf (aref (ash-name ,sh) ,i) ,(char-code (char str i))))
       (setf (ash-name-len ,sh) ,n)
       nil)))

(defun ais-reset (sh stage)
  (declare (type air-shader sh) (type u8 stage))
  (setf (ash-stage sh) stage (ash-strict sh) 1 (ash-invariant-pos sh) 1 (ash-failed sh) 0
        (ash-xtypes sh) 0 (ash-clip-n sh) 0 (ash-clip-at sh) 0
        (ash-reads-color sh) 0 (ash-early-z sh) 0 (ash-has-kill sh) 0 (ash-has-depth sh) 0 (ash-param-n sh) 0 (ash-out-n sh) 0 (ash-out-sint sh) 0 (ash-const-n sh) 0
        (ash-bb-n sh) 1 (ash-cur-bb sh) 0 (ash-inst-n sh) 0
        (ash-color-in-handle sh) 0 (ash-harness-buf sh) 0 (ash-harness-tid sh) 0
        (ash-strtab-len sh) 0 (ash-md-idx sh) 0)
  (dotimes (i 32) (setf (aref (ash-in-handle sh) i) 0))
  (dotimes (i 2) (setf (aref (ash-bank-handle sh) i) 0))
  (dotimes (i 32) (setf (aref (ash-tex-handle sh) i) 0 (aref (ash-samp-handle sh) i) 0))
  (dotimes (i 64) (setf (aref (ash-temp-val sh) i) 0))
  (dotimes (i 96) (setf (aref (ash-ext-used sh) i) 0 (aref (ash-ext-val sh) i) 0 (aref (ash-ext-ty sh) i) 0))
  (air-bc-reset (ash-bc sh))
  (air-mtlb-reset (ash-mtlb sh))
  nil)

(defun ais-add-param (sh kind ty slot interp)
  (declare (type air-shader sh) (type u8 kind interp) (type u16 ty slot))
  (let ((i (ash-param-n sh)))
    (when (>= i (ais-max-params))
      (setf (ash-failed sh) 1)
      (return-from ais-add-param 0))
    (setf (aref (ash-param-kind sh) i) kind
          (aref (ash-param-ty sh) i) ty
          (aref (ash-param-slot sh) i) slot
          (aref (ash-param-interp sh) i) interp)
    (setf (ash-param-n sh) (1+ i))
    (1+ i)))

(defun ais-add-out (sh kind idx ty)
  (declare (type air-shader sh) (type u8 kind idx) (type u16 ty))
  (let ((i (ash-out-n sh)))
    (when (>= i 32)
      (setf (ash-failed sh) 1)
      (return-from ais-add-out 0))
    (when (= kind (gfx-code shade-slot depth)) (setf (ash-has-depth sh) 1))
    (setf (aref (ash-out-kind sh) i) kind
          (aref (ash-out-idx sh) i) idx
          (aref (ash-out-ty sh) i) ty
          (aref (ash-out-val sh) i) 0)
    (setf (ash-out-n sh) (1+ i))
    i))

;;; ---- Constants & SSA builders -------------------------------------------------------------

(defun ais-const-add (sh kind ty w0 w1 w2 w3)
  (declare (type air-shader sh) (type u8 kind) (type u16 ty) (type u32 w0 w1 w2 w3))
  (let ((n (ash-const-n sh)))
    ;; Deduplicate identical constants
    (dotimes (i n)
      (when (and (= (aref (ash-const-kind sh) i) kind)
                 (= (aref (ash-const-ty sh) i) ty)
                 (= (aref (ash-const-w0 sh) i) w0)
                 (= (aref (ash-const-w1 sh) i) w1)
                 (= (aref (ash-const-w2 sh) i) w2)
                 (= (aref (ash-const-w3 sh) i) w3))
        (return-from ais-const-add (+ 100 i))))
    (when (>= n (ais-max-consts))
      (setf (ash-failed sh) 1)
      (return-from ais-const-add 0))
    (setf (aref (ash-const-kind sh) n) kind
          (aref (ash-const-ty sh) n) ty
          (aref (ash-const-w0 sh) n) w0
          (aref (ash-const-w1 sh) n) w1
          (aref (ash-const-w2 sh) n) w2
          (aref (ash-const-w3 sh) n) w3)
    (setf (ash-const-n sh) (1+ n))
    (+ 100 n)))

(defun ais-const-i32 (sh v)
  (declare (type air-shader sh) (type u32 v))
  (ais-const-add sh +ac-i32+ +aty-i32+ v 0 0 0))

(defun ais-const-i64 (sh v)
  (declare (type air-shader sh) (type u32 v))
  (ais-const-add sh +ac-i64+ +aty-i64+ v 0 0 0))

(defun ais-const-i1 (sh v)
  (declare (type air-shader sh) (type u1 v))
  (ais-const-add sh +ac-i1+ +aty-i1+ v 0 0 0))

(defun ais-const-f32 (sh bits)
  (declare (type air-shader sh) (type u32 bits))
  (ais-const-add sh +ac-f32+ +aty-f32+ bits 0 0 0))

(defun ais-const-f16 (sh bits)
  (declare (type air-shader sh) (type u16 bits))
  (ais-const-add sh +ac-f16+ +aty-f16+ bits 0 0 0))

(defun ais-use-type (sh ty)
  "mark SH to emit the type TY, one from +ATY-V2F16+ on, and return its index"
  (declare (type air-shader sh) (type u16 ty))
  (setf (ash-xtypes sh) (max (ash-xtypes sh) (+ 1 (- ty +aty-v2f16+))))
  ty)

(defun ais-use-v2f16 (sh)
  "mark SH to emit the 32-bit vector of two f16 lanes at +ATY-V2F16+, and return its type index"
  (declare (type air-shader sh))
  (ais-use-type sh +aty-v2f16+))

(defun ais-const-v4f32 (sh x y z w)
  (declare (type air-shader sh) (type u32 x y z w))
  (ais-const-add sh +ac-v4f32+ +aty-v4f32+ x y z w))

(defun ais-const-v4i32 (sh x y z w)
  (declare (type air-shader sh) (type u32 x y z w))
  (ais-const-add sh +ac-v4i32+ +aty-v4i32+ x y z w))

(defun ais-const (sh x y z w)
  (declare (type air-shader sh) (type u32 x y z w))
  (ais-const-v4f32 sh x y z w))

(defun ais-undef (sh ty)
  (declare (type air-shader sh) (type u16 ty))
  (ais-const-add sh +ac-undef+ ty 0 0 0 0))

(defun ais-emit-inst (sh op ty sub a0 a1 a2 a3 a4 fmf &optional (a5 0) (a6 0) (a7 0) (a8 0) (a9 0)
                                                              (a10 0) (a11 0) (a12 0))
  (declare (type air-shader sh) (type u8 op) (type u16 ty sub fmf)
           (type u32 a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12))
  (let ((i (ash-inst-n sh)))
    (when (>= i (ais-max-insts))
      (setf (ash-failed sh) 1)
      (return-from ais-emit-inst 0))
    (setf (aref (ash-inst-bb sh) i) (ash-cur-bb sh)
          (aref (ash-inst-op sh) i) op
          (aref (ash-inst-ty sh) i) ty
          (aref (ash-inst-sub sh) i) sub
          (aref (ash-inst-fmf sh) i) fmf
          (aref (ash-inst-a0 sh) i) a0
          (aref (ash-inst-a1 sh) i) a1
          (aref (ash-inst-a2 sh) i) a2
          (aref (ash-inst-a3 sh) i) a3
          (aref (ash-inst-a4 sh) i) a4
          (aref (ash-inst-a5 sh) i) a5
          (aref (ash-inst-a6 sh) i) a6
          (aref (ash-inst-a7 sh) i) a7
          (aref (ash-inst-a8 sh) i) a8
          (aref (ash-inst-a9 sh) i) a9
          (aref (ash-inst-a10 sh) i) a10
          (aref (ash-inst-a11 sh) i) a11
          (aref (ash-inst-a12 sh) i) a12)
    (setf (ash-inst-n sh) (1+ i))
    (+ 1000 i)))

(defun ais-active-fmf (sh)
  (declare (type air-shader sh))
  (if (= (ash-strict sh) 1) +air-fmf-none+ +air-fmf-fast+))

(defun ais-binop (sh ty opc a b)
  (declare (type air-shader sh) (type u16 ty opc) (type u32 a b))
  (ais-emit-inst sh +ai-binop+ ty opc a b 0 0 0 +air-fmf-none+))

(defun ais-fop (sh ty opc a b)
  (declare (type air-shader sh) (type u16 ty opc) (type u32 a b))
  (ais-emit-inst sh +ai-binop+ ty opc a b 0 0 0 (ais-active-fmf sh)))

(defun ais-unop (sh ty opc a)
  (declare (type air-shader sh) (type u16 ty opc) (type u32 a))
  (ais-emit-inst sh +ai-unop+ ty opc a 0 0 0 0 (ais-active-fmf sh)))

(defun ais-cast (sh dest-ty opc a)
  (declare (type air-shader sh) (type u16 dest-ty opc) (type u32 a))
  (ais-emit-inst sh +ai-cast+ dest-ty opc a 0 0 0 0 0))

(defun ais-icmp (sh res-ty pred a b)
  (declare (type air-shader sh) (type u16 res-ty pred) (type u32 a b))
  (ais-emit-inst sh +ai-icmp+ res-ty pred a b 0 0 0 0))

(defun ais-fcmp (sh res-ty pred a b)
  (declare (type air-shader sh) (type u16 res-ty pred) (type u32 a b))
  (ais-emit-inst sh +ai-fcmp+ res-ty pred a b 0 0 0 (ais-active-fmf sh)))

(defun ais-select (sh ty cond a b)
  (declare (type air-shader sh) (type u16 ty) (type u32 cond a b))
  (ais-emit-inst sh +ai-select+ ty 0 cond a b 0 0 0))

(defun ais-extractelt (sh elem-ty vec idx-val)
  (declare (type air-shader sh) (type u16 elem-ty) (type u32 vec idx-val))
  (ais-emit-inst sh +ai-extractelt+ elem-ty 0 vec idx-val 0 0 0 0))

(defun ais-insertelt (sh vec-ty vec elt idx-val)
  (declare (type air-shader sh) (type u16 vec-ty) (type u32 vec elt idx-val))
  (ais-emit-inst sh +ai-insertelt+ vec-ty 0 vec elt idx-val 0 0 0))

(defun ais-shuffle (sh vec-ty v0 v1 mask-const)
  (declare (type air-shader sh) (type u16 vec-ty) (type u32 v0 v1 mask-const))
  (ais-emit-inst sh +ai-shuffle+ vec-ty 0 v0 v1 mask-const 0 0 0))

(defun ais-splat (sh f-val)
  (declare (type air-shader sh) (type u32 f-val))
  (let* ((u (ais-undef sh +aty-v4f32+))
         (z (ais-const-i32 sh 0))
         (ins (ais-insertelt sh +aty-v4f32+ u f-val z))
         (mask (ais-const-v4i32 sh 0 0 0 0)))
    (ais-shuffle sh +aty-v4f32+ ins u mask)))

(defun ais-splat-i32 (sh v)
  "the i32 V in all four lanes of a v4i32"
  (declare (type air-shader sh) (type u32 v))
  (let* ((u (ais-undef sh +aty-v4i32+))
         (z (ais-const-i32 sh 0))
         (ins (ais-insertelt sh +aty-v4i32+ u v z))
         (mask (ais-const-v4i32 sh 0 0 0 0)))
    (ais-shuffle sh +aty-v4i32+ ins u mask)))

(defun ais-swizzle (sh v sel)
  (declare (type air-shader sh) (type u32 v) (type u8 sel))
  (if (= sel #xE4)
      v
      (let ((mask (ais-const-v4i32 sh (ldb (byte 2 0) sel) (ldb (byte 2 2) sel)
                                   (ldb (byte 2 4) sel) (ldb (byte 2 6) sel))))
        (ais-shuffle sh +aty-v4f32+ v (ais-undef sh +aty-v4f32+) mask))))

(defun ais-merge (sh old new mask)
  (declare (type air-shader sh) (type u32 old new) (type u8 mask))
  (cond ((= mask 15) new)
        ((= mask 0) old)
        (t (let ((c (ais-const-v4i32 sh
                                     (if (logbitp 0 mask) 4 0)
                                     (if (logbitp 1 mask) 5 1)
                                     (if (logbitp 2 mask) 6 2)
                                     (if (logbitp 3 mask) 7 3))))
             (ais-shuffle sh +aty-v4f32+ old new c)))))

(defun ais-gep (sh ptr-ty elem-ty ptr idx)
  (declare (type air-shader sh) (type u16 ptr-ty elem-ty) (type u32 ptr idx))
  (ais-emit-inst sh +ai-gep+ ptr-ty elem-ty ptr idx 0 0 0 0))

(defun ais-load (sh val-ty ptr align)
  (declare (type air-shader sh) (type u16 val-ty) (type u32 ptr align))
  (ais-emit-inst sh +ai-load+ val-ty 0 ptr align 0 0 0 0))

(defun ais-store (sh ptr val align)
  (declare (type air-shader sh) (type u32 ptr val align))
  (ais-emit-inst sh +ai-store+ +aty-void+ 0 ptr val align 0 0 0))

(defun ais-alloca (sh elem-ty ptr-ty align)
  "an alloca of ELEM-TY in the private address space -> its PTR-TY handle"
  (declare (type air-shader sh) (type u16 elem-ty ptr-ty) (type u32 align))
  ;; LLVM 23's ALLOCA record is [element type, size's type, size, packed align]: one element
  (ais-emit-inst sh +ai-alloca+ ptr-ty 0 elem-ty (ais-const-i32 sh 1) align 0 0 0))

(defun ais-buffer-load (sh ptr-handle elem-ty ptr-ty idx-u32 align)
  (declare (type air-shader sh) (type u32 ptr-handle idx-u32 align) (type u16 elem-ty ptr-ty))
  (let* ((idx64 (ais-cast sh +aty-i64+ +cast-zext+ idx-u32))
         (p (ais-gep sh ptr-ty elem-ty ptr-handle idx64)))
    (ais-load sh elem-ty p align)))

(defun ais-buffer-store (sh ptr-handle elem-ty ptr-ty idx-u32 val-handle align)
  (declare (type air-shader sh) (type u32 ptr-handle idx-u32 val-handle align) (type u16 elem-ty ptr-ty))
  (let* ((idx64 (ais-cast sh +aty-i64+ +cast-zext+ idx-u32))
         (p (ais-gep sh ptr-ty elem-ty ptr-handle idx64)))
    (ais-store sh p val-handle align)))

(defun ais-insertval (sh agg-ty agg elt idx)
  (declare (type air-shader sh) (type u16 agg-ty) (type u32 agg elt idx))
  (ais-emit-inst sh +ai-insertval+ agg-ty 0 agg elt idx 0 0 0))

(defun ais-extractval (sh elem-ty agg idx)
  (declare (type air-shader sh) (type u16 elem-ty) (type u32 agg idx))
  (ais-emit-inst sh +ai-extractval+ elem-ty 0 agg idx 0 0 0 0))

(defun ais-call-ext (ext-id ret-ty)
  "the AIR extern id for EXT-ID at result type RET-TY: a vector result uses the .v4f32/.v4i32
   overload, a scalar result the .f32/.i32 one"
  (declare (type u8 ext-id) (type u16 ret-ty))
  (if (or (= ret-ty +aty-v4f32+) (= ret-ty +aty-v4i32+))
      (case ext-id
        (1 2) (3 40) (4 41) (5 42) (6 43) (7 44) (8 45) (9 46) (10 47) (11 48) (12 49)
        (22 50) (23 51) (24 52) (25 53) (26 54) (27 55) (28 56) (29 57) (30 58) (31 59)
        (otherwise ext-id))
      (case ext-id
        (2 1) (40 3) (41 4) (42 5) (43 6) (44 7) (45 8) (46 9) (47 10) (48 11) (49 12)
        (50 22) (51 23) (52 24) (53 25) (54 26) (55 27) (56 28) (57 29) (58 30) (59 31)
        (otherwise ext-id))))

(defun ais-call (sh ext-id ret-ty nargs a0 a1 a2 a3 &optional (a4 0) (a5 0) (a6 0) (a7 0) (a8 0)
                                                               (a9 0) (a10 0) (a11 0))
  (declare (type air-shader sh) (type u8 ext-id nargs) (type u16 ret-ty)
           (type u32 a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11))
  (let ((ext (ais-call-ext ext-id ret-ty)))
    (declare (type u8 ext))
    (setf (aref (ash-ext-used sh) ext) 1)
    (ais-emit-inst sh +ai-call+ ret-ty ext nargs a0 a1 a2 a3 (ais-active-fmf sh)
                    a4 a5 a6 a7 a8 a9 a10 a11)))

(defun ais-barrier (sh kind flags scope)
  "Emit air.wg.barrier (kind 0) or air.simdgroup.barrier (kind 1)."
  (declare (type air-shader sh) (type u8 kind) (type u32 flags scope))
  (let ((c-flags (ais-const-i32 sh flags))
        (c-scope (ais-const-i32 sh scope))
        (c-one (ais-const-i32 sh 1)))
    (ais-call sh (if (= kind 0) +ax-wg-barrier+ +ax-sg-barrier+)
              +aty-void+ 3 c-flags c-scope c-one 0)))

(defun ais-dfdx (sh v)
  (declare (type air-shader sh) (type u32 v))
  (ais-call sh +ax-dfdx-v4f32+ +aty-v4f32+ 1 v 0 0 0))

(defun ais-dfdy (sh v)
  (declare (type air-shader sh) (type u32 v))
  (ais-call sh +ax-dfdy-v4f32+ +aty-v4f32+ 1 v 0 0 0))

(defun ais-sample (sh tex-param samp-param coords-v2f32)
  (declare (type air-shader sh) (type u32 tex-param samp-param coords-v2f32))
  (let* ((c1 (ais-const-i1 sh 1))
         (c0 (ais-const-i1 sh 0))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample2d-v4f32+ *air-sample-struct-ty* 9
                      tex-param samp-param coords-v2f32 c1 z2 c0 zf zf zi)))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-3d (sh tex-param samp-param coords-v3f32 &optional (explicit-lod 0) (lod-f32 0))
  "the 3D texel of TEX-PARAM at COORDS, with EXPLICIT-LOD or a bias"
  (declare (type air-shader sh) (type u32 tex-param samp-param coords-v3f32 explicit-lod lod-f32))
  ;; measured from air.sample_texture_3d.v4f32 ([AIRSPEC]): the arguments of the 2D form, the offset three wide
  (let* ((c1 (ais-const-i1 sh 1))
         (z3 (ais-const-add sh +ac-null+ (ais-use-type sh +aty-v3i32+) 0 0 0 0))
         (flag (ais-const-i1 sh explicit-lod))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (lod (if (= lod-f32 0) zf lod-f32))
         (v (ais-call sh +ax-sample3d+ *air-sample-struct-ty* 9
                      tex-param samp-param coords-v3f32 c1 z3 flag lod zf zi)))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-3d-grad (sh tex-param samp-param coords-v3f32 dx-v3f32 dy-v3f32)
  "the 3D texel of TEX-PARAM at COORDS with explicit gradients DX and DY"
  (declare (type air-shader sh) (type u32 tex-param samp-param coords-v3f32 dx-v3f32 dy-v3f32))
  ;; measured from air.sample_texture_3d_grad.v4f32 ([AIRSPEC])
  (let* ((c1 (ais-const-i1 sh 1))
         (z3 (ais-const-add sh +ac-null+ (ais-use-type sh +aty-v3i32+) 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample3d-grad+ *air-sample-struct-ty* 9
                      tex-param samp-param coords-v3f32 dx-v3f32 dy-v3f32 zf c1 z3 zi)))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-cube (sh tex-param samp-param coords-v3f32 &optional (explicit-lod 0) (lod-f32 0))
  "the cube texel of TEX-PARAM at direction COORDS, with EXPLICIT-LOD or a bias"
  (declare (type air-shader sh)
           (type u32 tex-param samp-param coords-v3f32 explicit-lod lod-f32))
  ;; measured from air.sample_texture_cube.v4f32 ([AIRSPEC]): the flag i1 selects explicit LOD
  ;; and the first float carries the level or bias
  (let* ((zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (flag (ais-const-i1 sh explicit-lod))
         (lod (if (= lod-f32 0) zf lod-f32))
         (v (ais-call sh +ax-sample-cube+ *air-sample-struct-ty* 7
                      tex-param samp-param coords-v3f32 flag lod zf zi)))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-cube-grad (sh tex-param samp-param coords-v3f32 dx-v3f32 dy-v3f32)
  "the cube texel of TEX-PARAM at direction COORDS with explicit gradients DX and DY"
  (declare (type air-shader sh)
           (type u32 tex-param samp-param coords-v3f32 dx-v3f32 dy-v3f32))
  ;; measured from air.sample_texture_cube_grad.v4f32 ([AIRSPEC])
  (let* ((zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample-cube-grad+ *air-sample-struct-ty* 7
                      tex-param samp-param coords-v3f32 dx-v3f32 dy-v3f32 zf zi)))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-grad (sh tex-param samp-param coords-v2f32 dx-v2f32 dy-v2f32)
  "the 2D texel of TEX-PARAM at COORDS with explicit gradients DX and DY"
  (declare (type air-shader sh)
           (type u32 tex-param samp-param coords-v2f32 dx-v2f32 dy-v2f32))
  ;; the gradients, the least level, the offset's flag and offset, 0 (measured: [AIRSPEC])
  (let* ((c1 (ais-const-i1 sh 1))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample2d-grad+ *air-sample-struct-ty* 9 tex-param samp-param
                      coords-v2f32 dx-v2f32 dy-v2f32 zf c1 z2 zi)))
    (declare (type u32 c1 z2 zf zi v))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-texture-size (sh tex-param axis dim shadow &optional (arrayed 0) (lod-i32 0))
  "the size in texels (an i32) of TEX-PARAM's level LOD-I32 (default 0) along AXIS (0 width, 1 height, 2 depth/array);
   0 where there is no such query"
  (declare (type air-shader sh) (type u32 tex-param axis dim shadow arrayed lod-i32))
  (let ((lv (if (= lod-i32 0) (ais-const-i32 sh 0) lod-i32)))
    (declare (type u32 lv))
    (cond ((and (= dim (gfx-code shade-dim dim-2d)) (= arrayed 1))
           (cond ((= axis 0) (ais-call sh (if (= shadow 1) +ax-width-depth2d-array+ +ax-width-2d-array+) +aty-i32+ 2 tex-param lv 0 0))
                 ((= axis 1) (ais-call sh (if (= shadow 1) +ax-height-depth2d-array+ +ax-height-2d-array+) +aty-i32+ 2 tex-param lv 0 0))
                 ((= axis 2) (ais-call sh (if (= shadow 1) +ax-array-size-depth2d-array+ +ax-array-size-2d-array+) +aty-i32+ 1 tex-param 0 0 0))
                 (t 0)))
          ((= dim (gfx-code shade-dim dim-3d))
           (ais-call sh (+ +ax-width-3d+ (min axis 2)) +aty-i32+ 2 tex-param lv 0 0))
          ((or (/= dim (gfx-code shade-dim dim-2d)) (> axis 1)) 0)
          (t (ais-call sh (+ (if (= shadow 1) +ax-width-depth2d+ +ax-width-2d+) axis) +aty-i32+ 2 tex-param lv 0 0)))))

(defun ais-sample-2d-array (sh tex-param samp-param coords-v2f32 slice-i32 &optional (explicit-lod 0) (lod-f32 0))
  "2D array sample of TEX-PARAM at COORDS-V2F32, layer SLICE-I32, with optional EXPLICIT-LOD or bias LOD-F32."
  (declare (type air-shader sh) (type u32 tex-param samp-param coords-v2f32 slice-i32 explicit-lod lod-f32))
  (let* ((c1 (ais-const-i1 sh 1))
         (flag (ais-const-i1 sh explicit-lod))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (lod (if (= lod-f32 0) zf lod-f32))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample2d-array+ *air-sample-struct-ty* 10
                      tex-param samp-param coords-v2f32 slice-i32 c1 z2 flag lod zf zi)))
    (declare (type u32 c1 flag z2 zf lod zi v))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-compare-2d-array (sh tex-param samp-param coords-v2f32 slice-i32 ref-f32
                                    &optional (explicit-lod 0) (lod-f32 0))
  "2D depth array shadow compare of TEX-PARAM at COORDS-V2F32, layer SLICE-I32, against REF-F32."
  (declare (type air-shader sh)
           (type u32 tex-param samp-param coords-v2f32 slice-i32 ref-f32 explicit-lod lod-f32))
  (let* ((c1 (ais-const-i1 sh 1))
         (one (ais-const-i32 sh 1))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (flag (ais-const-i1 sh explicit-lod))
         (lod (if (= lod-f32 0) zf lod-f32))
         (v (ais-call sh +ax-sample-compare2d-array+ *air-compare-struct-ty* 12
                      tex-param samp-param one coords-v2f32 slice-i32 ref-f32 c1 z2 flag lod zf zi)))
    (declare (type u32 c1 one z2 zf zi flag lod v))
    (ais-splat sh (ais-extractval sh +aty-f32+ v 0))))

(defun ais-gather (sh tex-param samp-param coords-v2f32 comp)
  "component COMP of the four texels around COORDS of TEX-PARAM"
  (declare (type air-shader sh) (type u32 tex-param samp-param coords-v2f32 comp))
  (let* ((c1 (ais-const-i1 sh 1))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (c (ais-const-i32 sh comp))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-gather-tex2d+ *air-sample-struct-ty* 7 tex-param samp-param coords-v2f32 c1 z2 c zi)))
    (declare (type u32 c1 z2 c zi v))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-bias (sh tex-param samp-param coords-v2f32 bias-f32)
  "the 2D texel of TEX-PARAM at COORDS with the LOD bias BIAS-F32"
  (declare (type air-shader sh) (type u32 tex-param samp-param coords-v2f32 bias-f32))
  ;; the second i1 is false and the first float carries the bias ([AIRSPEC], measured with
  ;; metal-objdump: t.sample(s, uv, bias(b)) keeps the plain sample and passes the bias there)
  (let* ((c1 (ais-const-i1 sh 1))
         (c0 (ais-const-i1 sh 0))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample2d-v4f32+ *air-sample-struct-ty* 9
                      tex-param samp-param coords-v2f32 c1 z2 c0 bias-f32 zf zi)))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-lod (sh tex-param samp-param coords-v2f32 lod-f32)
  "the 2D texel of TEX-PARAM at COORDS at explicit level LOD-F32"
  (declare (type air-shader sh) (type u32 tex-param samp-param coords-v2f32 lod-f32))
  ;; Air has no air.sample_texture_2d_lod: an explicit-lod 2D sample is air.sample_texture_2d
  ;; with the second i1 true and the level in the first float ([AIRSPEC])
  (let* ((c1 (ais-const-i1 sh 1))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample2d-v4f32+ *air-sample-struct-ty* 9
                      tex-param samp-param coords-v2f32 c1 z2 c1 lod-f32 zf zi)))
    (ais-extractval sh +aty-v4f32+ v 0)))

(defun ais-sample-compare-2d (sh tex-param samp-param coords-v2f32 ref-f32
                              &optional (explicit-lod 0) (lod-f32 0))
  "the 2D shadow compare of TEX-PARAM at COORDS against REF-F32, with EXPLICIT-LOD or a bias"
  (declare (type air-shader sh)
           (type u32 tex-param samp-param coords-v2f32 ref-f32 explicit-lod lod-f32))
  ;; measured from air.sample_compare_depth_2d.f32 ([AIRSPEC]): the flag i1 selects explicit LOD
  ;; and the first float carries the level or bias
  (let* ((c1 (ais-const-i1 sh 1))
         (one (ais-const-i32 sh 1))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (flag (ais-const-i1 sh explicit-lod))
         (lod (if (= lod-f32 0) zf lod-f32))
         (v (ais-call sh +ax-sample-compare2d+ *air-compare-struct-ty* 11
                      tex-param samp-param one coords-v2f32 ref-f32 c1 z2 flag lod zf zi)))
    (ais-splat sh (ais-extractval sh +aty-f32+ v 0))))

(defun ais-sample-compare-cube (sh tex-param samp-param coords-v3f32 ref-f32
                                &optional (explicit-lod 0) (lod-f32 0))
  "the cube shadow compare of TEX-PARAM at direction COORDS against REF-F32"
  (declare (type air-shader sh)
           (type u32 tex-param samp-param coords-v3f32 ref-f32 explicit-lod lod-f32))
  ;; measured from air.sample_compare_depth_cube.f32: 9 arguments, returned as { float, i8 }
  (let* ((one (ais-const-i32 sh 1))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (flag (ais-const-i1 sh explicit-lod))
         (lod (if (= lod-f32 0) zf lod-f32))
         (v (ais-call sh +ax-sample-compare-cube+ *air-compare-struct-ty* 9
                      tex-param samp-param one coords-v3f32 ref-f32 flag lod zf zi)))
    (ais-splat sh (ais-extractval sh +aty-f32+ v 0))))

(defun ais-sample-compare-2d-grad (sh tex-param samp-param coords-v2f32 ref-f32 dx-v2f32 dy-v2f32)
  "the 2D shadow compare of TEX-PARAM at COORDS against REF-F32 with gradients DX and DY"
  (declare (type air-shader sh)
           (type u32 tex-param samp-param coords-v2f32 ref-f32 dx-v2f32 dy-v2f32))
  ;; measured from air.sample_compare_depth_2d_grad.f32 ([AIRSPEC])
  (let* ((c1 (ais-const-i1 sh 1))
         (one (ais-const-i32 sh 1))
         (z2 (ais-const-add sh +ac-null+ +aty-v2i32+ 0 0 0 0))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample-compare-2d-grad+ *air-compare-struct-ty* 11
                      tex-param samp-param one coords-v2f32 ref-f32 dx-v2f32 dy-v2f32
                      zf c1 z2 zi)))
    (ais-splat sh (ais-extractval sh +aty-f32+ v 0))))

(defun ais-sample-compare-cube-grad (sh tex-param samp-param coords-v3f32 ref-f32 dx-v3f32 dy-v3f32)
  "the cube shadow compare of TEX-PARAM at direction COORDS against REF-F32 with gradients DX and DY"
  (declare (type air-shader sh)
           (type u32 tex-param samp-param coords-v3f32 ref-f32 dx-v3f32 dy-v3f32))
  ;; measured from air.sample_compare_depth_cube_grad.f32 ([AIRSPEC])
  (let* ((one (ais-const-i32 sh 1))
         (zf (ais-const-f32 sh 0))
         (zi (ais-const-i32 sh 0))
         (v (ais-call sh +ax-sample-compare-cube-grad+ *air-compare-struct-ty* 9
                      tex-param samp-param one coords-v3f32 ref-f32 dx-v3f32 dy-v3f32 zf zi)))
    (ais-splat sh (ais-extractval sh +aty-f32+ v 0))))

(defun ais-kill (sh)
  (declare (type air-shader sh))
  (setf (ash-has-kill sh) 1)
  (ais-call sh +ax-discard+ +aty-void+ 0 0 0 0 0))

(defun ais-begin-block (sh)
  (declare (type air-shader sh))
  (let ((b (ash-bb-n sh)))
    (when (>= b (ais-max-bbs))
      (setf (ash-failed sh) 1)
      (return-from ais-begin-block 0))
    (setf (ash-bb-n sh) (1+ b) (ash-cur-bb sh) b)
    b))

(defun ais-set-block (sh bb)
  (declare (type air-shader sh) (type u32 bb))
  (setf (ash-cur-bb sh) bb)
  nil)

(defun ais-br (sh target-bb)
  (declare (type air-shader sh) (type u32 target-bb))
  (ais-emit-inst sh +ai-br+ +aty-void+ 0 target-bb 0 0 0 0 0))

(defun ais-condbr (sh cond-i1 true-bb false-bb)
  (declare (type air-shader sh) (type u32 cond-i1 true-bb false-bb))
  (ais-emit-inst sh +ai-condbr+ +aty-void+ 0 true-bb false-bb cond-i1 0 0 0))

(defun ais-set-target (sh ins k block)
  "set target K of branch INS (0: a br's block, or a condbr's true; 1: a condbr's false) to BLOCK"
  (declare (type air-shader sh) (type u32 ins k block))
  (cond ((or (>= ins (ash-inst-n sh))
             (not (or (= (aref (ash-inst-op sh) ins) +ai-br+) (= (aref (ash-inst-op sh) ins) +ai-condbr+))))
         (setf (ash-failed sh) 1))
        ((= k 0) (setf (aref (ash-inst-a0 sh) ins) block))
        (t (setf (aref (ash-inst-a1 sh) ins) block)))
  nil)

(defun ais-phi (sh ty v0 b0 v1 b1)
  (declare (type air-shader sh) (type u16 ty) (type u32 v0 b0 v1 b1))
  (ais-emit-inst sh +ai-phi+ ty 0 v0 b0 v1 b1 0 0))

(defun ais-phi-set-v1 (sh phi v1)
  "set the second incoming value of PHI, for a loop header phi whose back-edge
   value is known only after its body has been emitted"
  (declare (type air-shader sh) (type u32 phi v1))
  (let ((i (- phi 1000)))
    (declare (type u32 i))
    (when (and (>= phi 1000) (< i (ash-inst-n sh)) (= (aref (ash-inst-op sh) i) +ai-phi+))
      (setf (aref (ash-inst-a2 sh) i) v1)))
  nil)

(defun ais-phi-v0 (sh phi)
  "the first incoming value of PHI"
  (declare (type air-shader sh) (type u32 phi))
  (let ((i (- phi 1000)))
    (declare (type u32 i))
    (if (and (>= phi 1000) (< i (ash-inst-n sh)) (= (aref (ash-inst-op sh) i) +ai-phi+))
        (aref (ash-inst-a0 sh) i)
        0)))

(defun ais-ret (sh val)
  (declare (type air-shader sh) (type u32 val))
  (ais-emit-inst sh +ai-ret+ +aty-void+ 0 val 0 0 0 0 0))

(defun ais-unreachable (sh)
  "terminate a block that no path reaches"
  (declare (type air-shader sh))
  (ais-emit-inst sh +ai-unreachable+ +aty-void+ 0 0 0 0 0 0 0))

(defun ais-in (sh slot) (aref (ash-in-handle sh) slot))
(defun ais-tex (sh u) (aref (ash-tex-handle sh) u))
(defun ais-samp (sh u) (aref (ash-samp-handle sh) u))
(defun ais-out (sh idx val) (setf (aref (ash-out-val sh) idx) val) nil)

(defun ais-scalar-slot-p (kind)
  "1 where an output of the shade-slot KIND is one f32, not a vec4: depth, a point's size, a clip distance"
  (declare (type u8 kind))
  (if (or (= kind (gfx-code shade-slot depth)) (= kind (gfx-code shade-slot point-size))
          (= kind (gfx-code shade-slot clip-distance)))
      1 0))

(defun ais-out-slot (sh iface slot val)
  "slot SLOT of SHADE-IFACE IFACE, an output the stage has, is VAL. The clip distances are one output, an array: one
   that no slot has is 0, which clips nothing"
  (declare (type air-shader sh) (type shade-iface iface) (type u32 slot val))
  (let ((kind (aref (sif-out-kind iface) slot)) (idx (aref (sif-out-index iface) slot)) (at (ash-clip-at sh)))
    (declare (type u8 kind idx) (type u32 at))
    (if (= kind (gfx-code shade-slot clip-distance))
        (let ((all (aref (ash-out-val sh) at)))
          (declare (type u32 all))
          (ais-out sh at (ais-insertval sh +aty-clip+
                                        (if (= all 0) (ais-const-add sh +ac-null+ +aty-clip+ 0 0 0 0) all) val idx)))
        (dotimes (i (ash-out-n sh))
          (when (and (= (aref (ash-out-kind sh) i) kind) (= (aref (ash-out-idx sh) i) idx)) (ais-out sh i val)))))
  nil)

(defun ais-temp (sh i) (aref (ash-temp-val sh) i))
(defun ais-set-temp (sh i v) (setf (aref (ash-temp-val sh) i) v) nil)

;;; ---- Stage initialization from shade-iface ------------------------------------------------

(defun ais-deriv (sh y-p v)
  "scalar derivative of f32 V along x (Y-P 0) or y (Y-P 1)"
  (declare (type air-shader sh) (type u32 y-p v))
  (ais-call sh (if (= y-p 1) +ax-dfdy-f32+ +ax-dfdx-f32+) +aty-f32+ 1 v 0 0 0))

(defun ais-atomic (sh op ptr val)
  "the relaxed atomic OP (0 add, 1 and, 2 or) of i32 VAL at device pointer PTR -> the word before"
  (declare (type air-shader sh) (type u32 op ptr val))
  ;; relaxed order 0, scope 2, flags 0, not volatile: atomic_fetch_add_explicit's call ([AIRSPEC], measured)
  (let ((ext (case op (0 +ax-atomic-add+) (1 +ax-atomic-and+) (otherwise +ax-atomic-or+)))
        (zero (ais-const-i32 sh 0)) (scope (ais-const-i32 sh 2)) (plain (ais-const-i1 sh 0)))
    (declare (type u8 ext) (type u32 zero scope plain))
    (ais-call sh ext +aty-i32+ 6 ptr val zero scope zero plain)))

(defun ais-add-texture (sh iface u slot)
  "unit U of SHADE-IFACE IFACE: its texture's parameter and its sampler's, both at argument SLOT; a shape with no
   AIR type here refuses the shader"
  (declare (type air-shader sh) (type shade-iface iface) (type u32 u slot))
  (let* ((dim (aref (sif-sampler-dim iface) u))
         (fl (aref (sif-sampler-flags iface) u))
         (shadow (if (logtest fl +shade-sample-shadow+) 1 0))
         (arrayed (if (logtest fl +shade-sample-array+) 1 0))
         (pk (cond ((= dim (gfx-code shade-dim dim-2d))
                    (if (= arrayed 1)
                        (if (= shadow 1) +ap-tex2d-array-shadow+ +ap-tex2d-array-sample+)
                        (if (= shadow 1) +ap-tex2d-shadow+ +ap-tex2d-sample+)))
                   ((and (= dim (gfx-code shade-dim dim-cube)) (= arrayed 0))
                    (if (= shadow 1) +ap-texcube-shadow+ +ap-texcube-sample+))
                   ((and (= dim (gfx-code shade-dim dim-3d)) (= shadow 0) (= arrayed 0)) +ap-tex3d-sample+)
                   (t 0))))
    (declare (type u8 dim shadow arrayed pk) (type u32 fl))
    (if (= pk 0)
        (setf (ash-failed sh) 1)
        (setf (aref (ash-tex-handle sh) u) (ais-add-param sh pk +aty-ptr-i32-dev+ slot 0)
              (aref (ash-samp-handle sh) u) (ais-add-param sh +ap-sampler+ +aty-ptr-i8-const+ slot 0))))
  nil)

(defun ais-begin-vertex (sh iface)
  "Configure SH as a vertex stage from SHADE-IFACE IFACE."
  (declare (type air-shader sh) (type shade-iface iface))
  (ais-reset sh +mtlb-func-vertex+)
  (ais-set-lit-name sh "vs_main")
  (dotimes (s (shade-slots))
    (when (logbitp s (sif-in-used iface))
      (let ((kind (aref (sif-in-kind iface) s))
            (idx (aref (sif-in-index iface) s))
            (interp (aref (sif-in-interp iface) s)))
        (when (= kind (gfx-code shade-slot attribute))
          (setf (aref (ash-in-handle sh) s)
                (ais-add-param sh +ap-vertex-in+ +aty-v4f32+ idx interp))))))
  (ais-declare-banks sh iface)
  ;; a vertex texture unit in 16..19 (RSX) or 28..31 (Maxwell) maps to sampler slot 0..3
  ;; (within MTL4ArgumentTable's 16-sampler limit); units below 16 keep their own slot; 20..27 refuse.
  (dotimes (u 32)
    (when (logbitp u (sif-sampler-used iface))
      (cond ((< u +air-param-bank-base+) (ais-add-texture sh iface u u))
            ((< u 20) (ais-add-texture sh iface u (- u +air-param-bank-base+)))
            ((>= u 28) (ais-add-texture sh iface u (- u 28)))
            (t (setf (ash-failed sh) 1)))))
  (dotimes (s (shade-slots))
    (when (logbitp s (sif-out-used iface))
      (let ((kind (aref (sif-out-kind iface) s))
            (idx (aref (sif-out-index iface) s)))
        (cond ((/= kind (gfx-code shade-slot clip-distance))
               (ais-add-out sh kind idx (if (= kind (gfx-code shade-slot point-size)) +aty-f32+ +aty-v4f32+)))
              (t (when (= (ash-clip-n sh) 0)
                   ;; the distances are one array: its place the first one's, its length the last one's index + 1
                   (setf (ash-clip-at sh) (ais-add-out sh kind 0 (ais-use-type sh +aty-clip+))))
                 (setf (ash-clip-n sh) (max (ash-clip-n sh) (1+ idx))))))))
  nil)

(defun ais-begin-fragment (sh iface)
  "Configure SH as a fragment stage from SHADE-IFACE IFACE (supports [[color(n)]])."
  (declare (type air-shader sh) (type shade-iface iface))
  (ais-reset sh +mtlb-func-fragment+)
  (setf (ash-reads-color sh) (sif-reads-color iface)
        (ash-early-z sh) (sif-early-z iface))
  (ais-set-lit-name sh "fs_main")
  (dotimes (s (shade-slots))
    (when (logbitp s (sif-in-used iface))
      (let ((kind (aref (sif-in-kind iface) s))
            (idx (aref (sif-in-index iface) s))
            (interp (aref (sif-in-interp iface) s)))
        (cond ((= kind (gfx-code shade-slot frag-coord))
               (setf (aref (ash-in-handle sh) s)
                     (ais-add-param sh +ap-frag-pos+ +aty-v4f32+ 0 interp)))
              ((= kind (gfx-code shade-slot front-facing))
               (setf (aref (ash-in-handle sh) s) (ais-add-param sh +ap-front-facing+ +aty-i1+ 0 0)))
              ((= kind (gfx-code shade-slot point-coord))
               (setf (aref (ash-in-handle sh) s) (ais-add-param sh +ap-point-coord+ +aty-v2f32+ 0 0)))
              ((= kind (gfx-code shade-slot varying))
               (setf (aref (ash-in-handle sh) s)
                     (ais-add-param sh +ap-frag-in+ +aty-v4f32+ idx interp)))))))
  (when (= (sif-reads-color iface) 1)
    (setf (ash-color-in-handle sh)
          (ais-add-param sh +ap-color-in+ +aty-v4f32+ 0 0)))
  (ais-declare-banks sh iface)
  (dotimes (u 32)
    (when (logbitp u (sif-sampler-used iface))
      (if (>= u +air-param-bank-base+)
          ;; the unit's slot would collide with a constant bank's: refuse the shader, do not bind it
          (setf (ash-failed sh) 1)
          (ais-add-texture sh iface u u))))
  (dotimes (s (shade-slots))
    (when (logbitp s (sif-out-used iface))
      (let ((kind (aref (sif-out-kind iface) s))
            (idx (aref (sif-out-index iface) s)))
        (ais-add-out sh kind idx (if (= kind (gfx-code shade-slot depth)) +aty-f32+ +aty-v4f32+)))))
  nil)

(defun ais-declare-banks (sh iface)
  "Declare the constant banks of SHADE-IFACE IFACE as kernel parameters at slots 16 and 17."
  (declare (type air-shader sh) (type shade-iface iface))
  (dotimes (b 2)
    (when (> (aref (sif-bank-size iface) b) 0)
      (setf (aref (ash-bank-handle sh) b)
            (ais-add-param sh +ap-buf-const+ +aty-ptr-v4f32-const+ (+ +air-param-bank-base+ b) 0))))
  nil)

(defun ais-begin-compute (sh)
  "Configure SH as a compute kernel stage."
  (declare (type air-shader sh))
  (ais-reset sh +mtlb-func-compute+)
  (shade-iface-reset (ash-iface sh) (gfx-code shade-stage compute))
  (ais-set-lit-name sh "cs_main")
  nil)

(defun ais-begin-compute-harness (sh)
  "Configure SH as the differential test harness: a compute kernel with an rw vec4 buffer at
   buffer(0) and the 1D thread position. Invocation g reads input slot S at vec4 64 G + S and
   writes output slot S at vec4 64 G + 32 + S of the buffer."
  (declare (type air-shader sh))
  (ais-begin-compute sh)
  (setf (ash-harness-buf sh) (ais-add-param sh +ap-buf-dev-rw+ +aty-ptr-v4f32-dev+ 0 0)
        (ash-harness-tid sh) (ais-add-param sh +ap-tid+ +aty-i32+ 0 0))
  nil)

(defun ais-harness-index (sh offset)
  "the 32-bit element index 64 * thread + OFFSET of the harness buffer, recomputed at each use
   so the value dominates from whichever basic block emits it"
  (declare (type air-shader sh) (type u32 offset))
  (let ((b (ais-binop sh +aty-i32+ +binop-mul+ (ash-harness-tid sh)
                      (ais-const-i32 sh 64))))
    (ais-binop sh +aty-i32+ +binop-add+ b (ais-const-i32 sh offset))))

(defun ais-harness-load (sh slot)
  "the vec4 input slot SLOT of the harness buffer"
  (declare (type air-shader sh) (type u32 slot))
  (ais-buffer-load sh (ash-harness-buf sh) +aty-v4f32+ +aty-ptr-v4f32-dev+
                   (ais-harness-index sh slot) 0))

(defun ais-harness-store (sh slot v)
  "store the vec4 V to output slot SLOT (buffer offset 32 + SLOT)"
  (declare (type air-shader sh) (type u32 slot v))
  (ais-buffer-store sh (ash-harness-buf sh) +aty-v4f32+ +aty-ptr-v4f32-dev+
                    (ais-harness-index sh (+ 32 slot)) v 0))

(defun ais-harness-kill (sh)
  "mark the invocation killed: output slot 63 := (1.0, 1.0, 1.0, 1.0). The caller returns."
  (declare (type air-shader sh))
  (ais-buffer-store sh (ash-harness-buf sh) +aty-v4f32+ +aty-ptr-v4f32-dev+
                    (ais-harness-index sh 63)
                    (ais-const-v4f32 sh #x3F800000 #x3F800000 #x3F800000 #x3F800000) 0)
  nil)

;;; ---- Emission helpers for AIS-FINISH ------------------------------------------------------

(defun ais-strtab-add-bytes (sh bytes start len)
  (declare (type air-shader sh) (type (simple-array (unsigned-byte 8) (64)) bytes)
           (type u32 start len))
  (let ((off (ash-strtab-len sh)))
    (when (> (+ off len) 1024)
      (setf (ash-failed sh) 1)
      (return-from ais-strtab-add-bytes 0))
    (dotimes (i len)
      (setf (aref (ash-strtab sh) (+ off i)) (aref bytes (+ start i))))
    (setf (ash-strtab-len sh) (+ off len))
    off))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun air-type-code (k)
    "the AIR type code of the declarative type keyword K"
    (ecase k
      (:void +aty-void+) (:f32 +aty-f32+) (:v4f32 +aty-v4f32+)
      (:v2f32 +aty-v2f32+) (:v3f32 +aty-v3f32+) (:i32 +aty-i32+)
      (:v4i32 +aty-v4i32+) (:v2i32 +aty-v2i32+) (:v3i32 +aty-v3i32+)
      (:ptr-i32-dev +aty-ptr-i32-dev+) (:ptr-i8-const +aty-ptr-i8-const+)
      (:i1 +aty-i1+) (:f16 +aty-f16+) (:v2f16 +aty-v2f16+)
      (:struct '*air-tex-struct-ty*) (:struct-f32 '*air-sample-struct-ty*)
      (:struct-f32-i8 '*air-compare-struct-ty*)))

  (defmacro define-air-ext-decls ()
    "generate the extern declaration tables from the intrinsic ABI data"
    (let ((specs `((,+ax-fma-f32+ "air.fma" "air.fma.f32" :f32 (:f32 :f32 :f32) :call)
                   (,+ax-fma-v4f32+ "air.fma" "air.fma.v4f32" :v4f32 (:v4f32 :v4f32 :v4f32) :call)
                   (,+ax-sqrt-f32+ "air.sqrt" "air.sqrt.f32" :f32 (:f32) :call)
                   (,+ax-rsqrt-f32+ "air.rsqrt" "air.rsqrt.f32" :f32 (:f32) :call)
                   (,+ax-exp2-f32+ "air.exp2" "air.exp2.f32" :f32 (:f32) :call)
                   (,+ax-log2-f32+ "air.log2" "air.log2.f32" :f32 (:f32) :call)
                   (,+ax-sin-f32+ "air.sin" "air.sin.f32" :f32 (:f32) :call)
                   (,+ax-cos-f32+ "air.cos" "air.cos.f32" :f32 (:f32) :call)
                   (,+ax-pow-f32+ "air.pow" "air.pow.f32" :f32 (:f32 :f32) :call)
                   (,+ax-fabs-f32+ "air.fabs" "air.fabs.f32" :f32 (:f32) :call)
                   (,+ax-fmin-f32+ "air.fmin" "air.fmin.f32" :f32 (:f32 :f32) :call)
                   (,+ax-fmax-f32+ "air.fmax" "air.fmax.f32" :f32 (:f32 :f32) :call)
                   (,+ax-dfdx-v4f32+ "air.dfdx" "air.dfdx.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-dfdy-v4f32+ "air.dfdy" "air.dfdy.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-wg-barrier+ "air.wg.barrier" "air.wg.barrier" :void (:i32 :i32 :i32) :barrier)
                   (,+ax-sg-barrier+ "air.simdgroup.barrier" "air.simdgroup.barrier" :void (:i32 :i32 :i32) :barrier)
                   (,+ax-discard+ "air.discard_fragment" "air.discard_fragment" :void () :call)
                   (,+ax-get-read-sampler+ "air.get_read_sampler" "air.get_read_sampler" :ptr-i8-const () :call)
                   (,+ax-read-tex2d-u+ "air.read_texture_2d" "air.read_texture_2d.u.v4i32" :struct (:ptr-i32-dev :ptr-i8-const :v2i32 :v2i32 :i32 :i32) :call)
                   (,+ax-write-tex2d-u+ "air.write_texture_2d" "air.write_texture_2d.u.v4i32" :void (:ptr-i32-dev :v2i32 :v4i32 :i32 :i32) :call)
                   (,+ax-floor-f32+ "air.floor" "air.floor.f32" :f32 (:f32) :call)
                   (,+ax-ceil-f32+ "air.ceil" "air.ceil.f32" :f32 (:f32) :call)
                   (,+ax-trunc-f32+ "air.trunc" "air.trunc.f32" :f32 (:f32) :call)
                   (,+ax-rint-f32+ "air.rint" "air.rint.f32" :f32 (:f32) :call)
                   (,+ax-exp-f32+ "air.exp" "air.exp.f32" :f32 (:f32) :call)
                   (,+ax-log-f32+ "air.log" "air.log.f32" :f32 (:f32) :call)
                   (,+ax-clz-i32+ "air.clz" "air.clz.i32" :i32 (:i32 :i1) :call)
                   (,+ax-ctz-i32+ "air.ctz" "air.ctz.i32" :i32 (:i32 :i1) :call)
                   (,+ax-popcount-i32+ "air.popcount" "air.popcount.i32" :i32 (:i32) :call)
                   (,+ax-reverse-bits-i32+ "air.reverse_bits" "air.reverse_bits.i32" :i32 (:i32) :call)
                   (,+ax-gather-tex2d+ "air.gather_texture_2d" "air.gather_texture_2d.v4f32" :struct-f32 (:ptr-i32-dev :ptr-i8-const :v2f32 :i1 :v2i32 :i32 :i32) :call)
                   (,+ax-sample-compare2d+ "air.sample_compare_depth_2d" "air.sample_compare_depth_2d.f32" :struct-f32-i8 (:ptr-i32-dev :ptr-i8-const :i32 :v2f32 :f32 :i1 :v2i32 :i1 :f32 :f32 :i32) :call)
                   (,+ax-sample1d+ "air.sample_texture_1d" "air.sample_texture_1d.v4f32" :v4f32 (:ptr-i32-dev :ptr-i8-const :f32) :call)
                   (,+ax-sample2d-v4f32+ "air.sample_texture_2d" "air.sample_texture_2d.v4f32" :struct-f32 (:ptr-i32-dev :ptr-i8-const :v2f32 :i1 :v2i32 :i1 :f32 :f32 :i32) :call)
                   (,+ax-sample2d-bias+ "air.sample_texture_2d_bias" "air.sample_texture_2d_bias.v4f32" :v4f32 (:ptr-i32-dev :ptr-i8-const :v2f32 :f32) :call)
                   (,+ax-sample2d-grad+ "air.sample_texture_2d_grad" "air.sample_texture_2d_grad.v4f32" :struct-f32 (:ptr-i32-dev :ptr-i8-const :v2f32 :v2f32 :v2f32 :f32 :i1 :v2i32 :i32) :call)
                   (,+ax-sample2d-lod+ "air.sample_texture_2d_lod" "air.sample_texture_2d_lod.v4f32" :v4f32 (:ptr-i32-dev :ptr-i8-const :v2f32 :f32) :call)
                   (,+ax-sample3d+ "air.sample_texture_3d" "air.sample_texture_3d.v4f32" :struct-f32 (:ptr-i32-dev :ptr-i8-const :v3f32 :i1 :v3i32 :i1 :f32 :f32 :i32) :call)
                   (,+ax-sample-cube+ "air.sample_texture_cube" "air.sample_texture_cube.v4f32" :struct-f32 (:ptr-i32-dev :ptr-i8-const :v3f32 :i1 :f32 :f32 :i32) :call)
                   (,+ax-sqrt-v4f32+ "air.sqrt" "air.sqrt.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-rsqrt-v4f32+ "air.rsqrt" "air.rsqrt.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-exp2-v4f32+ "air.exp2" "air.exp2.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-log2-v4f32+ "air.log2" "air.log2.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-sin-v4f32+ "air.sin" "air.sin.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-cos-v4f32+ "air.cos" "air.cos.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-pow-v4f32+ "air.pow" "air.pow.v4f32" :v4f32 (:v4f32 :v4f32) :call)
                   (,+ax-fabs-v4f32+ "air.fabs" "air.fabs.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-fmin-v4f32+ "air.fmin" "air.fmin.v4f32" :v4f32 (:v4f32 :v4f32) :call)
                   (,+ax-fmax-v4f32+ "air.fmax" "air.fmax.v4f32" :v4f32 (:v4f32 :v4f32) :call)
                   (,+ax-floor-v4f32+ "air.floor" "air.floor.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-ceil-v4f32+ "air.ceil" "air.ceil.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-trunc-v4f32+ "air.trunc" "air.trunc.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-rint-v4f32+ "air.rint" "air.rint.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-exp-v4f32+ "air.exp" "air.exp.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-log-v4f32+ "air.log" "air.log.v4f32" :v4f32 (:v4f32) :call)
                   (,+ax-clz-v4i32+ "air.clz" "air.clz.v4i32" :v4i32 (:v4i32 :i1) :call)
                   (,+ax-ctz-v4i32+ "air.ctz" "air.ctz.v4i32" :v4i32 (:v4i32 :i1) :call)
                   (,+ax-popcount-v4i32+ "air.popcount" "air.popcount.v4i32" :v4i32 (:v4i32) :call)
                   (,+ax-reverse-bits-v4i32+ "air.reverse_bits" "air.reverse_bits.v4i32" :v4i32 (:v4i32) :call)
                   (,+ax-sample-compare-cube+ "air.sample_compare_depth_cube" "air.sample_compare_depth_cube.f32" :struct-f32-i8 (:ptr-i32-dev :ptr-i8-const :i32 :v3f32 :f32 :i1 :f32 :f32 :i32) :call)
                   (,+ax-sample-compare-2d-grad+ "air.sample_compare_depth_2d_grad" "air.sample_compare_depth_2d_grad.f32" :struct-f32-i8 (:ptr-i32-dev :ptr-i8-const :i32 :v2f32 :f32 :v2f32 :v2f32 :f32 :i1 :v2i32 :i32) :call)
                   (,+ax-sample-compare-cube-grad+ "air.sample_compare_depth_cube_grad" "air.sample_compare_depth_cube_grad.f32" :struct-f32-i8 (:ptr-i32-dev :ptr-i8-const :i32 :v3f32 :f32 :v3f32 :v3f32 :f32 :i32) :call)
                   (,+ax-sample-cube-grad+ "air.sample_texture_cube_grad" "air.sample_texture_cube_grad.v4f32" :struct-f32 (:ptr-i32-dev :ptr-i8-const :v3f32 :v3f32 :v3f32 :f32 :i32) :call)
                   (,+ax-sample3d-grad+ "air.sample_texture_3d_grad" "air.sample_texture_3d_grad.v4f32" :struct-f32 (:ptr-i32-dev :ptr-i8-const :v3f32 :v3f32 :v3f32 :f32 :i1 :v3i32 :i32) :call)
                   (,+ax-width-2d+ "air.get_width_texture_2d" "air.get_width_texture_2d" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-height-2d+ "air.get_height_texture_2d" "air.get_height_texture_2d" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-width-3d+ "air.get_width_texture_3d" "air.get_width_texture_3d" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-height-3d+ "air.get_height_texture_3d" "air.get_height_texture_3d" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-depth-3d+ "air.get_depth_texture_3d" "air.get_depth_texture_3d" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-width-depth2d+ "air.get_width_depth_2d" "air.get_width_depth_2d" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-height-depth2d+ "air.get_height_depth_2d" "air.get_height_depth_2d" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-dfdx-f32+ "air.dfdx" "air.dfdx.f32" :f32 (:f32) :call)
                   (,+ax-dfdy-f32+ "air.dfdy" "air.dfdy.f32" :f32 (:f32) :call)
                   ;; pointer, value, memory order, scope, access flags, volatile ([AIRSPEC], measured)
                   (,+ax-atomic-add+ "air.atomic.global.add.u" "air.atomic.global.add.u.i32" :i32 (:ptr-i32-dev :i32 :i32 :i32 :i32 :i1) :own)
                   (,+ax-atomic-and+ "air.atomic.global.and.u" "air.atomic.global.and.u.i32" :i32 (:ptr-i32-dev :i32 :i32 :i32 :i32 :i1) :own)
                   (,+ax-atomic-or+ "air.atomic.global.or.u" "air.atomic.global.or.u.i32" :i32 (:ptr-i32-dev :i32 :i32 :i32 :i32 :i1) :own)
                   (,+ax-sample2d-array+ "air.sample_texture_2d_array" "air.sample_texture_2d_array.v4f32" :struct-f32 (:ptr-i32-dev :ptr-i8-const :v2f32 :i32 :i1 :v2i32 :i1 :f32 :f32 :i32) :call)
                   (,+ax-sample-compare2d-array+ "air.sample_compare_depth_2d_array" "air.sample_compare_depth_2d_array.f32" :struct-f32-i8 (:ptr-i32-dev :ptr-i8-const :i32 :v2f32 :i32 :f32 :i1 :v2i32 :i1 :f32 :f32 :i32) :call)
                   (,+ax-width-2d-array+ "air.get_width_texture_2d_array" "air.get_width_texture_2d_array" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-height-2d-array+ "air.get_height_texture_2d_array" "air.get_height_texture_2d_array" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-array-size-2d-array+ "air.get_array_size_texture_2d_array" "air.get_array_size_texture_2d_array" :i32 (:ptr-i32-dev) :query)
                   (,+ax-width-depth2d-array+ "air.get_width_depth_2d_array" "air.get_width_depth_2d_array" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-height-depth2d-array+ "air.get_height_depth_2d_array" "air.get_height_depth_2d_array" :i32 (:ptr-i32-dev :i32) :query)
                   (,+ax-array-size-depth2d-array+ "air.get_array_size_depth_2d_array" "air.get_array_size_depth_2d_array" :i32 (:ptr-i32-dev) :query)))
          (names nil) (ret-cases nil) (np-cases nil) (param-cases nil) (emit-ops nil))
      (dolist (s specs)
        (destructuring-bind (id op name ret params class) s
          (push (cons id name) names)
          (push `(,id ,(air-type-code ret)) ret-cases)
          (push `(,id ,(length params)) np-cases)
          (let ((i 0))
            (push `(,id (case k ,@(mapcar (lambda (p) (prog1 `(,i ,(air-type-code p)) (incf i))) params)
                               (otherwise 0)))
                  param-cases))
          (when (or (eq class :barrier) (and (eq class :call) (member ret '(:f32 :v4f32 :i32 :v4i32))))
            (push `(,op ,class ,id) emit-ops))))
      `(progn
         ;; the names one after another, and where each begins, by its number: a CASE that writes each letter of
         ;; each name is past the jumps of ECL's bytecode
         ,@(let ((text "") (at (list 0)))
             (dotimes (id (+ (ais-max-externs) 1))
               (setq text (concatenate 'string text (or (cdr (assoc id names)) "air.unknown")))
               (push (length text) at))
             `((declaim (type (simple-array (unsigned-byte 8) (,(length text))) *air-ext-names*)
                        (type (simple-array (unsigned-byte 16) (,(length at))) *air-ext-name-at*))
               (defparameter *air-ext-names*
                 (make-array ,(length text) :element-type '(unsigned-byte 8) :initial-contents ',(map 'list #'char-code text)))
               (defparameter *air-ext-name-at*
                 (make-array ,(length at) :element-type '(unsigned-byte 16) :initial-contents ',(reverse at)))))
         (defun ais-ext-add-name (sh ext-id)
           "put the name of the intrinsic EXT-ID in SH's string table -> its length; 0 and a failed shader when it is full"
           (declare (type air-shader sh) (type u8 ext-id))
           (let* ((at (aref *air-ext-name-at* ext-id)) (n (- (aref *air-ext-name-at* (1+ ext-id)) at))
                  (off (ash-strtab-len sh)))
             (declare (type u32 at n off))
             (when (> (+ off n) 1024)
               (setf (ash-failed sh) 1)
               (return-from ais-ext-add-name 0))
             (dotimes (i n) (setf (aref (ash-strtab sh) (+ off i)) (aref *air-ext-names* (+ at i))))
             (setf (ash-strtab-len sh) (+ off n))
             n))
         (defun ais-ext-ret (ext-id)
           (declare (type u8 ext-id))
           (case ext-id ,@(nreverse ret-cases) (otherwise +aty-void+)))
         (defun ais-ext-np (ext-id)
           (declare (type u8 ext-id))
           (case ext-id ,@(nreverse np-cases) (otherwise 0)))
         (defun ais-ext-param-ty (ext-id k)
           (declare (type u8 ext-id) (type u32 k))
           (case ext-id ,@(nreverse param-cases) (otherwise 0)))
         (defparameter *air-intr-emit-ops* ',(nreverse emit-ops)))))
  (define-air-ext-decls))

(defun ais-emit-base-types (bc extra-count xtypes clip-n)
  "Emit the fixed base types 0..21, the first XTYPES of the asked ones (the last an array of CLIP-N floats), and
   EXTRA-COUNT slots for them and the function/struct types."
  (declare (type air-bc bc) (type u32 extra-count xtypes clip-n))
  (ab-unabbrev1 bc +ty-code-numentry+ (+ +aty-base-count+ extra-count))
  (ab-unabbrev0 bc +ty-code-void+)                       ; 0
  (ab-unabbrev0 bc +ty-code-float+)                      ; 1
  (ab-unabbrev2 bc +ty-code-vector+ 4 +aty-f32+)         ; 2: v4f32
  (ab-unabbrev2 bc +ty-code-vector+ 2 +aty-f32+)         ; 3: v2f32
  (ab-unabbrev2 bc +ty-code-vector+ 3 +aty-f32+)         ; 4: v3f32
  (ab-unabbrev1 bc +ty-code-integer+ 32)                 ; 5: i32
  (ab-unabbrev1 bc +ty-code-integer+ 64)                 ; 6: i64
  (ab-unabbrev1 bc +ty-code-integer+ 8)                  ; 7: i8
  (ab-unabbrev1 bc +ty-code-integer+ 1)                  ; 8: i1
  (ab-unabbrev0 bc +ty-code-half+)                       ; 9: half (f16)
  (ab-unabbrev2 bc +ty-code-vector+ 4 +aty-i32+)         ; 10: v4i32
  (ab-unabbrev2 bc +ty-code-vector+ 2 +aty-i32+)         ; 11: v2i32
  (ab-unabbrev2 bc +ty-code-vector+ 4 +aty-i1+)          ; 12: v4i1
  (ab-unabbrev2 bc +ty-code-pointer+ +aty-f32+ +air-addr-device+)     ; 13
  (ab-unabbrev2 bc +ty-code-pointer+ +aty-v4f32+ +air-addr-device+)   ; 14
  (ab-unabbrev2 bc +ty-code-pointer+ +aty-v4f32+ +air-addr-constant+) ; 15
  (ab-unabbrev2 bc +ty-code-pointer+ +aty-f16+ +air-addr-device+)     ; 16
  (ab-unabbrev2 bc +ty-code-pointer+ +aty-i32+ +air-addr-device+)     ; 17
  (ab-unabbrev2 bc +ty-code-pointer+ +aty-i8+ +air-addr-device+)      ; 18
  (ab-unabbrev2 bc +ty-code-pointer+ +aty-i8+ +air-addr-constant+)    ; 19
  (ab-unabbrev0 bc +ty-code-metadata+)                   ; 20
  (ab-unabbrev2 bc +ty-code-pointer+ +aty-i32+ 0)        ; 21: i32* in the private address space
  (when (>= xtypes 1) (ab-unabbrev2 bc +ty-code-vector+ 2 +aty-f16+))           ; 22: v2f16
  (when (>= xtypes 2) (ab-unabbrev2 bc +ty-code-vector+ 3 +aty-i32+))           ; 23: v3i32
  (when (>= xtypes 3) (ab-unabbrev2 bc +ty-code-array+ (max 1 clip-n) +aty-f32+)) ; 24: [N x float]
  nil)

(defun ais-emit-paramattrs (bc strict)
  (declare (type air-bc bc) (type u1 strict))
  ;; PARAMATTR_GROUP_BLOCK_ID (10)
  (let ((pag (ab-enter-subblock bc +blk-paramattr-group+ 3)))
    ;; Group 1, fn index #xFFFFFFFF, string attributes (3=key only, 4=key+val)
    (if (= strict 1)
        (progn
          ;; "no-builtins" (13) + "no-trapping-math"="true" (23) -> 2 + 13 + 23 = 38
          (ab-unabbrev-start bc +pag-code-entry+ 38)
          (ab-unabbrev-arg bc 1)
          (ab-unabbrev-arg bc #xFFFFFFFF)
          (ab-unabbrev-arg bc 3)
          (ab-unabbrev-arg bc 110) (ab-unabbrev-arg bc 111) (ab-unabbrev-arg bc 45)
          (ab-unabbrev-arg bc 98) (ab-unabbrev-arg bc 117) (ab-unabbrev-arg bc 105)
          (ab-unabbrev-arg bc 108) (ab-unabbrev-arg bc 116) (ab-unabbrev-arg bc 105)
          (ab-unabbrev-arg bc 110) (ab-unabbrev-arg bc 115) (ab-unabbrev-arg bc 0)
          (ab-unabbrev-arg bc 4)
          (ab-unabbrev-arg bc 110) (ab-unabbrev-arg bc 111) (ab-unabbrev-arg bc 45)
          (ab-unabbrev-arg bc 116) (ab-unabbrev-arg bc 114) (ab-unabbrev-arg bc 97)
          (ab-unabbrev-arg bc 112) (ab-unabbrev-arg bc 112) (ab-unabbrev-arg bc 105)
          (ab-unabbrev-arg bc 110) (ab-unabbrev-arg bc 103) (ab-unabbrev-arg bc 45)
          (ab-unabbrev-arg bc 109) (ab-unabbrev-arg bc 97) (ab-unabbrev-arg bc 116)
          (ab-unabbrev-arg bc 104) (ab-unabbrev-arg bc 0)
          (ab-unabbrev-arg bc 116) (ab-unabbrev-arg bc 114) (ab-unabbrev-arg bc 117)
          (ab-unabbrev-arg bc 101) (ab-unabbrev-arg bc 0))
        (progn
          ;; "unsafe-fp-math"="true" (21)
          (ab-unabbrev-start bc +pag-code-entry+ 23)
          (ab-unabbrev-arg bc 1)
          (ab-unabbrev-arg bc #xFFFFFFFF)
          (ab-unabbrev-arg bc 4)
          (ab-unabbrev-arg bc 117) (ab-unabbrev-arg bc 110) (ab-unabbrev-arg bc 115)
          (ab-unabbrev-arg bc 97) (ab-unabbrev-arg bc 102) (ab-unabbrev-arg bc 101)
          (ab-unabbrev-arg bc 45) (ab-unabbrev-arg bc 102) (ab-unabbrev-arg bc 112)
          (ab-unabbrev-arg bc 45) (ab-unabbrev-arg bc 109) (ab-unabbrev-arg bc 97)
          (ab-unabbrev-arg bc 116) (ab-unabbrev-arg bc 104) (ab-unabbrev-arg bc 0)
          (ab-unabbrev-arg bc 116) (ab-unabbrev-arg bc 114) (ab-unabbrev-arg bc 117)
          (ab-unabbrev-arg bc 101) (ab-unabbrev-arg bc 0)))
    (ab-exit-block bc pag 3))
  ;; PARAMATTR_BLOCK (9)
  (let ((pa (ab-enter-subblock bc +blk-paramattr+ 3)))
    (ab-unabbrev1 bc +pa-code-entry+ 1)
    (ab-exit-block bc pa 3))
  nil)

(defun ais-md-str (sh s-kind)
  "Emit a metadata string by S-KIND into (ASH-BC SH); returns 1-based MD index."
  (declare (type air-shader sh) (type u8 s-kind))
  (let ((bc (ash-bc sh)))
    (case s-kind
      (0  (ab-unabbrev-lit bc +md-code-string-old+ "air.buffer"))
      (1  (ab-unabbrev-lit bc +md-code-string-old+ "air.location_index"))
      (2  (ab-unabbrev-lit bc +md-code-string-old+ "air.read"))
      (3  (ab-unabbrev-lit bc +md-code-string-old+ "air.read_write"))
      (4  (ab-unabbrev-lit bc +md-code-string-old+ "air.address_space"))
      (5  (ab-unabbrev-lit bc +md-code-string-old+ "air.arg_type_size"))
      (6  (ab-unabbrev-lit bc +md-code-string-old+ "air.arg_type_align_size"))
      (7  (ab-unabbrev-lit bc +md-code-string-old+ "air.arg_type_name"))
      (8  (ab-unabbrev-lit bc +md-code-string-old+ "float"))
      (9  (ab-unabbrev-lit bc +md-code-string-old+ "float4"))
      (10 (ab-unabbrev-lit bc +md-code-string-old+ "uint"))
      (11 (ab-unabbrev-lit bc +md-code-string-old+ "half"))
      (12 (ab-unabbrev-lit bc +md-code-string-old+ "air.arg_name"))
      (13 (ab-unabbrev-lit bc +md-code-string-old+ "arg"))
      (14 (ab-unabbrev-lit bc +md-code-string-old+ "air.thread_position_in_grid"))
      (15 (ab-unabbrev-lit bc +md-code-string-old+ "air.vertex_input"))
      (16 (ab-unabbrev-lit bc +md-code-string-old+ "air.position"))
      (17 (ab-unabbrev-lit bc +md-code-string-old+ "air.invariant"))
      (18 (ab-unabbrev-lit bc +md-code-string-old+ "air.vertex_output"))
      (19 (ab-unabbrev-lit bc +md-code-string-old+ "air.fragment_input"))
      (20 (ab-unabbrev-lit bc +md-code-string-old+ "air.render_target"))
      (21 (ab-unabbrev-lit bc +md-code-string-old+ "air.center"))
      (22 (ab-unabbrev-lit bc +md-code-string-old+ "air.perspective"))
      (23 (ab-unabbrev-lit bc +md-code-string-old+ "air.no_perspective"))
      (24 (ab-unabbrev-lit bc +md-code-string-old+ "air.flat"))
      (25 (ab-unabbrev-lit bc +md-code-string-old+ "air.compile.denorms_disable"))
      (26 (ab-unabbrev-lit bc +md-code-string-old+ "air.compile.fast_math_disable"))
      (27 (ab-unabbrev-lit bc +md-code-string-old+ "air.compile.fast_math_enable"))
      (28 (ab-unabbrev-lit bc +md-code-string-old+ "air.compile.framebuffer_fetch_enable"))
      (29 (ab-unabbrev-lit bc +md-code-string-old+ "air.compile.framebuffer_fetch_disable"))
      (30 (ab-unabbrev-lit bc +md-code-string-old+ "Metal"))
      (31 (ab-unabbrev-lit bc +md-code-string-old+ "air.depth"))
      (32 (ab-unabbrev-lit bc +md-code-string-old+ "air.vertex_id"))
      (33 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn0)"))
      (34 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn1)"))
      (35 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn2)"))
      (36 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn3)"))
      (37 (ab-unabbrev-lit bc +md-code-string-old+ "air.arg_unused"))
      (38 (ab-unabbrev-lit bc +md-code-string-old+ "air.texture"))
      (39 (ab-unabbrev-lit bc +md-code-string-old+ "texture2d<uint, read>"))
      (40 (ab-unabbrev-lit bc +md-code-string-old+ "texture2d<uint, read_write>"))
      (41 (ab-unabbrev-lit bc +md-code-string-old+ "uint2"))
      (42 (ab-unabbrev-lit bc +md-code-string-old+ "air.sampler"))
      (43 (ab-unabbrev-lit bc +md-code-string-old+ "sampler"))
      (44 (ab-unabbrev-lit bc +md-code-string-old+ "air.sample"))
      (45 (ab-unabbrev-lit bc +md-code-string-old+ "texture2d<float, sample>"))
      (46 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn4)"))
      (47 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn5)"))
      (48 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn6)"))
      (49 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn7)"))
      (50 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn8)"))
      (51 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn9)"))
      (52 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn10)"))
      (53 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn11)"))
      (54 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn12)"))
      (55 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn13)"))
      (56 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn14)"))
      (57 (ab-unabbrev-lit bc +md-code-string-old+ "user(locn15)"))
      (58 (ab-unabbrev-lit bc +md-code-string-old+ "air.source_file_name"))
      (59 (ab-unabbrev-lit bc +md-code-string-old+ "xspe.air"))
      (60 (ab-unabbrev-lit bc +md-code-string-old+ "texture3d<float, sample>"))
      (61 (ab-unabbrev-lit bc +md-code-string-old+ "texturecube<float, sample>"))
      (62 (ab-unabbrev-lit bc +md-code-string-old+ "depth2d<float, sample>"))
      (63 (ab-unabbrev-lit bc +md-code-string-old+ "depthcube<float, sample>"))
      (64 (ab-unabbrev-lit bc +md-code-string-old+ "uint4"))
      (65 (ab-unabbrev-lit bc +md-code-string-old+ "int4"))
      (66 (ab-unabbrev-lit bc +md-code-string-old+ "air.point_size"))
      (67 (ab-unabbrev-lit bc +md-code-string-old+ "air.clip_distance"))
      (68 (ab-unabbrev-lit bc +md-code-string-old+ "air.clip_distance_array_size"))
      (69 (ab-unabbrev-lit bc +md-code-string-old+ "air.front_facing"))
      (70 (ab-unabbrev-lit bc +md-code-string-old+ "bool"))
      (71 (ab-unabbrev-lit bc +md-code-string-old+ "air.point_coord"))
      (72 (ab-unabbrev-lit bc +md-code-string-old+ "float2"))
      (73 (ab-unabbrev-lit bc +md-code-string-old+ "air.depth_qualifier"))
      (74 (ab-unabbrev-lit bc +md-code-string-old+ "air.any"))
      (75 (ab-unabbrev-lit bc +md-code-string-old+ "air.early_fragment_tests"))
      (76 (ab-unabbrev-lit bc +md-code-string-old+ "air.threadgroup_position_in_grid"))
      (77 (ab-unabbrev-lit bc +md-code-string-old+ "air.thread_position_in_threadgroup"))
      (78 (ab-unabbrev-lit bc +md-code-string-old+ "uint3"))
      (79 (ab-unabbrev-lit bc +md-code-string-old+ "texture2d_array<float, sample>"))
      (80 (ab-unabbrev-lit bc +md-code-string-old+ "depth2d_array<float, sample>")))
    (setf (ash-md-idx sh) (+ (ash-md-idx sh) 1))
    (ash-md-idx sh)))

(defun ais-md-loc (sh loc)
  "Emit user(locnLOC) for a varying location 0..15 into (ASH-BC SH); returns its MD index."
  (declare (type air-shader sh) (type u16 loc))
  (if (< loc 4) (ais-md-str sh (+ 33 loc)) (ais-md-str sh (+ 46 (- loc 4)))))

(defun ais-md-node (sh arr count)
  (declare (type air-shader sh) (type (simple-array (unsigned-byte 32) (64)) arr) (type u32 count))
  (ab-unabbrev-arr (ash-bc sh) +md-code-node+ arr 0 count)
  (setf (ash-md-idx sh) (+ (ash-md-idx sh) 1))
  (ash-md-idx sh))

(defun ais-md-val (sh ty val)
  (declare (type air-shader sh) (type u32 ty val))
  (ab-unabbrev2 (ash-bc sh) +md-code-value+ ty val)
  (setf (ash-md-idx sh) (+ (ash-md-idx sh) 1))
  (ash-md-idx sh))

(defun ais-emit-metadata-clean (sh entry-ptr-ty entry-fn-val md-const-start)
  "Emit METADATA_BLOCK (15) cleanly and exit subblock."
  (declare (type air-shader sh) (type u32 entry-ptr-ty entry-fn-val md-const-start))
  (let* ((bc (ash-bc sh))
         (md (ab-enter-subblock bc +blk-metadata+ 4)))
    (setf (ash-md-idx sh) 0)
    (let ((s-buf (ais-md-str sh 0)) (s-loc (ais-md-str sh 1))
          (s-ro (ais-md-str sh 2)) (s-rw (ais-md-str sh 3))
          (s-as (ais-md-str sh 4)) (s-sz (ais-md-str sh 5))
          (s-al (ais-md-str sh 6)) (s-tn (ais-md-str sh 7))
          (s-f32 (ais-md-str sh 8)) (s-f4 (ais-md-str sh 9))
          (s-u32 (ais-md-str sh 10)) (s-f16 (ais-md-str sh 11))
          (s-an (ais-md-str sh 12)) (s-arg (ais-md-str sh 13))
          (s-tid (ais-md-str sh 14)) (s-vin (ais-md-str sh 15))
          (s-pos (ais-md-str sh 16)) (s-inv (ais-md-str sh 17))
          (s-vout (ais-md-str sh 18)) (s-fin (ais-md-str sh 19))
          (s-rt (ais-md-str sh 20)) (s-ctr (ais-md-str sh 21))
          (s-persp (ais-md-str sh 22)) (s-nopersp (ais-md-str sh 23))
          (s-flat (ais-md-str sh 24)) (s-dend (ais-md-str sh 25))
          (s-fmd (ais-md-str sh 26)) (s-fme (ais-md-str sh 27))
          (s-fbe (ais-md-str sh 28)) (s-fbd (ais-md-str sh 29))
          (s-mtl (ais-md-str sh 30)) (s-dep (ais-md-str sh 31))
          (s-vid (ais-md-str sh 32))
          (s-u32x2 (ais-md-str sh 41)))
      (let ((m-fn (ais-md-val sh entry-ptr-ty entry-fn-val))
            (c0 (ais-md-val sh +aty-i32+ md-const-start))
            (c1 (ais-md-val sh +aty-i32+ (1+ md-const-start)))
            (c2 (ais-md-val sh +aty-i32+ (+ md-const-start 2)))
            (c3 (ais-md-val sh +aty-i32+ (+ md-const-start 3)))
            (c4 (ais-md-val sh +aty-i32+ (+ md-const-start 4)))
            (c8 (ais-md-val sh +aty-i32+ (+ md-const-start 8)))
            (c9 (ais-md-val sh +aty-i32+ (+ md-const-start 9)))
            (c16 (ais-md-val sh +aty-i32+ (+ md-const-start 16)))
            (sc (ash-scratch sh))
            (out-md-ids (ash-out-md-ids sh))
            (in-md-ids (ash-in-md-ids sh)))
        (declare (ignore c8))
        (dotimes (i 16) (setf (aref out-md-ids i) 0))
        (dotimes (i 64) (setf (aref in-md-ids i) 0))
        (let ((m-empty (ais-md-node sh sc 0))
              (nout (ash-out-n sh))
              (nin (ash-param-n sh)))
          (dotimes (i nout)
            (let ((ok (aref (ash-out-kind sh) i))
                  (oi (aref (ash-out-idx sh) i)))
              (cond
                ((= ok (gfx-code shade-slot position))
                 (if (= (ash-invariant-pos sh) 1)
                     (progn
                       (setf (aref sc 0) s-pos (aref sc 1) s-inv (aref sc 2) s-tn
                             (aref sc 3) s-f4 (aref sc 4) s-an (aref sc 5) s-arg)
                       (setf (aref out-md-ids i) (ais-md-node sh sc 6)))
                     (progn
                       (setf (aref sc 0) s-pos (aref sc 1) s-tn (aref sc 2) s-f4
                             (aref sc 3) s-an (aref sc 4) s-arg)
                       (setf (aref out-md-ids i) (ais-md-node sh sc 5)))))
                ((= ok (gfx-code shade-slot varying))
                 (let ((sl (ais-md-loc sh oi)))
                   (setf (aref sc 0) s-vout (aref sc 1) sl (aref sc 2) s-tn
                         (aref sc 3) s-f4 (aref sc 4) s-an (aref sc 5) s-arg)
                   (setf (aref out-md-ids i) (ais-md-node sh sc 6))))
                ((= ok (gfx-code shade-slot color))
                 (setf (aref sc 0) s-rt (aref sc 1) (case oi (0 c0) (1 c1) (2 c2) (t c3))
                       (aref sc 2) c0 (aref sc 3) s-tn
                       (aref sc 4) (cond ((/= (aref (ash-out-ty sh) i) +aty-v4i32+) s-f4)
                                         ((logbitp i (ash-out-sint sh)) (ais-md-str sh 65))
                                         (t (ais-md-str sh 64))))
                 (setf (aref out-md-ids i) (ais-md-node sh sc 5)))
                ((= ok (gfx-code shade-slot depth))
                 (let ((dq (ais-md-str sh 73)) (any (ais-md-str sh 74)))
                   (setf (aref sc 0) s-dep (aref sc 1) dq (aref sc 2) any (aref sc 3) s-tn (aref sc 4) s-f32)
                   (setf (aref out-md-ids i) (ais-md-node sh sc 5))))
                ((= ok (gfx-code shade-slot point-size))
                 (let ((ps (ais-md-str sh 66)))
                   (setf (aref sc 0) ps (aref sc 1) s-tn (aref sc 2) s-f32 (aref sc 3) s-an (aref sc 4) s-arg)
                   (setf (aref out-md-ids i) (ais-md-node sh sc 5))))
                ((= ok (gfx-code shade-slot clip-distance))
                 (let ((cd (ais-md-str sh 67)) (sz (ais-md-str sh 68))
                       (n (ais-md-val sh +aty-i32+ (+ md-const-start (ash-clip-n sh)))))
                   (setf (aref sc 0) cd (aref sc 1) sz (aref sc 2) n (aref sc 3) s-tn (aref sc 4) s-f32
                         (aref sc 5) s-an (aref sc 6) s-arg)
                   (setf (aref out-md-ids i) (ais-md-node sh sc 7))))
                (t (setf (aref out-md-ids i) m-empty)))))
          (dotimes (i nin)
            (let* ((pk (aref (ash-param-kind sh) i))
                   (pty (aref (ash-param-ty sh) i))
                   (pslot (aref (ash-param-slot sh) i))
                   (pinterp (aref (ash-param-interp sh) i))
                   (ci (ais-md-val sh +aty-i32+ (+ md-const-start i)))
                   (cloc (ais-md-val sh +aty-i32+ (+ md-const-start pslot))))
              (cond
                ((= pk +ap-vertex-in+)
                 (setf (aref sc 0) ci (aref sc 1) s-vin (aref sc 2) s-loc
                       (aref sc 3) cloc (aref sc 4) c1 (aref sc 5) s-tn
                       (aref sc 6) s-f4 (aref sc 7) s-an (aref sc 8) s-arg)
                 (setf (aref in-md-ids i) (ais-md-node sh sc 9)))
                ((= pk +ap-frag-pos+)
                 (setf (aref sc 0) ci (aref sc 1) s-pos (aref sc 2) s-ctr
                       (aref sc 3) s-nopersp (aref sc 4) s-tn (aref sc 5) s-f4
                       (aref sc 6) s-an (aref sc 7) s-arg)
                 (setf (aref in-md-ids i) (ais-md-node sh sc 8)))
                ((= pk +ap-frag-in+)
                 (let ((sl (ais-md-loc sh pslot))
                       (im (cond ((= pinterp (gfx-code shade-interp flat)) s-flat)
                                 ((= pinterp (gfx-code shade-interp noperspective)) s-nopersp)
                                 (t s-persp))))
                   (setf (aref sc 0) ci (aref sc 1) s-fin (aref sc 2) sl
                         (aref sc 3) s-ctr (aref sc 4) im (aref sc 5) s-tn
                         (aref sc 6) s-f4 (aref sc 7) s-an (aref sc 8) s-arg)
                   (setf (aref in-md-ids i) (ais-md-node sh sc 9))))
                ((= pk +ap-color-in+)
                 (setf (aref sc 0) ci (aref sc 1) s-rt (aref sc 2) cloc
                       (aref sc 3) s-tn (aref sc 4) s-f4 (aref sc 5) s-an (aref sc 6) s-arg)
                 (setf (aref in-md-ids i) (ais-md-node sh sc 7)))
                ((or (= pk +ap-buf-dev-ro+) (= pk +ap-buf-dev-rw+) (= pk +ap-buf-const+))
                 (let ((rw (if (= pk +ap-buf-dev-rw+) s-rw s-ro))
                       (as (if (= pk +ap-buf-const+) c2 c1))
                       (esz (if (or (= pty +aty-ptr-v4f32-dev+) (= pty +aty-ptr-v4f32-const+)) c16 c4))
                       (tn (cond ((or (= pty +aty-ptr-v4f32-dev+) (= pty +aty-ptr-v4f32-const+)) s-f4)
                                 ((= pty +aty-ptr-f16-dev+) s-f16)
                                 ((= pty +aty-ptr-i32-dev+) s-u32)
                                 (t s-f32))))
                   (setf (aref sc 0) ci (aref sc 1) s-buf (aref sc 2) s-loc
                         (aref sc 3) cloc (aref sc 4) c1 (aref sc 5) rw
                         (aref sc 6) s-as (aref sc 7) as (aref sc 8) s-sz
                         (aref sc 9) esz (aref sc 10) s-al (aref sc 11) esz
                         (aref sc 12) s-tn (aref sc 13) tn (aref sc 14) s-an (aref sc 15) s-arg)
                   (setf (aref in-md-ids i) (ais-md-node sh sc 16))))
                ((or (= pk +ap-tex2d+) (= pk +ap-tex2d-rw+) (= pk +ap-tex2d-ro+))
                 ;; !{i32 i, !"air.texture", !"air.location_index", i32 slot,
                 ;;   i32 1, !"air.read_write", !"air.arg_type_name",
                 ;;   !"texture2d<uint, read_write>", !"air.arg_name", !"arg"}
                 (let ((rw (if (= pk +ap-tex2d-ro+) s-ro s-rw))
                       (tn (ais-md-str sh (if (= pk +ap-tex2d-ro+) 39 40))))
                   (setf (aref sc 0) ci (aref sc 1) (ais-md-str sh 38) (aref sc 2) s-loc
                         (aref sc 3) cloc (aref sc 4) c1 (aref sc 5) rw
                         (aref sc 6) s-tn (aref sc 7) tn (aref sc 8) s-an (aref sc 9) s-arg)
                   (setf (aref in-md-ids i) (ais-md-node sh sc 10))))
                ((or (= pk +ap-tex2d-sample+) (= pk +ap-tex3d-sample+)
                     (= pk +ap-texcube-sample+) (= pk +ap-tex2d-shadow+)
                     (= pk +ap-texcube-shadow+) (= pk +ap-tex2d-array-sample+)
                     (= pk +ap-tex2d-array-shadow+))
                 ;; !{i32 i, !"air.texture", !"air.location_index", i32 slot,
                 ;;   i32 1, !"air.sample", !"air.arg_type_name",
                 ;;   !"texture2d<float, sample>", !"air.arg_name", !"arg"}
                 (let ((tn (ais-md-str sh (cond ((= pk +ap-tex2d-sample+) 45)
                                                ((= pk +ap-tex3d-sample+) 60)
                                                ((= pk +ap-texcube-sample+) 61)
                                                ((= pk +ap-tex2d-shadow+) 62)
                                                ((= pk +ap-tex2d-array-sample+) 79)
                                                ((= pk +ap-tex2d-array-shadow+) 80)
                                                (t 63)))))
                   (setf (aref sc 0) ci (aref sc 1) (ais-md-str sh 38) (aref sc 2) s-loc
                         (aref sc 3) cloc (aref sc 4) c1 (aref sc 5) (ais-md-str sh 44)
                         (aref sc 6) s-tn (aref sc 7) tn (aref sc 8) s-an (aref sc 9) s-arg)
                   (setf (aref in-md-ids i) (ais-md-node sh sc 10))))
                ((= pk +ap-sampler+)
                 ;; !{i32 i, !"air.sampler", !"air.location_index", i32 slot,
                 ;;   i32 1, !"air.arg_type_name", !"sampler", !"air.arg_name", !"arg"}
                 (let ((tn (ais-md-str sh 43)))
                   (setf (aref sc 0) ci (aref sc 1) (ais-md-str sh 42) (aref sc 2) s-loc
                         (aref sc 3) cloc (aref sc 4) c1 (aref sc 5) s-tn (aref sc 6) tn
                         (aref sc 7) s-an (aref sc 8) s-arg)
                   (setf (aref in-md-ids i) (ais-md-node sh sc 9))))
                ((= pk +ap-tid+)
                 (let ((tn (if (= pty isa.air::+aty-v2i32+) s-u32x2 s-u32)))
                   (setf (aref sc 0) ci (aref sc 1) s-tid (aref sc 2) s-tn
                         (aref sc 3) tn (aref sc 4) s-an (aref sc 5) s-arg)
                   (setf (aref in-md-ids i) (ais-md-node sh sc 6))))
                ((or (= pk +ap-tgid+) (= pk +ap-tid-in-tg+))
                 (let ((k (ais-md-str sh (if (= pk +ap-tgid+) 76 77)))
                       (tn (ais-md-str sh 78)))
                   (setf (aref sc 0) ci (aref sc 1) k (aref sc 2) s-tn
                         (aref sc 3) tn (aref sc 4) s-an (aref sc 5) s-arg)
                   (setf (aref in-md-ids i) (ais-md-node sh sc 6))))
                ((or (= pk +ap-front-facing+) (= pk +ap-point-coord+))
                 (let ((k (ais-md-str sh (if (= pk +ap-front-facing+) 69 71)))
                       (tn (ais-md-str sh (if (= pk +ap-front-facing+) 70 72))))
                   (setf (aref sc 0) ci (aref sc 1) k (aref sc 2) s-tn (aref sc 3) tn (aref sc 4) s-an
                         (aref sc 5) s-arg)
                   (setf (aref in-md-ids i) (ais-md-node sh sc 6))))
                ((= pk +ap-vid+)
                 (setf (aref sc 0) ci (aref sc 1) s-vid (aref sc 2) s-tn
                       (aref sc 3) s-u32 (aref sc 4) s-an (aref sc 5) s-arg)
                 (setf (aref in-md-ids i) (ais-md-node sh sc 6))))))
          (let ((m-out-list (if (= nout 0) m-empty (ais-md-node sh out-md-ids nout)))
                (m-in-list (if (= nin 0) m-empty (ais-md-node sh in-md-ids nin)))
                ;; the source file name's node: one string, as the reference AIR carries
                (m-src (progn (setf (aref sc 0) (ais-md-str sh 59)) (ais-md-node sh sc 1))))
            (setf (aref sc 0) m-fn (aref sc 1) m-out-list (aref sc 2) m-in-list)
            (let* ((ez-p (and (= (ash-stage sh) +mtlb-func-fragment+) (= (ash-early-z sh) 1)
                              (= (ash-has-kill sh) 0) (= (ash-has-depth sh) 0)))
                   (m-stage (progn
                              (when ez-p (setf (aref sc 3) (ais-md-str sh 75)))
                              (ais-md-node sh sc (if ez-p 4 3))))
                  (m-den 0) (m-fm 0) (m-fb 0) (m-ver 0) (m-lang 0))
              (declare (type u32 m-den m-fm m-fb m-ver m-lang))
              (setf (aref sc 0) s-dend) (setq m-den (ais-md-node sh sc 1))
              (setf (aref sc 0) (if (= (ash-strict sh) 1) s-fmd s-fme))
              (setq m-fm (ais-md-node sh sc 1))
              (setf (aref sc 0) (if (= (ash-reads-color sh) 1) s-fbe s-fbd))
              (setq m-fb (ais-md-node sh sc 1))
              (setf (aref sc 0) c2 (aref sc 1) c9 (aref sc 2) c0)
              (setq m-ver (ais-md-node sh sc 3))
              (setf (aref sc 0) s-mtl (aref sc 1) c4 (aref sc 2) c1 (aref sc 3) c0)
              (setq m-lang (ais-md-node sh sc 4))
              (cond
                ((= (ash-stage sh) +mtlb-func-vertex+)   (ab-unabbrev-lit bc +md-code-name+ "air.vertex"))
                ((= (ash-stage sh) +mtlb-func-fragment+) (ab-unabbrev-lit bc +md-code-name+ "air.fragment"))
                (t                                       (ab-unabbrev-lit bc +md-code-name+ "air.kernel")))
              (ab-unabbrev1 bc +md-code-named-node+ (1- m-stage))
              (ab-unabbrev-lit bc +md-code-name+ "air.compile_options")
              (ab-unabbrev3 bc +md-code-named-node+ (1- m-den) (1- m-fm) (1- m-fb))
              (ab-unabbrev-lit bc +md-code-name+ "air.version")
              (ab-unabbrev1 bc +md-code-named-node+ (1- m-ver))
              (ab-unabbrev-lit bc +md-code-name+ "air.language_version")
              (ab-unabbrev1 bc +md-code-named-node+ (1- m-lang))
              (ab-unabbrev-lit bc +md-code-name+ "air.source_file_name")
              (ab-unabbrev1 bc +md-code-named-node+ (1- m-src)))))))
    (ab-exit-block bc md 3))
  nil)

(defun ais-ptr-pointee (ptr-ty)
  (declare (type u16 ptr-ty))
  (cond
    ((= ptr-ty +aty-ptr-f32-dev+) +aty-f32+)
    ((= ptr-ty +aty-ptr-v4f32-dev+) +aty-v4f32+)
    ((= ptr-ty +aty-ptr-v4f32-const+) +aty-v4f32+)
    ((= ptr-ty +aty-ptr-f16-dev+) +aty-f16+)
    ((= ptr-ty +aty-ptr-i32-dev+) +aty-i32+)
    (t +aty-i8+)))

(defun ais-align-enc (align)
  (declare (type u32 align))
  (case align (1 1) (2 2) (4 3) (8 4) (16 5) (t 3)))

(defun ais-emit-local-constants (sh next-id)
  "Emit FUNCTION_BLOCK local CONSTANTS_BLOCK and record val-id for handles 100..100+nc-1."
  (declare (type air-shader sh) (type u32 next-id))
  (let ((nc (ash-const-n sh))
        (bc (ash-bc sh))
        (vid (ash-val-id sh))
        (cur next-id))
    (declare (type u32 nc cur))
    (when (= nc 0)
      (return-from ais-emit-local-constants cur))
    (let ((cp (ab-enter-subblock bc +blk-constants+ 4)))
      (dotimes (i nc)
        (let ((k (aref (ash-const-kind sh) i))
              (ty (aref (ash-const-ty sh) i))
              (w0 (aref (ash-const-w0 sh) i))
              (w1 (aref (ash-const-w1 sh) i))
              (w2 (aref (ash-const-w2 sh) i))
              (w3 (aref (ash-const-w3 sh) i)))
          (ab-unabbrev1 bc +cst-code-settype+ ty)
          (cond
            ((or (= k +ac-i32+) (= k +ac-i1+))
             (ab-unabbrev1 bc +cst-code-integer+ (ab-encode-svbr w0)))
            ((= k +ac-i64+)
             ;; An i64 constant is one VBR of the full 64 bits ([AIRSPEC]:
             ;; Apple emits 0x123456789ABCDEF7 as 2623536934927580654).
             (ab-unabbrev1 bc +cst-code-integer+
                           (ab-encode-svbr (logior (ash (wrap 64 w1) 32) (wrap 64 w0)))))
            ((or (= k +ac-f32+) (= k +ac-f16+))
             (ab-unabbrev1 bc +cst-code-float+ w0))
            ((or (= k +ac-v4f32+) (= k +ac-v4i32+))
             (ab-unabbrev4 bc +cst-code-data+ w0 w1 w2 w3))
            ((= k +ac-null+)
             (ab-unabbrev0 bc +cst-code-null+))
            (t
             (ab-unabbrev0 bc +cst-code-undef+)))
          (setf (aref vid (+ 100 i)) cur)
          (setq cur (1+ cur))))
      (ab-exit-block bc cp 4))
    cur))

(defun ais-inst-produces-value-p (op)
  (declare (type u8 op))
  (and (/= op +ai-store+) (/= op +ai-ret+) (/= op +ai-br+)
       (/= op +ai-condbr+) (/= op +ai-unreachable+)))

(defun ais-order-blocks (sh)
  "BB-FIRST and INST-NEXT: each block's instructions in order, from the last one back"
  (declare (type air-shader sh))
  (dotimes (b (ash-bb-n sh)) (setf (aref (ash-bb-first sh) b) 0))
  (dotimes (k (ash-inst-n sh))
    (let* ((i (- (ash-inst-n sh) 1 k)) (b (aref (ash-inst-bb sh) i)))
      (declare (type u32 i b))
      (setf (aref (ash-inst-next sh) i) (aref (ash-bb-first sh) b)
            (aref (ash-bb-first sh) b) (1+ i))))
  nil)

(defmacro ais-do-insts ((i sh) &body body)
  "BODY for each instruction I of SH, block by block"
  `(dotimes (b (ash-bb-n ,sh))
     (let ((at (aref (ash-bb-first ,sh) b)))
       (declare (type u32 at))
       (loop while (/= at 0) do
         (let ((,i (1- at)))
           (declare (type u32 ,i))
           ,@body
           (setq at (aref (ash-inst-next ,sh) ,i)))))))

(defun ais-emit-function-body (sh first-param-id)
  "Emit FUNCTION_BLOCK (12) in BB order with exact LLVM bitcode v2 relative value IDs."
  (declare (type air-shader sh) (type u32 first-param-id))
  (let* ((bc (ash-bc sh))
         (vid (ash-val-id sh))
         (np (ash-param-n sh))
         (nbb (ash-bb-n sh))
         (fp (ab-enter-subblock bc +blk-function+ 4)))
    (ab-unabbrev1 bc +fn-code-declareblocks+ nbb)
    (dotimes (p np)
      (setf (aref vid (1+ p)) (+ first-param-id p)))
    (let ((cur (ais-emit-local-constants sh (+ first-param-id np))))
      (declare (type u32 cur))
      ;; Pass 1: assign final value IDs to all value-producing instructions in BB order
      (let ((vc cur))
        (declare (type u32 vc))
        (ais-order-blocks sh)
        (ais-do-insts (i sh)
          (let ((op (aref (ash-inst-op sh) i))
                (ty (aref (ash-inst-ty sh) i)))
            (when (and (ais-inst-produces-value-p op) (/= ty +aty-void+))
              (setf (aref vid (+ 1000 i)) vc)
              (setq vc (1+ vc))))))
      ;; Pass 2: emit instructions in BB order
      (ais-do-insts (i sh)
        (let ((op (aref (ash-inst-op sh) i))
              (ty (aref (ash-inst-ty sh) i))
              (sub (aref (ash-inst-sub sh) i))
              (fmf (aref (ash-inst-fmf sh) i))
              (a0 (aref (ash-inst-a0 sh) i))
              (a1 (aref (ash-inst-a1 sh) i))
              (a2 (aref (ash-inst-a2 sh) i))
              (a3 (aref (ash-inst-a3 sh) i))
              (a4 (aref (ash-inst-a4 sh) i))
              (a5 (aref (ash-inst-a5 sh) i))
              (a6 (aref (ash-inst-a6 sh) i))
              (a7 (aref (ash-inst-a7 sh) i))
              (a8 (aref (ash-inst-a8 sh) i))
              (a9 (aref (ash-inst-a9 sh) i))
              (a10 (aref (ash-inst-a10 sh) i))
              (a11 (aref (ash-inst-a11 sh) i))
              (a12 (aref (ash-inst-a12 sh) i)))
          (cond
            ((= op +ai-binop+)
             (if (= fmf 0)
                 (ab-unabbrev3 bc +fn-code-binop+ (- cur (aref vid a0)) (- cur (aref vid a1)) sub)
                 (ab-unabbrev4 bc +fn-code-binop+ (- cur (aref vid a0)) (- cur (aref vid a1)) sub fmf)))
            ((= op +ai-unop+)
             (if (= fmf 0)
                 (ab-unabbrev2 bc +fn-code-unop+ (- cur (aref vid a0)) sub)
                 (ab-unabbrev3 bc +fn-code-unop+ (- cur (aref vid a0)) sub fmf)))
            ((= op +ai-cast+)
             (ab-unabbrev3 bc +fn-code-cast+ (- cur (aref vid a0)) ty sub))
            ((= op +ai-icmp+)
             (ab-unabbrev3 bc +fn-code-cmp2+ (- cur (aref vid a0)) (- cur (aref vid a1)) sub))
            ((= op +ai-fcmp+)
             (if (= fmf 0)
                 (ab-unabbrev3 bc +fn-code-cmp2+ (- cur (aref vid a0)) (- cur (aref vid a1)) sub)
                 (ab-unabbrev4 bc +fn-code-cmp2+ (- cur (aref vid a0)) (- cur (aref vid a1)) sub fmf)))
            ((= op +ai-select+)
             (ab-unabbrev3 bc +fn-code-vselect+ (- cur (aref vid a1)) (- cur (aref vid a2)) (- cur (aref vid a0))))
            ((= op +ai-extractelt+)
             (ab-unabbrev2 bc +fn-code-extractelt+ (- cur (aref vid a0)) (- cur (aref vid a1))))
            ((= op +ai-insertelt+)
             (ab-unabbrev3 bc +fn-code-insertelt+ (- cur (aref vid a0)) (- cur (aref vid a1)) (- cur (aref vid a2))))
            ((= op +ai-shuffle+)
             (ab-unabbrev3 bc +fn-code-shufflevec+ (- cur (aref vid a0)) (- cur (aref vid a1)) (- cur (aref vid a2))))
            ((= op +ai-gep+)
             (ab-unabbrev4 bc +fn-code-gep+ 1 sub (- cur (aref vid a0)) (- cur (aref vid a1))))
            ((= op +ai-alloca+)
             ;; [LLVMBC]: ALLOCA is [element type, size's type, size, packed align], the explicit type of the
             ;; element in the packed align's bit 6
             (ab-unabbrev4 bc +fn-code-alloca+ a0 +aty-i32+ (aref vid a1)
                           (logior +alloca-explicit-type+ (ais-align-enc a2))))
            ((= op +ai-load+)
             (ab-unabbrev4 bc +fn-code-load+ (- cur (aref vid a0)) ty (ais-align-enc a1) 0))
            ((= op +ai-store+)
             (ab-unabbrev4 bc +fn-code-store+ (- cur (aref vid a0)) (- cur (aref vid a1)) (ais-align-enc a2) 0))
            ((= op +ai-insertval+)
             (ab-unabbrev3 bc +fn-code-insertval+ (- cur (aref vid a0)) (- cur (aref vid a1)) a2))
            ((= op +ai-extractval+)
             (ab-unabbrev2 bc +fn-code-extractval+ (- cur (aref vid a0)) a1))
            ((= op +ai-call+)
             ;; sub = ext-id, a0 = nargs, a1..a4 = arg handles
             (let ((ext-val (aref (ash-ext-val sh) sub))
                   (ext-ty (aref (ash-ext-ty sh) sub))
                   (cc-flags (if (= fmf 0) #x8001 #x28001))) ; CALL_TAIL | CALL_EXPLICIT_TYPE [| CALL_FMF]
               (ab-unabbrev-start bc +fn-code-call+ (+ 4 (if (/= fmf 0) 1 0) a0))
               (ab-unabbrev-arg bc 0) ; attr
               (ab-unabbrev-arg bc cc-flags)
               (when (/= fmf 0) (ab-unabbrev-arg bc fmf))
               (ab-unabbrev-arg bc ext-ty)
               (ab-unabbrev-arg bc (- cur ext-val))
               (when (>= a0 1) (ab-unabbrev-arg bc (- cur (aref vid a1))))
               (when (>= a0 2) (ab-unabbrev-arg bc (- cur (aref vid a2))))
               (when (>= a0 3) (ab-unabbrev-arg bc (- cur (aref vid a3))))
               (when (>= a0 4) (ab-unabbrev-arg bc (- cur (aref vid a4))))
               (when (>= a0 5) (ab-unabbrev-arg bc (- cur (aref vid a5))))
               (when (>= a0 6) (ab-unabbrev-arg bc (- cur (aref vid a6))))
               (when (>= a0 7) (ab-unabbrev-arg bc (- cur (aref vid a7))))
               (when (>= a0 8) (ab-unabbrev-arg bc (- cur (aref vid a8))))
               (when (>= a0 9) (ab-unabbrev-arg bc (- cur (aref vid a9))))
               (when (>= a0 10) (ab-unabbrev-arg bc (- cur (aref vid a10))))
               (when (>= a0 11) (ab-unabbrev-arg bc (- cur (aref vid a11))))
               (when (>= a0 12) (ab-unabbrev-arg bc (- cur (aref vid a12))))))
            ((= op +ai-ret+)
             (if (= a0 0)
                 (ab-unabbrev0 bc +fn-code-ret+)
                 (ab-unabbrev1 bc +fn-code-ret+ (- cur (aref vid a0)))))
            ((= op +ai-br+)
             (ab-unabbrev1 bc +fn-code-br+ a0))
            ((= op +ai-condbr+)
             (ab-unabbrev3 bc +fn-code-br+ a0 a1 (- cur (aref vid a2))))
            ((= op +ai-phi+)
             ;; [ty, val0_svbr, bb0, val1_svbr, bb1]
             (ab-unabbrev-start bc +fn-code-phi+ 5)
             (ab-unabbrev-arg bc ty)
             (ab-unabbrev-arg bc (ab-encode-svbr (- cur (aref vid a0))))
             (ab-unabbrev-arg bc a1)
             (ab-unabbrev-arg bc (ab-encode-svbr (- cur (aref vid a2))))
             (ab-unabbrev-arg bc a3))
            ((= op +ai-unreachable+)
             (ab-unabbrev0 bc +fn-code-unreachable+)))
          (when (and (ais-inst-produces-value-p op) (/= ty +aty-void+))
            (setq cur (1+ cur))))))
    (ab-exit-block bc fp 3))
  nil)

(defun ais-cur-block-terminated-p (sh)
  "1 when the current block's last instruction is a terminator, else 0"
  (declare (type air-shader sh))
  (let ((bb (ash-cur-bb sh)) (found 0) (term 0))
    (declare (type u32 bb found term))
    (dotimes (k (ash-inst-n sh))
      (let ((i (- (ash-inst-n sh) 1 k)))
        (declare (type u32 i))
        (when (and (= found 0) (= (aref (ash-inst-bb sh) i) bb))
          (setq found 1)
          (let ((op (aref (ash-inst-op sh) i)))
            (declare (type u8 op))
            (when (or (= op +ai-ret+) (= op +ai-br+) (= op +ai-condbr+)
                      (= op +ai-unreachable+))
              (setq term 1))))))
    term))

(defun ais-finish (sh)
  "Finalize SSA module, emit AIR 2.9 bitcode, and package into MTLB v1.2.9.
   Returns byte length of (AIR-MTLB-BYTES (ASH-MTLB SH))."
  (declare (type air-shader sh))
  (let ((built (air-mtlb-length (ash-mtlb sh))))
    (when (> built 0) (return-from ais-finish built)))
  (let* ((bc (ash-bc sh))
         (nout (ash-out-n sh))
         (np (ash-param-n sh))
         (has-ret-struct (if (>= nout 2) 1 0))
         (xtypes (ash-xtypes sh))
         (ret-ty (cond ((= nout 0) +aty-void+)
                       ((= nout 1) (aref (ash-out-ty sh) 0))
                       (t (+ +aty-base-count+ xtypes))))
         ;; Count externs used
         (n-ext 0))
    (declare (type u32 nout np n-ext))
    (dotimes (e (ais-max-externs))
      (when (= (aref (ash-ext-used sh) (1+ e)) 1) (setq n-ext (1+ n-ext))))
    ;; Emit stage return pack/ret instruction into entry shader if vertex/fragment outputs exist
    (cond
      ((and (/= (ash-stage sh) +mtlb-func-compute+) (> nout 0)
            (= (ais-cur-block-terminated-p sh) 0))
       (if (= nout 1)
           (ais-ret sh (aref (ash-out-val sh) 0))
           (let ((agg (ais-undef sh ret-ty)))
             (dotimes (i nout)
               (setq agg (ais-insertval sh ret-ty agg (aref (ash-out-val sh) i) i)))
             (ais-ret sh agg))))
      ;; a kernel returns void, and a function whose block has no terminator is not valid IR: this
      ;; device's Metal compiler service dies on such a module instead of refusing it. A caller that
      ;; already emitted the return keeps its terminator.
      ((and (= nout 0) (= (ais-cur-block-terminated-p sh) 0)) (ais-ret sh 0)))
    ;; Reset bitcode & strtab
    (air-bc-reset bc)
    (setf (ash-strtab-len sh) 0)
    ;; 1. IDENTIFICATION_BLOCK (13)
    (let ((idp (ab-enter-subblock bc +blk-identification+ 3)))
      (ab-unabbrev-lit bc +id-code-string+ "xspe-air")
      (ab-unabbrev1 bc +id-code-epoch+ 0)
      (ab-exit-block bc idp 2))
    ;; 2. MODULE_BLOCK (8)
    (let ((mp (ab-enter-subblock bc +blk-module+ 3)))
      (ab-unabbrev1 bc +mod-code-version+ 2)
      ;; TYPE_BLOCK (17)
      (let* ((has-tex-struct (if (= (aref (ash-ext-used sh) +ax-read-tex2d-u+) 1) 1 0))
             (has-sample-struct (if (or (= (aref (ash-ext-used sh) +ax-sample2d-v4f32+) 1)
                                        (= (aref (ash-ext-used sh) +ax-sample2d-grad+) 1)
                                        (= (aref (ash-ext-used sh) +ax-sample3d+) 1)
                                        (= (aref (ash-ext-used sh) +ax-sample3d-grad+) 1)
                                        (= (aref (ash-ext-used sh) +ax-sample-cube+) 1)
                                        (= (aref (ash-ext-used sh) +ax-sample-cube-grad+) 1)
                                        (= (aref (ash-ext-used sh) +ax-sample2d-grad+) 1)
                                        (= (aref (ash-ext-used sh) +ax-gather-tex2d+) 1)
                                        (= (aref (ash-ext-used sh) +ax-sample2d-array+) 1))
                                    1 0))
             (has-compare-struct (if (or (= (aref (ash-ext-used sh) +ax-sample-compare2d+) 1)
                                         (= (aref (ash-ext-used sh) +ax-sample-compare-cube+) 1)
                                         (= (aref (ash-ext-used sh) +ax-sample-compare-2d-grad+) 1)
                                         (= (aref (ash-ext-used sh) +ax-sample-compare-cube-grad+) 1)
                                         (= (aref (ash-ext-used sh) +ax-sample-compare2d-array+) 1))
                                     1 0))
             (extra (+ has-tex-struct has-sample-struct has-compare-struct has-ret-struct 2 n-ext xtypes)) ; structs?, ret-struct?, entry fn + ptr, n-ext fn types, asked types
             (tp (ab-enter-subblock bc +blk-type+ 4))
             (next-ty (+ +aty-base-count+ xtypes))
             (entry-fn-ty 0)
             (entry-ptr-ty 0))
        (ais-emit-base-types bc extra xtypes (ash-clip-n sh))
        (when (= has-ret-struct 1)
          (ab-unabbrev-start bc +ty-code-struct-anon+ (1+ nout))
          (ab-unabbrev-arg bc 1) ; packed struct <{ ... }>
          (dotimes (i nout) (ab-unabbrev-arg bc (aref (ash-out-ty sh) i)))
          (setq next-ty (1+ next-ty)))
        ;; Entry function type + pointer to it
        (setq entry-fn-ty next-ty)
        (ab-unabbrev-start bc +ty-code-function+ (+ 2 np))
        (ab-unabbrev-arg bc 0) ; not vararg
        (ab-unabbrev-arg bc ret-ty)
        (dotimes (i np) (ab-unabbrev-arg bc (aref (ash-param-ty sh) i)))
        (setq next-ty (1+ next-ty))
        (setq entry-ptr-ty next-ty)
        (ab-unabbrev2 bc +ty-code-pointer+ entry-fn-ty 0)
        (setq next-ty (1+ next-ty))
        ;; { <4 x i32>, i8 }: air.read_texture_2d's result, after the entry types,
        ;; and only when a read asks for it (a shader without one pays nothing)
        (when (= has-tex-struct 1)
          (setq *air-tex-struct-ty* next-ty)
          (ab-unabbrev-start bc +ty-code-struct-anon+ 3)
          (ab-unabbrev-arg bc 0)                               ; not packed
          (ab-unabbrev-arg bc +aty-v4i32+)
          (ab-unabbrev-arg bc +aty-i8+)
          (setq next-ty (1+ next-ty)))
        ;; { <4 x float>, i8 }: air.sample_texture_2d's result, after the read struct
        (when (= has-sample-struct 1)
          (setq *air-sample-struct-ty* next-ty)
          (ab-unabbrev-start bc +ty-code-struct-anon+ 3)
          (ab-unabbrev-arg bc 0)
          (ab-unabbrev-arg bc +aty-v4f32+)
          (ab-unabbrev-arg bc +aty-i8+)
          (setq next-ty (1+ next-ty)))
        ;; { float, i8 }: air.sample_compare_depth_2d's result, after the sample struct
        (when (= has-compare-struct 1)
          (setq *air-compare-struct-ty* next-ty)
          (ab-unabbrev-start bc +ty-code-struct-anon+ 3)
          (ab-unabbrev-arg bc 0)
          (ab-unabbrev-arg bc +aty-f32+)
          (ab-unabbrev-arg bc +aty-i8+)
          (setq next-ty (1+ next-ty)))
        ;; Extern function types
        (dotimes (ei (ais-max-externs))
          (let ((eid (1+ ei)))
            (when (= (aref (ash-ext-used sh) eid) 1)
              (let ((ert (ais-ext-ret eid))
                    (enp (ais-ext-np eid)))
                (setf (aref (ash-ext-ty sh) eid) next-ty)
                (ab-unabbrev-start bc +ty-code-function+ (+ 2 enp))
                (ab-unabbrev-arg bc 0)
                (ab-unabbrev-arg bc ert)
                (dotimes (k enp) (ab-unabbrev-arg bc (ais-ext-param-ty eid k)))
                (setq next-ty (1+ next-ty))))))
        (ab-exit-block bc tp 3)
        ;; PARAMATTR_GROUP & PARAMATTR
        (ais-emit-paramattrs bc (ash-strict sh))
        ;; Triple, Datalayout, Source Filename
        (ab-unabbrev-lit bc +mod-code-triple+ "air64_v29-apple-macosx27.2.0")
        (ab-unabbrev-lit bc +mod-code-datalayout+
                         "e-p:64:64:64-i1:8:8-i8:8:8-i16:16:16-i32:32:32-i64:64:64-f32:32:32-f64:64:64-v16:16:16-v24:32:32-v32:32:32-v48:64:64-v64:64:64-v96:128:128-v128:128:128-v192:256:256-v256:256:256-v512:512:512-v1024:1024:1024-n8:16:32")
        (ab-unabbrev-lit bc +mod-code-source-filename+ "xspe.air")
        ;; MODULE_CODE_FUNCTION for externs (value IDs 0..n-ext-1)
        (let ((gvid 0))
          (dotimes (ei (ais-max-externs))
            (let ((eid (1+ ei)))
              (when (= (aref (ash-ext-used sh) eid) 1)
                (let* ((soff (ash-strtab-len sh))
                       (slen (ais-ext-add-name sh eid)))
                  (ab-unabbrev-start bc +mod-code-function+ 12)
                  (ab-unabbrev-arg bc soff) (ab-unabbrev-arg bc slen)
                  (ab-unabbrev-arg bc (aref (ash-ext-ty sh) eid))
                  (ab-unabbrev-arg bc 0) (ab-unabbrev-arg bc 1) ; cc=0, isproto=1
                  (ab-unabbrev-arg bc 0) (ab-unabbrev-arg bc 0) ; linkage=0, paramattr=0
                  (ab-unabbrev-arg bc 0) (ab-unabbrev-arg bc 0)
                  (ab-unabbrev-arg bc 0) (ab-unabbrev-arg bc 0)
                  (ab-unabbrev-arg bc 2)
                  (setf (aref (ash-ext-val sh) eid) gvid)
                  (setq gvid (1+ gvid))))))
          ;; MODULE_CODE_FUNCTION for entry function (value ID = n-ext)
          (let ((eoff (ais-strtab-add-bytes sh (ash-name sh) 0 (ash-name-len sh)))
                (elen (ash-name-len sh))
                (entry-fn-val gvid))
            (ab-unabbrev-start bc +mod-code-function+ 21)
            (ab-unabbrev-arg bc eoff) (ab-unabbrev-arg bc elen)
            (ab-unabbrev-arg bc entry-fn-ty)
            (ab-unabbrev-arg bc 0) (ab-unabbrev-arg bc 0) ; cc=0, isproto=0
            (ab-unabbrev-arg bc 0) (ab-unabbrev-arg bc 1) ; linkage=0, paramattr=1
            (ab-unabbrev-arg bc 0) (ab-unabbrev-arg bc 0)
            (ab-unabbrev-arg bc 0) (ab-unabbrev-arg bc 0)
            (ab-unabbrev-arg bc 2)
            (dotimes (z 7) (ab-unabbrev-arg bc 0))
            (ab-unabbrev-arg bc 1) (ab-unabbrev-arg bc 0)
            (setq gvid (1+ gvid))
            ;; Global CONSTANTS_BLOCK (11) for metadata i32 constants 0..31, or 0..63 where there are more parameters
            (let ((md-const-start gvid)
                  (md-const-n (if (> np 32) 64 32))
                  (cp (ab-enter-subblock bc +blk-constants+ 4)))
              (ab-unabbrev1 bc +cst-code-settype+ +aty-i32+)
              (dotimes (k md-const-n)
                (ab-unabbrev1 bc +cst-code-integer+ (ab-encode-svbr k)))
              (ab-exit-block bc cp 3)
              (setq gvid (+ gvid md-const-n))
              ;; METADATA_BLOCK (15)
              (ais-emit-metadata-clean sh entry-ptr-ty entry-fn-val md-const-start)
              ;; FUNCTION_BLOCK (12)
              (ais-emit-function-body sh gvid)))))
      (ab-exit-block bc mp 2))
    ;; 3. STRTAB_BLOCK (23)
    (let ((sp (ab-enter-subblock bc +blk-strtab+ 3)))
      (ab-define-blob-abbrev bc +strtab-blob+)
      (ab-emit-blob bc 4 (ash-strtab sh) 0 (ash-strtab-len sh))
      (ab-exit-block bc sp 2))
    ;; Package into MTLB
    (air-mtlb-reset (ash-mtlb sh))
    (air-mtlb-add-func (ash-mtlb sh) (ash-name sh) 0 (ash-name-len sh) (ash-stage sh) bc)
    ;; a module past a limit is no module: one cut short, or without the function, is never handed out
    (if (or (= (ash-failed sh) 1) (= (ab-overflow bc) 1) (= (am-overflow (ash-mtlb sh)) 1))
        0
        (air-mtlb-finish (ash-mtlb sh)))))

(defun air-shader-mtlb-bytes (sh)
  "The MTLB bytes of air shader SH after AIS-FINISH."
  (declare (type air-shader sh))
  (air-mtlb-bytes (ash-mtlb sh)))

(defun ais-over-size (sh v tex-param axis dim shadow)
  "the f32 V, in texels along AXIS of TEX-PARAM (AIS-TEXTURE-SIZE), as a coordinate 0 to 1"
  (declare (type air-shader sh) (type u32 v tex-param axis dim shadow))
  (ais-fop sh +aty-f32+ +binop-sdiv+ v
           (ais-cast sh +aty-f32+ +cast-uitofp+ (ais-texture-size sh tex-param axis dim shadow))))

(defun ais-coords (sh three a b c)
  "f32 A and B, and C where THREE is 1 (a cube's or a volume's), as one coordinate vector"
  (declare (type air-shader sh) (type u32 three a b c))
  (let* ((ty (if (= three 1) +aty-v3f32+ +aty-v2f32+))
         (v (ais-insertelt sh ty (ais-undef sh ty) a (ais-const-i32 sh 0)))
         (v (ais-insertelt sh ty v b (ais-const-i32 sh 1))))
    (declare (type u32 ty v))
    (if (= three 1) (ais-insertelt sh ty v c (ais-const-i32 sh 2)) v)))

(defun ais-sample-by (sh tex smp dim shadow lod co ref level dx dy)
  "the texel of a 2D, 3D or cube texture (the shade-dim DIM) at CO by the shade-lod LOD: SHADOW 1 compares REF, LEVEL is
   the bias or the explicit level, DX and DY the gradients"
  (declare (type air-shader sh) (type u32 tex smp dim shadow lod co ref level dx dy))
  (let ((exp (if (= lod (gfx-code shade-lod explicit)) 1 0)) (cube (if (= dim (gfx-code shade-dim dim-cube)) 1 0))
        (vol (if (= dim (gfx-code shade-dim dim-3d)) 1 0)))
    (declare (type u32 exp cube vol))
    (if (= lod (gfx-code shade-lod gradient))
        (cond ((and (= shadow 1) (= cube 1)) (ais-sample-compare-cube-grad sh tex smp co ref dx dy))
              ((= shadow 1) (ais-sample-compare-2d-grad sh tex smp co ref dx dy))
              ((= cube 1) (ais-sample-cube-grad sh tex smp co dx dy))
              ((= vol 1) (ais-sample-3d-grad sh tex smp co dx dy))
              (t (ais-sample-grad sh tex smp co dx dy)))
        (let ((level (if (= lod (gfx-code shade-lod implicit)) 0 level)))
          (declare (type u32 level))
          (cond ((and (= shadow 1) (= cube 1)) (ais-sample-compare-cube sh tex smp co ref exp level))
                ((= shadow 1) (ais-sample-compare-2d sh tex smp co ref exp level))
                ((= cube 1) (ais-sample-cube sh tex smp co exp level))
                ((= vol 1) (ais-sample-3d sh tex smp co exp level))
                ((= exp 1) (ais-sample-lod sh tex smp co level))
                ((= lod (gfx-code shade-lod bias)) (ais-sample-bias sh tex smp co level))
                (t (ais-sample sh tex smp co)))))))
