;;;; rsxspvt.lisp - RSX programs -> SPIR-V at run time: operands, writeback, control flow, the stage interfaces.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The run-time translator of the RSX/SPIR-V pair. For each instruction of
;;;; a vertex or fragment program it reads the sources (registers, inputs,
;;;; constants; swizzle, modifiers), writes the operation through the
;;;; emitter matched at build time (rsxspv.lisp: RSXSPV-PLAN-<ISA>) or, where
;;;; no plan exists, the hand-written emitter below, and writes the result
;;;; back as the semantics say (masks, saturation, precision, condition
;;;; codes). Everything is SPIR-V through src/isa/spirv/shade.lisp.
;;;;
;;;; The lane-wise steps around an operation (a fragment source's modifiers
;;;; and precision, a result's scale and precision: fp.lisp's lane functions)
;;;; are matched at build time too (RSXSPV-LANE-<NAME>, rsxspv.lisp), and so
;;;; are the steps on whole vectors (a source's swizzle and modifiers, a
;;;; result's masked, conditional write: RSXSPV-VEC-<NAME>).
;;;;
;;;; What is written by hand (docs/shade.md lists it with the reason):
;;;;   - the parts every instruction shares: register reads and swizzles, the
;;;;     writeback's masks and conditions (VP-WRITE-VEC/-SCA, FP-WRITE-RESULT);
;;;;   - operations that are not lane maps: dot products, DST, LIT/LIF,
;;;;     EXP/LOG, ARL, NRM, REFL, BEM, packing, derivatives, texture samples,
;;;;     constants (SFL/STR), RCC;
;;;;   - control flow: vertex programs (BRA BRI BRB CAL CLI CLB RET, any
;;;;     jumps) run in a dispatcher loop over basic blocks (a structured
;;;;     loop around a switch on a program counter), straight-line code when
;;;;     there is no branch; fragment programs' IFE/LOOP/REP/BRK/RET/KIL are
;;;;     structured and become selections and loops.
;;;;
;;;; Stage interface (the presenter binds what it says):
;;;;   vertex inputs    location i = RSX attribute i (vec4)
;;;;   vertex outputs   o[0] Position, with the RSX's viewport transform for
;;;;                    a Vulkan viewport over the whole pass (x A.x + w B.x,
;;;;                    y A.y + w B.y, A = c[513], B = c[514]; the harness
;;;;                    reads o[0] as it is); o[k] location k (k = 1..15); point
;;;;                    size from o[6].x; clip distances from o[5].yzw and
;;;;                    o[6].yzw when SET_USER_CLIP_PLANE_CONTROL enables them
;;;;   fragment inputs  WPOS FragCoord (y flipped for a bottom origin), COL0
;;;;                    1, COL1 2 (back colours 3 and 4 with two-sided
;;;;                    lighting), FOGC 5, TEX0..7 7..14, TEX8 15, TEX9 6, SSA
;;;;                    FrontFacing
;;;;   fragment outputs colour targets 0..3 from R0 R2 R3 R4 (H0 H4 H6 H8 for
;;;;                    16-bit exports), FragDepth from R1.z (depth export)
;;;;   uniforms         set 1 binding 0: vertex constants c[0..511], then
;;;;                    parameters c[512] (point size, transform branch bits),
;;;;                    c[513] and c[514] (the viewport's A and B, above);
;;;;                    set 1 binding 1: fragment parameters u[0] (alpha
;;;;                    reference, window height), the program's constants
;;;;                    from u[4] in program order (RSS-CONST-SLOT)
;;;;   textures         set 0 binding u (fragment unit u), 16 + u (vertex unit u)

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(rsx-shade-key make-rsx-shade-key rsk-output-mask rsk-clip-control rsk-vtex-kind rsk-shader-control
            rsk-texcoord-control rsk-tex-kind rsk-tex-control rsk-two-side rsk-flat rsk-targets rsk-alpha-test
            rsk-alpha-func rsk-window-origin rsk-debug rsx-shade-key-hash rsx-fp-units rsx-vp-units
            rsx-shade make-rsx-shade rss-sh rss-words rss-key rss-count rss-const-slot rss-const-count
            rss-sampler-mask rss-failures rss-length rss-harness
            rsx-vp-translate rsx-fp-translate rsx-vp-hash rsx-fp-hash +rsx-vp-params+ +rsx-fp-params+)))

(defconstant +rsx-vp-params+ 512)       ; the vertex parameters' index in the constant bank
(defconstant +rsx-fp-params+ 4)         ; vec4s of fragment parameters before the constants

;; The pair matched SPIR-V's float semantics under *RSXSPV-FENV* (NaNs,
;; infinities and the sign of zero preserved): the modules declare it where
;; the build's device can (the denormal half of it the GT 1030 cannot:
;; shaderDenormPreserveFloat32 is false there, docs/shade.md)
(defmacro rsxspv-nan-preserve ()
  (let ((pkg (find-package :isa.vk)))
    (if (and pkg (funcall (intern "VK-LIMIT-VALUE" pkg) (intern "SHADER-SIGNED-ZERO-INF-NAN-PRESERVE-FLOAT32" pkg)))
        1
        0)))

;;; ---- what of the RSX state changes the code ------------------------------------------------------

(defstruct (rsx-shade-key (:conc-name rsk-))
  ;; vertex
  (output-mask #xFFFFFFFF :type u32)    ; SET_VERTEX_ATTRIB_OUTPUT_MASK
  (clip-control 0 :type u32)            ; SET_USER_CLIP_PLANE_CONTROL: plane i in bits 4i..4i+3, 1 LT 2 GE
  (vtex-kind (make-array 4 :element-type '(unsigned-byte 8) :initial-element 1)
   :type (simple-array (unsigned-byte 8) (4)))
  ;; fragment
  (shader-control #x40 :type u32)       ; SET_SHADER_CONTROL: #x0E depth export, #x40 32-bit exports
  (texcoord-control (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (10)))
  ;; texture kinds (none 0, 2d 1, 3d 2, cube 3, 2d-shadow 4, cube-shadow 5) and the
  ;; shader's share of their formats (the presenter's texture layer)
  (tex-kind (make-array 16 :element-type '(unsigned-byte 8) :initial-element 1)
   :type (simple-array (unsigned-byte 8) (16)))
  (tex-control (make-array 16 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (16)))
  (two-side 0 :type u1)
  (flat 0 :type u1)
  (targets 1 :type u8)
  (alpha-test 0 :type u1)
  (alpha-func 7 :type u8)               ; a canonical compare-op
  (window-origin 0 :type u1)            ; 1: bottom left (WPOS.y counts up)
  (debug 0 :type u8))                   ; debugging aids: 1 every fragment magenta, 2 depth as grey

(defun rsx-mix (h v)
  (declare (type (unsigned-byte 64) h v))
  (wrap 64 (* (logxor h v) #x100000001B3)))

(defun rsx-shade-key-hash (k fragment units)
  "the hash of the parts of K the stage (FRAGMENT 1) is translated with; of
   the textures, only the UNITS the program samples (bit u: unit u)"
  (declare (type rsx-shade-key k) (type u1 fragment) (type u32 units))
  (let ((h #xCBF29CE484222325))
    (declare (type (unsigned-byte 64) h))
    (if (= fragment 0)
        (progn (setq h (rsx-mix h (rsk-output-mask k)) h (rsx-mix h (rsk-clip-control k)))
               (dotimes (i 4)
                 (when (logbitp i units) (setq h (rsx-mix h (logior (ash i 8) (aref (rsk-vtex-kind k) i)))))))
        (progn
          (setq h (rsx-mix h (rsk-shader-control k)))
          (dotimes (i 10) (setq h (rsx-mix h (aref (rsk-texcoord-control k) i))))
          (dotimes (i 16)
            (when (logbitp i units)
              (setq h (rsx-mix h (logior (ash i 32) (aref (rsk-tex-kind k) i) (ash (aref (rsk-tex-control k) i) 8))))))
          (setq h (rsx-mix h (logior (rsk-two-side k) (ash (rsk-flat k) 1) (ash (rsk-targets k) 2)
                                     (ash (rsk-alpha-test k) 8) (ash (rsk-alpha-func k) 9)
                                     (ash (rsk-window-origin k) 12) (ash (rsk-debug k) 13))))))
    h))

;;; ---- the translator's state ----------------------------------------------------------------------

(defmacro define-rsx-shade ()
  `(defstruct (rsx-shade (:conc-name rss-))
     (sh (isa.spirv::make-spv-shader) :type isa.spirv::spv-shader)
     (words (isa.spirv::make-spv-words)
      :type (simple-array (unsigned-byte 32) (,(isa.spirv::spv-total-words))))
     (key (make-rsx-shade-key) :type rsx-shade-key)
     (count 0 :type u32)                ; words of the last module, 0 if it failed
     (failures 0 :type u32)             ; instructions translated as no-ops (not done)
     (sampler-mask 0 :type u32)         ; texture bindings the module samples
     ;; vertex: reachable slots, block leaders, their labels
     (reach (make-array 544 :element-type '(unsigned-byte 8) :initial-element 0)
      :type (simple-array (unsigned-byte 8) (544)))
     (leader (make-array 544 :element-type '(unsigned-byte 8) :initial-element 0)
      :type (simple-array (unsigned-byte 8) (544)))
     (label (make-array 544 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (544)))
     (flow 0 :type u1)                  ; the program branches or calls
     (work (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (64)))
     (pc-var 0 :type u32) (done-var 0 :type u32) (sp-var 0 :type u32) (stack-var 0 :type u32)
     (steps-var 0 :type u32) (ptr-i32 0 :type u32) (sw-merge 0 :type u32)
     ;; fragment: the program's length, its constants (slot of each, program order)
     (length 0 :type u32)
     (pc 0 :type u32)                   ; the slot being translated
     (address 0 :type u32)
     (const-slot (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (256)))
     (const-count 0 :type u32)
     (slot-const (make-array 1024 :element-type '(unsigned-byte 16) :initial-element 0)
      :type (simple-array (unsigned-byte 16) (1024)))
     ;; R/H aliasing: bit 0 R n is read or written as R, bit 1 as a half
     (r-use (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0)
      :type (simple-array (unsigned-byte 8) (48)))
     ;; loops being translated: merge and continue labels, counter and index variables
     (loop-merge (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (4)))
     (loop-count (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (4)))
     (loop-index (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (4)))
     (loops 0 :type u8)
     (body-fn 0 :type u32)
     (harness 0 :type u1)))             ; translate for the test harness (a compute shader on buffers)
(define-rsx-shade)

;; (rsx-case isa index (name-or-names body...) ... (otherwise ...)): CASE on an
;; instruction's decoder number, written with its names
(defmacro rsx-case (isa index &rest clauses)
  `(case ,index
     ,@(mapcar (lambda (c)
                 (if (eq (car c) 'otherwise)
                     c
                     (cons (mapcar (lambda (n) (insn-index (find-insn isa (intern (symbol-name n) :isa.rsx))))
                                   (if (listp (car c)) (car c) (list (car c))))
                           (cdr c))))
               clauses)))

(defmacro rsx-index (isa name) (insn-index (find-insn isa (intern (symbol-name name) :isa.rsx))))

;;; ---- the texture units a program samples (what of the key its code depends on)

(defun rsx-fp-units (address)
  "the texture units the fragment program at ADDRESS samples (bit u: unit u)"
  (declare (type u32 address))
  (let ((s 0) (units 0))
    (declare (type u32 s units))
    (loop
      (when (>= s 1023) (return units))
      (let* ((insn (isa.rsx:fp-fetch address s)) (op (isa.rsx:fp-opcode insn)))
        (when (or (= op #x17) (= op #x18) (= op #x19) (= op #x2F) (= op #x31) (= op #x33) (= op #x34))
          (setq units (logior units (ash 1 (ldb (byte 4 113) insn)))))
        (setq s (+ s 1 (isa.rsx:fp-has-constant insn)))
        (when (= (ldb (byte 1 96) insn) 1) (return units))))))

(defun rsx-vp-units (program start)
  "the vertex texture units the vertex program from START samples (straight
   from START to the end bit; bit u: unit u)"
  (declare (type (simple-array (unsigned-byte 32) (2176)) program) (type u32 start))
  (let ((s start) (units 0))
    (declare (type u32 s units))
    (loop
      (when (>= s 544) (return units))
      (let ((insn (isa.rsx:vp-word program s)))
        (when (= (isa.rsx:vp-decode-vec insn) (rsx-index isa.rsx::rsx-vpv vtxl))
          (setq units (logior units (ash 1 (ldb (byte 2 40) insn)))))
        (when (= (ldb (byte 1 0) insn) 1) (return units)))
      (setq s (+ s 1)))))

;;; ---- shared SPIR-V helpers -----------------------------------------------------------------------

(defun rsxspv-type (rs) (declare (type rsx-shade rs)) (isa.spirv::sps-t-v4f32 (rss-sh rs)))

(defun rsxspv-op2 (rs op a b)
  "a v4f32 arithmetic operation: 0 add, 1 sub, 2 mul, 3 div"
  (declare (type rsx-shade rs) (type u8 op) (type u32 a b))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (ty (isa.spirv::sps-t-v4f32 sh)))
    (case op
      (0 (isa.spirv:spv-op m OpFAdd ty :new a b))
      (1 (isa.spirv:spv-op m OpFSub ty :new a b))
      (2 (isa.spirv:spv-op m OpFMul ty :new a b))
      (otherwise (isa.spirv:spv-op m OpFDiv ty :new a b)))))

(defun rsxspv-fop (rs op a b)
  "an f32 arithmetic operation on scalar ids: 0 add, 1 sub, 2 mul, 3 div"
  (declare (type rsx-shade rs) (type u8 op) (type u32 a b))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (ty (isa.spirv::sps-t-f32 sh)))
    (case op
      (0 (isa.spirv:spv-op m OpFAdd ty :new a b))
      (1 (isa.spirv:spv-op m OpFSub ty :new a b))
      (2 (isa.spirv:spv-op m OpFMul ty :new a b))
      (otherwise (isa.spirv:spv-op m OpFDiv ty :new a b)))))

(defun rsxspv-u32-of (rs f)
  "the bits of the f32 id F as a u32 id"
  (declare (type rsx-shade rs) (type u32 f))
  (let ((sh (rss-sh rs)))
    (isa.spirv:spv-op (isa.spirv::sps-m sh) OpBitcast (isa.spirv::sps-t-u32 sh) :new f)))

(defun rsxspv-f32-of (rs u)
  (declare (type rsx-shade rs) (type u32 u))
  (let ((sh (rss-sh rs)))
    (isa.spirv:spv-op (isa.spirv::sps-m sh) OpBitcast (isa.spirv::sps-t-f32 sh) :new u)))

;;; ---- conditions ----------------------------------------------------------------------------------

(defun rsxspv-lanes (rs cc-reg sel lt eq gt)
  "the v4bool of a condition on condition register CC-REG swizzled by SEL; 0 for always"
  (declare (type rsx-shade rs) (type u1 cc-reg lt eq gt) (type (unsigned-byte 8) sel))
  (let ((sh (rss-sh rs)))
    (if (= (+ lt eq gt) 3)
        0
        (isa.spirv::sps-cond-lanes sh (isa.spirv::sps-swizzle sh (isa.spirv::sps-load sh 1 cc-reg) sel) lt eq gt))))

(defun rsxspv-any (rs lanes)
  "a bool id: any lane of LANES (0: always true)"
  (declare (type rsx-shade rs) (type u32 lanes))
  (if (= lanes 0) (isa.spirv::sps-const (rss-sh rs) 4 1) (isa.spirv::sps-any (rss-sh rs) lanes)))

(defun rsxspv-write-cond (condp code ccreg csel)
  "a write's condition, packed: CONDP (0: none), its CODE (SHADE-COND-LANE), the condition register, its swizzle"
  (declare (type u1 condp ccreg) (type (unsigned-byte 3) code) (type (unsigned-byte 8) csel))
  (logior (ash condp 12) (ash code 9) (ash ccreg 8) csel))

(defun rsxspv-merge (rs old v mask wc)
  "the register OLD (an id) with V written in the lanes of MASK where the write condition WC holds
   (RSXSPV-VEC-SHADE-WRITE-MERGE: SHADE-WRITE-MERGE as matched)"
  (declare (type rsx-shade rs) (type u32 old v wc) (type (unsigned-byte 4) mask))
  (let* ((sh (rss-sh rs)) (condp (ldb (byte 1 12) wc)) (code (ldb (byte 3 9) wc))
         ;; the condition register only where the condition is read
         (cc (if (and (= condp 1) (/= code 0) (/= code 7)) (isa.spirv::sps-load sh 1 (ldb (byte 1 8) wc)) old)))
    (rsxspv-vec-shade-write-merge sh old v mask cc (ldb (byte 8 0) wc) code condp)))

(defun rsxspv-store (rs bank i v mask wc)
  "register I of BANK := V in the lanes of MASK where the write condition WC holds (RSXSPV-MERGE)"
  (declare (type rsx-shade rs) (type u8 bank) (type u32 i v wc) (type (unsigned-byte 4) mask))
  (let ((sh (rss-sh rs)))
    (isa.spirv::sps-store sh bank i (rsxspv-merge rs (isa.spirv::sps-load sh bank i) v mask wc))
    nil))

;;; ---- the vertex program --------------------------------------------------------------------------

(defun rsxspv-vp-src (rs insn k)
  "source K of the VP instruction INSN as a vec4 id (VP-OPERAND)"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type (unsigned-byte 2) k))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh))
         (operand (ldb (byte 17 (case k (0 55) (1 38) (otherwise 21))) insn))
         (abs (ldb (byte 1 (+ 117 k)) insn))
         (csrc (ldb (byte 10 76) insn))
         (raw (case (ldb (byte 2 0) operand)
                (1 (isa.spirv::sps-load sh 0 (ldb (byte 6 2) operand)))
                (2 (isa.spirv::sps-input sh (ldb (byte 4 72) insn)))
                (3 (cond ((= (ldb (byte 1 1) insn) 1)
                          (let* ((a (isa.spirv:spv-op m OpLoad (isa.spirv::sps-t-v4i32 sh) :new
                                                      (isa.spirv::sps-addr-var sh (ldb (byte 1 120) insn))))
                                 (c (isa.spirv:spv-op m OpCompositeExtract (isa.spirv::sps-t-i32 sh) :new a
                                                      (ldb (byte 2 96) insn)))
                                 (i (isa.spirv:spv-op m OpIAdd (isa.spirv::sps-t-i32 sh) :new c (isa.spirv::sps-i32 sh csrc)))
                                 (i (isa.spirv:spv-op m OpBitwiseAnd (isa.spirv::sps-t-i32 sh) :new i
                                                      (isa.spirv::sps-i32 sh 511))))
                            (isa.spirv::sps-uniform sh 0 i)))
                         ((< csrc 468) (isa.spirv::sps-uniform sh 0 (isa.spirv::sps-i32 sh csrc)))
                         (t (isa.spirv::sps-splat sh 0.0))))
                (otherwise (isa.spirv::sps-splat sh 0.0)))))
    (rsxspv-vec-vp-operand-value sh raw (isa.rsx:vp-swizzle-sel operand) abs (ldb (byte 1 16) operand))))

(defun rsxspv-vp-lanes (rs insn)
  "the condition of a conditional write, or 0 (always)"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn))
  (let ((c (ldb (byte 3 106) insn)))
    (if (= (ldb (byte 1 109) insn) 0)
        0
        (rsxspv-lanes rs (ldb (byte 1 121) insn) (isa.rsx::vp-cond-sel insn) (ldb (byte 1 0) c) (ldb (byte 1 1) c)
                      (ldb (byte 1 2) c)))))

(defun rsxspv-vp-write (rs insn v sca)
  "VP-WRITE-VEC (SCA 0) or VP-WRITE-SCA (SCA 1) of the value id V"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type u32 v) (type u1 sca))
  (let* ((sh (rss-sh rs))
         (v (if (= (ldb (byte 1 122) insn) 1) (isa.spirv::sps-sat sh v) v))
         (at (if (= sca 1) 17 13))
         (mask (logior (ldb (byte 1 (+ at 3)) insn) (ash (ldb (byte 1 (+ at 2)) insn) 1)
                       (ash (ldb (byte 1 (+ at 1)) insn) 2) (ash (ldb (byte 1 at) insn) 3)))
         (lanes (rsxspv-write-cond (ldb (byte 1 109) insn) (ldb (byte 3 106) insn) (ldb (byte 1 121) insn)
                                   (isa.rsx::vp-cond-sel insn)))
         (dst (ldb (byte 5 2) insn)) (vres (ldb (byte 1 126) insn)) (ccs (ldb (byte 1 121) insn)))
    (if (= sca 0)
        (let ((dtmp (ldb (byte 6 111) insn)))
          (unless (= dtmp 63) (rsxspv-store rs 0 dtmp v mask lanes))
          (when (and (= vres 1) (< dst 16)) (rsxspv-store rs 2 dst v mask lanes))
          (when (and (= dtmp 63) (= vres 0)) (rsxspv-store rs 1 ccs v mask lanes)))
        (let ((stmp (ldb (byte 6 7) insn)))
          (cond ((/= stmp 63) (rsxspv-store rs 0 stmp v mask lanes))
                ((= vres 0) (when (< dst 16) (rsxspv-store rs 2 dst v mask lanes)))
                (t (rsxspv-store rs 1 ccs v mask lanes)))))
    nil))

(defun rsxspv-vp-arl (rs insn s0)
  "ARL: address register (dtmp bit 0) := floor(source 0) as integers, masked"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type u32 s0))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (ty (isa.spirv::sps-t-v4i32 sh))
         (r (ldb (byte 1 111) insn)) (var (isa.spirv::sps-addr-var sh r))
         (new (isa.spirv:spv-op m OpConvertFToS ty :new (isa.spirv::sps-glsl sh Floor (rsxspv-type rs) s0)))
         (old (isa.spirv:spv-op m OpLoad ty :new var))
         (mask (logior (ldb (byte 1 16) insn) (ash (ldb (byte 1 15) insn) 1) (ash (ldb (byte 1 14) insn) 2)
                       (ash (ldb (byte 1 13) insn) 3)))
         (merged (isa.spirv:spv-op m OpVectorShuffle ty :new old new (if (logbitp 0 mask) 4 0) (if (logbitp 1 mask) 5 1)
                                   (if (logbitp 2 mask) 6 2) (if (logbitp 3 mask) 7 3)))
         (lanes (rsxspv-vp-lanes rs insn)))
    (isa.spirv:spv-op m OpStore var (if (= lanes 0) merged (isa.spirv:spv-op m OpSelect ty :new lanes merged old)))
    nil))

(defun rsxspv-vp-param (rs k)
  "component K of the vertex parameters (c[512]) as an f32 id"
  (declare (type rsx-shade rs) (type (unsigned-byte 2) k))
  (let ((sh (rss-sh rs)))
    (isa.spirv::sps-component sh (isa.spirv::sps-uniform sh 0 (isa.spirv::sps-i32 sh +rsx-vp-params+)) k)))

(defun rsxspv-vp-vec-hand (rs insn index s0 s1 s2)
  "the hand-written vector operations -> a result id, 0 when nothing is written"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type s32 index) (type u32 s0 s1 s2) (ignorable s2))
  (let ((sh (rss-sh rs)))
    (rsx-case isa.rsx::rsx-vpv index
      (vdp3 (isa.spirv::sps-splat-of sh (isa.spirv::sps-dot sh 3 s0 s1)))
      (vdp4 (isa.spirv::sps-splat-of sh (isa.spirv::sps-dot sh 4 s0 s1)))
      (vdph (isa.spirv::sps-splat-of sh (rsxspv-fop rs 0 (isa.spirv::sps-dot sh 3 s0 s1) (isa.spirv::sps-component sh s1 3))))
      (vdst (isa.spirv::sps-vec4-of sh (isa.spirv::sps-f32 sh 1.0)
                                    (rsxspv-fop rs 2 (isa.spirv::sps-component sh s0 1) (isa.spirv::sps-component sh s1 1))
                                    (isa.spirv::sps-component sh s0 2) (isa.spirv::sps-component sh s1 3)))
      (vtxl (let* ((unit (ldb (byte 2 40) insn)) (kind (aref (rsk-vtex-kind (rss-key rs)) unit)))
              (setf (rss-sampler-mask rs) (logior (rss-sampler-mask rs) (ash 1 (+ 16 unit))))
              (isa.spirv::sps-sample sh (+ 16 unit) (rsxspv-kind-dim kind) s0 (gfx-code shade-lod explicit)
                                     (isa.spirv::sps-component sh s0 3) 0 0 (rsxspv-kind-flags kind))))
      (otherwise 0))))

(defun rsxspv-vp-sca-hand (rs insn index s2)
  "the hand-written scalar operations (not control flow) -> a result id, 0 when nothing is written"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type s32 index) (type u32 s2) (ignorable insn))
  (let* ((sh (rss-sh rs)) (x (isa.spirv::sps-component sh s2 0)))
    (rsx-case isa.rsx::rsx-vps index
      (sexp (let* ((f (isa.spirv::sps-glsl sh Floor (isa.spirv::sps-t-f32 sh) x)))
              (isa.spirv::sps-vec4-of sh (isa.spirv::sps-glsl sh Exp2 (isa.spirv::sps-t-f32 sh) f) (rsxspv-fop rs 1 x f)
                                      (isa.spirv::sps-glsl sh Exp2 (isa.spirv::sps-t-f32 sh) x) (isa.spirv::sps-f32 sh 1.0))))
      (slog (let* ((a (isa.spirv::sps-glsl sh FAbs (isa.spirv::sps-t-f32 sh) x))
                   (l (isa.spirv::sps-glsl sh Log2 (isa.spirv::sps-t-f32 sh) a))
                   (e (isa.spirv::sps-glsl sh Floor (isa.spirv::sps-t-f32 sh) l)))
              (isa.spirv::sps-vec4-of sh e (rsxspv-fop rs 3 a (isa.spirv::sps-glsl sh Exp2 (isa.spirv::sps-t-f32 sh) e)) l
                                      (isa.spirv::sps-f32 sh 1.0))))
      (slit (rsxspv-lit rs s2))
      (otherwise 0))))

(defun rsxspv-lit (rs s)
  "LIT: (1, max(x,0), x > 0 ? max(y,0)^w : 0, 1), w clamped to +-127.9961"
  (declare (type rsx-shade rs) (type u32 s))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (f (isa.spirv::sps-t-f32 sh))
         (x (isa.spirv::sps-component sh s 0)) (zero (isa.spirv::sps-f32 sh 0.0))
         (y (isa.spirv::sps-glsl sh FMax f (isa.spirv::sps-component sh s 1) zero))
         (w (isa.spirv::sps-glsl sh FClamp f (isa.spirv::sps-component sh s 3) (isa.spirv::sps-f32 sh -127.9961)
                                 (isa.spirv::sps-f32 sh 127.9961)))
         (pos (isa.spirv:spv-op m OpFOrdGreaterThan (isa.spirv::sps-t-bool sh) :new x zero))
         (p (isa.spirv::sps-glsl sh Pow f y w)))
    (isa.spirv::sps-vec4-of sh (isa.spirv::sps-f32 sh 1.0) (isa.spirv:spv-op m OpSelect f :new pos x zero)
                            (isa.spirv:spv-op m OpSelect f :new pos p zero) (isa.spirv::sps-f32 sh 1.0))))

(defun rsxspv-kind-dim (kind)
  "the shade-dim of a texture kind (none 0, 2d 1, 3d 2, cube 3, 2d-shadow 4, cube-shadow 5)"
  (declare (type u8 kind))
  (case kind (2 (gfx-code shade-dim dim-3d)) ((3 5) (gfx-code shade-dim dim-cube)) (otherwise (gfx-code shade-dim dim-2d))))

(defun rsxspv-kind-flags (kind)
  (declare (type u8 kind))
  (if (or (= kind 4) (= kind 5)) +shade-sample-shadow+ 0))

(defun rsxspv-vp-sources (rs insn uses)
  "the source ids an operation reads (USES: bit k = source k; 0 for the others)"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type u8 uses))
  (values (if (logbitp 0 uses) (rsxspv-vp-src rs insn 0) 0)
          (if (logbitp 1 uses) (rsxspv-vp-src rs insn 1) 0)
          (if (logbitp 2 uses) (rsxspv-vp-src rs insn 2) 0)))

(defun rsxspv-vp-insn (rs insn)
  "one VP instruction's vector and scalar operations (control flow: RSXSPV-VP-FLOW)"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn))
  (unless (and (= (ldb (byte 1 109) insn) 1) (= (ldb (byte 3 106) insn) 0))
    (let ((vi (isa.rsx:vp-decode-vec insn)) (si (isa.rsx:vp-decode-sca insn)))
      (cond ((< vi 0) (setf (rss-failures rs) (+ (rss-failures rs) 1)))
            ((= vi (rsx-index isa.rsx::rsx-vpv vnop)) nil)
            ((= vi (rsx-index isa.rsx::rsx-vpv varl)) (rsxspv-vp-arl rs insn (rsxspv-vp-src rs insn 0)))
            (t (let ((uses (rsxspv-uses-rsx-vpv vi)) (s0 0) (s1 0) (s2 0))
                 (declare (type u32 s0 s1 s2))
                 (setq s0 (if (logbitp 0 uses) (rsxspv-vp-src rs insn 0) 0)
                       s1 (if (logbitp 1 uses) (rsxspv-vp-src rs insn 1) 0)
                       s2 (if (logbitp 2 uses) (rsxspv-vp-src rs insn 2) 0))
                 (let ((v (rsxspv-plan-rsx-vpv (rss-sh rs) vi s0 s1 s2)))
                   (when (= v 0) (setq v (rsxspv-vp-vec-hand rs insn vi s0 s1 s2)))
                   (if (= v 0)
                       (setf (rss-failures rs) (+ (rss-failures rs) 1))
                       (rsxspv-vp-write rs insn v 0))))))
      (cond ((< si 0) (setf (rss-failures rs) (+ (rss-failures rs) 1)))
            ((or (= si (rsx-index isa.rsx::rsx-vps snop)) (rsxspv-vp-flow-p si)) nil)
            ((or (= si (rsx-index isa.rsx::rsx-vps spsh)) (= si (rsx-index isa.rsx::rsx-vps spop)))
             (setf (rss-failures rs) (+ (rss-failures rs) 1)))
            (t (let* ((s2 (rsxspv-vp-src rs insn 2))
                      (v (rsxspv-plan-rsx-vps (rss-sh rs) si 0 0 s2)))
                 (when (= v 0) (setq v (rsxspv-vp-sca-hand rs insn si s2)))
                 (if (= v 0)
                     (setf (rss-failures rs) (+ (rss-failures rs) 1))
                     (rsxspv-vp-write rs insn v 1)))))))
  nil)

(defun rsxspv-vp-flow-p (si)
  (declare (type s32 si))
  (rsx-case isa.rsx::rsx-vps si ((sbra sbri scal scli sret sbrb sclb) t) (otherwise nil)))

;;; control flow: the scan

(defun rsxspv-vp-scan (rs program start)
  "mark the slots reachable from START, the block leaders, whether the program branches"
  (declare (type rsx-shade rs) (type (simple-array (unsigned-byte 32) (2176)) program) (type u32 start))
  (let ((work (rss-work rs)) (n 1) (bra 0))
    (declare (type u32 n) (type u1 bra))
    (dotimes (i 544) (setf (aref (rss-reach rs) i) 0 (aref (rss-leader rs) i) 0))
    (setf (rss-flow rs) 0 (aref work 0) (min start 543) (aref (rss-leader rs) (min start 543)) 1)
    (loop
      (when (= n 0) (return))
      (setq n (- n 1))
      (let ((s (aref work n)))
        (loop
          (when (or (>= s 544) (= (aref (rss-reach rs) s) 1)) (return))
          (setf (aref (rss-reach rs) s) 1)
          (let* ((insn (isa.rsx:vp-word program s)) (si (isa.rsx:vp-decode-sca insn))
                 (never (and (= (ldb (byte 1 109) insn) 1) (= (ldb (byte 3 106) insn) 0))))
            (when (and (not never) (rsxspv-vp-flow-p si))
              (setf (rss-flow rs) 1)
              (when (< (+ s 1) 544) (setf (aref (rss-leader rs) (+ s 1)) 1))
              (rsx-case isa.rsx::rsx-vps si
                (sbra (setq bra 1))
                ((sbri scal scli sbrb sclb)
                 (let ((target (isa.rsx:vp-target insn)))
                   (when (and (< target 544) (< n 64))
                     (setf (aref (rss-leader rs) target) 1 (aref work n) target)
                     (setq n (+ n 1)))))
                (otherwise nil)))
            (when (= (ldb (byte 1 0) insn) 1) (return))
            (setq s (+ s 1))))))
    ;; a branch to the address register can go anywhere reachable: every slot leads
    (when (= bra 1)
      (dotimes (i 544) (when (= (aref (rss-reach rs) i) 1) (setf (aref (rss-leader rs) i) 1))))
    nil))

(defun rsx-vp-hash (program start)
  "the hash of the vertex program from START: its reachable instructions (straight from START
   to the end bit, and the blocks branches reach) and START"
  (declare (type (simple-array (unsigned-byte 32) (2176)) program) (type u32 start))
  (let ((h (rsx-mix #xCBF29CE484222325 start)) (s start) (n 0))
    (declare (type (unsigned-byte 64) h) (type u32 s n))
    ;; straight from start; branches outside are rare and hashed when the scan meets them (the slots are fixed by then)
    (loop
      (when (or (>= s 544) (>= n 544)) (return h))
      (dotimes (k 4) (setq h (rsx-mix h (aref program (+ (* 4 s) k)))))
      (let ((insn (isa.rsx:vp-word program s)))
        (when (rsxspv-vp-flow-p (isa.rsx:vp-decode-sca insn))
          ;; mix the code at the target too: a subroutine below start
          (let ((t2 (isa.rsx:vp-target insn)))
            (when (< t2 544) (dotimes (k 4) (setq h (rsx-mix h (aref program (+ (* 4 t2) k))))))))
        (when (= (ldb (byte 1 0) insn) 1) (return h)))
      (setq s (+ s 1) n (+ n 1)))))

;;; control flow: the dispatcher

(defun rsxspv-vp-pc-store (rs value)
  (declare (type rsx-shade rs) (type u32 value))
  (isa.spirv:spv-op (isa.spirv::sps-m (rss-sh rs)) OpStore (rss-pc-var rs) value)
  nil)

(defun rsxspv-vp-flow (rs insn slot)
  "the control of the block's last instruction SLOT: the program counter (and stack) for the next block"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type u32 slot))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (si (isa.rsx:vp-decode-sca insn))
         (i32 (isa.spirv::sps-t-i32 sh)) (bool (isa.spirv::sps-t-bool sh))
         (next (isa.spirv::sps-i32 sh (+ slot 1)))
         (target (isa.spirv::sps-i32 sh (isa.rsx:vp-target insn)))
         (never (and (= (ldb (byte 1 109) insn) 1) (= (ldb (byte 3 106) insn) 0)))
         (c (if never
                (isa.spirv::sps-const sh 4 0)
                (rsx-case isa.rsx::rsx-vps si
                  ((sbrb sclb)
                   (let* ((src2 (ldb (byte 17 21) insn))
                          (bits (isa.spirv:spv-op m OpBitcast i32 :new (rsxspv-vp-param rs 1)))
                          (bit (isa.spirv:spv-op m OpBitwiseAnd i32 :new
                                                 (isa.spirv:spv-op m OpShiftRightLogical i32 :new bits
                                                                   (isa.spirv::sps-i32 sh (ldb (byte 5 2) src2)))
                                                 (isa.spirv::sps-i32 sh 1))))
                     (isa.spirv:spv-op m OpIEqual bool :new bit (isa.spirv::sps-i32 sh (ldb (byte 1 7) src2)))))
                  (otherwise
                   (let ((cnd (ldb (byte 3 106) insn)))
                     (cond ((= cnd 7) (isa.spirv::sps-const sh 4 1))
                           ((= cnd 0) (isa.spirv::sps-const sh 4 0))
                           (t (isa.spirv::sps-any sh (rsxspv-lanes rs (ldb (byte 1 121) insn) (isa.rsx::vp-cond-sel insn)
                                                                   (ldb (byte 1 0) cnd) (ldb (byte 1 1) cnd)
                                                                   (ldb (byte 1 2) cnd)))))))))))
    (rsx-case isa.rsx::rsx-vps si
      ((sbri sbrb) (rsxspv-vp-pc-store rs (isa.spirv:spv-op m OpSelect i32 :new c target next)))
      (sbra (let* ((a (isa.spirv:spv-op m OpLoad (isa.spirv::sps-t-v4i32 sh) :new
                                        (isa.spirv::sps-addr-var sh (ldb (byte 1 120) insn))))
                   (ax (isa.spirv:spv-op m OpCompositeExtract i32 :new a 0)))
              (rsxspv-vp-pc-store rs (isa.spirv:spv-op m OpSelect i32 :new c ax next))))
      ((scal scli sclb)
       (let* ((sp (isa.spirv:spv-op m OpLoad i32 :new (rss-sp-var rs)))
              (at (isa.spirv::sps-glsl sh SMin i32 sp (isa.spirv::sps-i32 sh 15))))
         (isa.spirv:spv-op m OpStore (isa.spirv:spv-op m OpAccessChain (rss-ptr-i32 rs) :new (rss-stack-var rs) at) next)
         (isa.spirv:spv-op m OpStore (rss-sp-var rs)
                           (isa.spirv:spv-op m OpSelect i32 :new c
                                             (isa.spirv:spv-op m OpIAdd i32 :new sp (isa.spirv::sps-i32 sh 1)) sp))
         (rsxspv-vp-pc-store rs (isa.spirv:spv-op m OpSelect i32 :new c target next))))
      (sret
       (let* ((sp (isa.spirv:spv-op m OpLoad i32 :new (rss-sp-var rs)))
              (empty (isa.spirv:spv-op m OpSLessThanEqual bool :new sp (isa.spirv::sps-i32 sh 0)))
              (pop (isa.spirv:spv-op m OpLogicalAnd bool :new c (isa.spirv:spv-op m OpLogicalNot bool :new empty)))
              (end (isa.spirv:spv-op m OpLogicalAnd bool :new c empty))
              (below (isa.spirv::sps-glsl sh SMax i32 (isa.spirv:spv-op m OpISub i32 :new sp (isa.spirv::sps-i32 sh 1))
                                          (isa.spirv::sps-i32 sh 0)))
              (top (isa.spirv:spv-op m OpLoad i32 :new
                                     (isa.spirv:spv-op m OpAccessChain (rss-ptr-i32 rs) :new (rss-stack-var rs) below))))
         (isa.spirv:spv-op m OpStore (rss-sp-var rs) (isa.spirv:spv-op m OpSelect i32 :new pop below sp))
         (isa.spirv:spv-op m OpStore (rss-done-var rs)
                           (isa.spirv:spv-op m OpLogicalOr bool :new end
                                             (isa.spirv:spv-op m OpLoad bool :new (rss-done-var rs))))
         (rsxspv-vp-pc-store rs (isa.spirv:spv-op m OpSelect i32 :new pop top next))))
      (otherwise (rsxspv-vp-pc-store rs next)))
    nil))

(defun rsxspv-vp-dispatcher (rs program start)
  "the program as a loop over a switch on the program counter, one case per block"
  (declare (type rsx-shade rs) (type (simple-array (unsigned-byte 32) (2176)) program) (type u32 start))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (i32 (isa.spirv::sps-t-i32 sh)) (bool (isa.spirv::sps-t-bool sh))
         (arr (isa.spirv:spv-op m OpTypeArray :new i32 (isa.spirv::sps-u32 sh 16)))
         (header (isa.spirv::spv-id m)) (body (isa.spirv::spv-id m)) (cont (isa.spirv::spv-id m))
         (merge (isa.spirv::spv-id m)) (swm (isa.spirv::spv-id m)))
    (setf (rss-ptr-i32 rs) (isa.spirv::sps-p-priv-i32 sh)
          (rss-pc-var rs) (isa.spirv::sps-private-init sh (isa.spirv::sps-p-priv-i32 sh) (isa.spirv::sps-i32 sh start))
          (rss-done-var rs) (isa.spirv::sps-private-init sh (isa.spirv::sps-p-priv-bool sh) (isa.spirv::sps-const sh 4 0))
          (rss-sp-var rs) (isa.spirv::sps-private-init sh (isa.spirv::sps-p-priv-i32 sh) (isa.spirv::sps-i32 sh 0))
          (rss-steps-var rs) (isa.spirv::sps-private-init sh (isa.spirv::sps-p-priv-i32 sh) (isa.spirv::sps-i32 sh 0))
          (rss-stack-var rs) (isa.spirv::sps-private sh (isa.spirv:spv-op m OpTypePointer :new 'Private arr))
          (rss-sw-merge rs) swm)
    (dotimes (i 544)
      (setf (aref (rss-label rs) i) (if (and (= (aref (rss-leader rs) i) 1) (= (aref (rss-reach rs) i) 1)) (isa.spirv::spv-id m) 0)))
    (isa.spirv::sps-branch sh header)
    (isa.spirv::sps-label sh header)
    (isa.spirv:spv-op m OpLoopMerge merge cont 'None)
    (isa.spirv::sps-branch sh body)
    (isa.spirv::sps-label sh body)
    (let ((pc (isa.spirv:spv-op m OpLoad i32 :new (rss-pc-var rs))))
      (isa.spirv:spv-op m OpSelectionMerge swm 'None)
      (let ((at (isa.spirv::spv-open m :code OpSwitch)))
        (isa.spirv::spv-put m :code pc)
        (isa.spirv::spv-put m :code swm)
        (dotimes (i 544)
          (unless (= (aref (rss-label rs) i) 0)
            (isa.spirv::spv-put m :code i)
            (isa.spirv::spv-put m :code (aref (rss-label rs) i))))
        (isa.spirv::spv-close m :code at)))
    ;; the blocks
    (dotimes (i 544)
      (unless (= (aref (rss-label rs) i) 0)
        (isa.spirv::sps-label sh (aref (rss-label rs) i))
        (let ((s i))
          (loop
            (let ((insn (isa.rsx:vp-word program s)))
              (rsxspv-vp-insn rs insn)
              (cond ((rsxspv-vp-flow-p (isa.rsx:vp-decode-sca insn))
                     (rsxspv-vp-flow rs insn s)
                     (when (= (ldb (byte 1 0) insn) 1)
                       (isa.spirv:spv-op m OpStore (rss-done-var rs) (isa.spirv::sps-const sh 4 1)))
                     (return))
                    ((= (ldb (byte 1 0) insn) 1)
                     (isa.spirv:spv-op m OpStore (rss-done-var rs) (isa.spirv::sps-const sh 4 1))
                     (return))
                    ((or (>= (+ s 1) 544) (= (aref (rss-leader rs) (+ s 1)) 1))
                     (rsxspv-vp-pc-store rs (isa.spirv::sps-i32 sh (+ s 1)))
                     (return))))
            (setq s (+ s 1))))
        (isa.spirv::sps-branch sh swm)))
    (isa.spirv::sps-label sh swm)
    (isa.spirv::sps-branch sh cont)
    ;; continue: count the trip (a runaway program ends after 65536 blocks)
    (isa.spirv::sps-label sh cont)
    (let* ((steps (isa.spirv:spv-op m OpIAdd i32 :new (isa.spirv:spv-op m OpLoad i32 :new (rss-steps-var rs))
                                    (isa.spirv::sps-i32 sh 1)))
           (_ (isa.spirv:spv-op m OpStore (rss-steps-var rs) steps))
           (stop (isa.spirv:spv-op m OpLogicalOr bool :new (isa.spirv:spv-op m OpLoad bool :new (rss-done-var rs))
                                   (isa.spirv:spv-op m OpSGreaterThan bool :new steps (isa.spirv::sps-i32 sh 65536)))))
      (declare (ignore _))
      (isa.spirv:spv-op m OpBranchConditional stop merge header)
      (setf (isa.spirv::sps-closed sh) 1))
    (isa.spirv::sps-label sh merge)
    nil))

(defun rsxspv-vp-window (rs pos)
  "the position POS for a Vulkan viewport over the whole pass: the RSX puts
   POS / w * scale + offset in the window and clips to its viewport clip
   (the presenter's scissor), Vulkan clips to [-w, w]. x A.x + w B.x and
   y A.y + w B.y with A = c[513], B = c[514] (z and w kept: 1 1 and 0 0)
   land where the RSX's viewport puts them; a viewport that is the pass
   gives A 1 and B 0, POS itself. The harness reads o[0] as it is."
  (declare (type rsx-shade rs) (type u32 pos))
  (let ((sh (rss-sh rs)))
    (if (= (isa.spirv::sps-harness sh) 1)
        pos
        (let ((a (isa.spirv::sps-uniform sh 0 (isa.spirv::sps-i32 sh (+ +rsx-vp-params+ 1))))
              (b (isa.spirv::sps-uniform sh 0 (isa.spirv::sps-i32 sh (+ +rsx-vp-params+ 2)))))
          (rsxspv-op2 rs 0 (rsxspv-op2 rs 2 pos a)
                      (rsxspv-op2 rs 2 (isa.spirv::sps-swizzle sh pos #b11111111) b))))))

(defun rsxspv-vp-epilogue (rs)
  "o[] to the stage outputs: position, varyings (the output mask's defaults), point size, clip distances"
  (declare (type rsx-shade rs))
  (let* ((sh (rss-sh rs)) (key (rss-key rs)) (mask (rsk-output-mask key))
         (default (isa.spirv::sps-vec4-const sh 0.0 0.0 0.0 1.0)))
    (isa.spirv::sps-output sh 0 (rsxspv-vp-window rs (isa.spirv::sps-load sh 2 0)))
    (dotimes (k 15)
      (let* ((o (+ k 1))
             (bit (case o (1 0) (2 1) (3 2) (4 3) (5 4) (6 13) (15 12) (otherwise (+ o 7)))))
        (isa.spirv::sps-output sh o (if (logbitp bit mask) (isa.spirv::sps-load sh 2 o) default))))
    (isa.spirv::sps-output sh 16 (if (logbitp 5 mask)
                                     (isa.spirv::sps-load sh 2 6)
                                     (isa.spirv::sps-splat-of sh (rsxspv-vp-param rs 0))))
    (dotimes (i 6)
      (let ((mode (ldb (byte 4 (* 4 i)) (rsk-clip-control key))))
        (when (or (= mode 1) (= mode 2))
          (let* ((o (isa.spirv::sps-load sh 2 (if (< i 3) 5 6)))
                 (d (isa.spirv::sps-component sh o (+ 1 (mod i 3))))
                 (d (if (= mode 1) (isa.spirv:spv-op (isa.spirv::sps-m sh) OpFNegate (isa.spirv::sps-t-f32 sh) :new d) d)))
            (isa.spirv::sps-output sh (+ 17 i) (isa.spirv::sps-splat-of sh d))))))
    nil))

(defun rsx-vp-translate (rs program start)
  "the vertex program of PROGRAM (the RSX's 544 x 4 words) from slot START,
   under the key (RSS-KEY), as a SPIR-V module in RSS-WORDS -> its word count (0: failed)"
  (declare (type rsx-shade rs) (type (simple-array (unsigned-byte 32) (2176)) program) (type u32 start))
  (let* ((sh (rss-sh rs)) (f (isa.spirv::sps-iface sh)))
    (setf (rss-failures rs) 0 (rss-sampler-mask rs) 0)
    (isa.spirv::sps-begin sh (gfx-code shade-stage vertex))
    (setf (isa.spirv::sps-harness sh) (rss-harness rs) (isa.spirv::sps-nan-preserve sh) (rsxspv-nan-preserve))
    (dotimes (i 16) (shade-iface-input f i (gfx-code shade-slot attribute) i 0))
    (shade-iface-output f 0 (gfx-code shade-slot position) 0)
    (dotimes (k 15) (shade-iface-output f (+ k 1) (gfx-code shade-slot varying) (+ k 1)))
    (shade-iface-output f 16 (gfx-code shade-slot point-size) 0)
    (dotimes (i 6) (shade-iface-output f (+ 17 i) (gfx-code shade-slot clip-distance) i))
    (setf (aref (sif-bank-size f) 0) (+ +rsx-vp-params+ 4))
    (rsxspv-vp-scan rs program start)
    (if (= (rss-flow rs) 0)
        (let ((s (min start 543)))
          (loop
            (let ((insn (isa.rsx:vp-word program s)))
              (rsxspv-vp-insn rs insn)
              (when (or (= (ldb (byte 1 0) insn) 1) (>= (+ s 1) 544)) (return)))
            (setq s (+ s 1))))
        (rsxspv-vp-dispatcher rs program start))
    (rsxspv-vp-epilogue rs)
    (setf (rss-count rs) (isa.spirv::sps-finish sh (rss-words rs)))
    (rss-count rs)))

;;; ---- the fragment program ------------------------------------------------------------------------

(defun rsxspv-note-use (rs index half)
  "temporary INDEX is read or written as R (HALF 0) or as a half register"
  (declare (type rsx-shade rs) (type u32 index) (type u1 half))
  (let ((n (if (= half 1) (ash index -1) index)))
    (when (< n 48)
      (setf (aref (rss-r-use rs) n) (logior (aref (rss-r-use rs) n) (if (= half 1) 2 1)))))
  nil)

(defun rsxspv-fp-scan (rs address)
  "the program's length, its constants, how each R register is used (R, half, or both)"
  (declare (type rsx-shade rs) (type u32 address))
  (let ((s 0) (key (rss-key rs)))
    (declare (type u32 s))
    (setf (rss-const-count rs) 0)
    (dotimes (i 48) (setf (aref (rss-r-use rs) i) 0))
    (progn
      ;; what the end of the program reads
      (if (logtest (rsk-shader-control key) #x40)
          (progn (rsxspv-note-use rs 0 0) (rsxspv-note-use rs 2 0) (rsxspv-note-use rs 3 0) (rsxspv-note-use rs 4 0))
          (progn (rsxspv-note-use rs 0 1) (rsxspv-note-use rs 4 1) (rsxspv-note-use rs 6 1) (rsxspv-note-use rs 8 1)))
      (when (logtest (rsk-shader-control key) #x0E) (rsxspv-note-use rs 1 0))
      (loop
        (when (>= s 1023) (return))
        (let* ((insn (isa.rsx:fp-fetch address s)) (op (isa.rsx:fp-opcode insn)) (c (isa.rsx:fp-has-constant insn)))
          (unless (isa.rsx:fp-flow-p op)
            (dotimes (k 3)
              (let ((o (ldb (byte 18 (case k (0 64) (1 32) (otherwise 0))) insn)))
                (when (= (ldb (byte 2 0) o) 0) (rsxspv-note-use rs (ldb (byte 6 2) o) (ldb (byte 1 8) o)))))
            (when (= (ldb (byte 1 126) insn) 0) (rsxspv-note-use rs (ldb (byte 6 97) insn) (ldb (byte 1 103) insn))))
          (when (and (= c 1) (< (rss-const-count rs) 252))
            (setf (aref (rss-const-slot rs) (rss-const-count rs)) (+ s 1)
                  (aref (rss-slot-const rs) (+ s 1)) (rss-const-count rs)
                  (rss-const-count rs) (+ (rss-const-count rs) 1)))
          (setq s (+ s 1 c))
          (when (= (ldb (byte 1 96) insn) 1) (return)))))
    (setf (rss-length rs) s)
    nil))

(defun rsx-fp-hash (address)
  "the hash of the fragment program at ADDRESS: its instruction words, the constants left out"
  (declare (type u32 address))
  (let ((h #xCBF29CE484222325) (s 0))
    (declare (type (unsigned-byte 64) h) (type u32 s))
    (loop
      (when (>= s 1023) (return h))
      (let ((insn (isa.rsx:fp-fetch address s)))
        (setq h (rsx-mix (rsx-mix h (ldb (byte 64 64) insn)) (ldb (byte 64 0) insn)))
        (setq s (+ s 1 (isa.rsx:fp-has-constant insn)))
        (when (= (ldb (byte 1 96) insn) 1) (return h))))))

(defun rsxspv-mixed-p (rs n)
  (declare (type rsx-shade rs) (type u32 n))
  (and (< n 48) (= (aref (rss-r-use rs) n) 3)))

(defun rsxspv-h-read-packed (rs h)
  "half register H read from the halves packed in R (h / 2), exactly"
  (declare (type rsx-shade rs) (type u32 h))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (r (isa.spirv::sps-load sh 0 (ash h -1)))
         (k (* 2 (logand h 1)))
         (a (isa.spirv::sps-glsl sh UnpackHalf2x16 (isa.spirv::sps-t-v2f32 sh) (rsxspv-u32-of rs (isa.spirv::sps-component sh r k))))
         (b (isa.spirv::sps-glsl sh UnpackHalf2x16 (isa.spirv::sps-t-v2f32 sh)
                                 (rsxspv-u32-of rs (isa.spirv::sps-component sh r (+ k 1))))))
    (isa.spirv:spv-op m OpVectorShuffle (isa.spirv::sps-t-v4f32 sh) :new a b 0 1 2 3)))

(defun rsxspv-fp-read (rs index half)
  "temporary INDEX, as R or as a half register"
  (declare (type rsx-shade rs) (type u32 index) (type u1 half))
  (let ((sh (rss-sh rs)))
    (cond ((= half 0) (isa.spirv::sps-load sh 0 index))
          ((rsxspv-mixed-p rs (ash index -1)) (rsxspv-h-read-packed rs index))
          (t (isa.spirv::sps-load sh 3 index)))))

(defun rsxspv-fp-write-reg (rs index half v mask lanes)
  (declare (type rsx-shade rs) (type u32 index v lanes) (type u1 half) (type (unsigned-byte 4) mask))
  (let ((sh (rss-sh rs)))
    (cond ((= half 0) (rsxspv-store rs 0 index v mask lanes))
          ((rsxspv-mixed-p rs (ash index -1))
           (unless (= mask 0)
             (let* ((m (isa.spirv::sps-m sh)) (old (rsxspv-h-read-packed rs index))
                    (new (rsxspv-merge rs old v mask lanes))
                    (v2 (isa.spirv::sps-t-v2f32 sh))
                    (pa (rsxspv-f32-of rs (isa.spirv::sps-glsl sh PackHalf2x16 (isa.spirv::sps-t-u32 sh)
                                                              (isa.spirv:spv-op m OpVectorShuffle v2 :new new new 0 1))))
                    (pb (rsxspv-f32-of rs (isa.spirv::sps-glsl sh PackHalf2x16 (isa.spirv::sps-t-u32 sh)
                                                              (isa.spirv:spv-op m OpVectorShuffle v2 :new new new 2 3))))
                    (n (ash index -1)) (k (* 2 (logand index 1)))
                    (r (isa.spirv::sps-load sh 0 n))
                    (r (isa.spirv:spv-op m OpCompositeInsert (isa.spirv::sps-t-v4f32 sh) :new pa r k))
                    (r (isa.spirv:spv-op m OpCompositeInsert (isa.spirv::sps-t-v4f32 sh) :new pb r (+ k 1))))
               (isa.spirv::sps-store sh 0 n r))))
          (t (rsxspv-store rs 3 index v mask lanes)))
    nil))

(defun rsxspv-fp-param (rs k)
  "component K of the fragment parameters u[0] (alpha reference, window height) as an f32 id"
  (declare (type rsx-shade rs) (type (unsigned-byte 2) k))
  (let ((sh (rss-sh rs)))
    (isa.spirv::sps-component sh (isa.spirv::sps-uniform sh 1 (isa.spirv::sps-i32 sh 0)) k)))

(defun rsxspv-fp-input (rs insn index)
  "input INDEX (0 WPOS ... 14 SSA) as the source reads it"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type u32 index))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (key (rss-key rs)))
    (cond ((= index 0)
           (let ((fc (isa.spirv::sps-input sh 0)))
             (if (= (rsk-window-origin key) 1)
                 (isa.spirv:spv-op m OpCompositeInsert (rsxspv-type rs) :new
                                   (rsxspv-fop rs 1 (rsxspv-fp-param rs 1) (isa.spirv::sps-component sh fc 1)) fc 1)
                 fc)))
          ((or (= index 1) (= index 2))
           (let ((front (isa.spirv::sps-input sh index)))
             (isa.spirv::sps-sat sh
                                 (if (= (rsk-two-side key) 1)
                                     (isa.spirv::sps-select sh (isa.spirv:spv-op m OpFOrdGreaterThan (isa.spirv::sps-t-v4bool sh) :new
                                                                                 (isa.spirv::sps-input sh 14) (isa.spirv::sps-splat sh 0.0))
                                                            front (isa.spirv::sps-input sh (+ index 14)))
                                     front))))
          ((and (>= index 4) (<= index 13))
           (let ((v (isa.spirv::sps-input sh index)))
             (if (= (ldb (byte 1 31) insn) 1)
                 (rsxspv-op2 rs 2 v (isa.spirv::sps-splat-of sh (isa.spirv::sps-component sh (isa.spirv::sps-input sh 0) 3)))
                 v)))
          ((or (= index 3) (= index 14)) (isa.spirv::sps-input sh index))
          (t (isa.spirv::sps-splat sh 0.0)))))

(defun rsxspv-fp-indexed-input (rs insn)
  "TEX(aL + areg): the innermost loop's index selects among TEX0..9"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (i32 (isa.spirv::sps-t-i32 sh))
         (l (rss-loops rs))
         (idx (if (= l 0)
                  (isa.spirv::sps-i32 sh 0)
                  (isa.spirv:spv-op m OpLoad i32 :new (aref (rss-loop-index rs) (- l 1)))))
         (i (isa.spirv:spv-op m OpIAdd i32 :new idx (isa.spirv::sps-i32 sh (ldb (byte 11 19) insn))))
         (v (isa.spirv::sps-vec4-const sh 0.0 0.0 0.0 1.0)))
    (dotimes (k 10 v)
      (let ((c (isa.spirv:spv-op m OpIEqual (isa.spirv::sps-t-bool sh) :new i (isa.spirv::sps-i32 sh k))))
        (setq v (isa.spirv:spv-op m OpSelect (rsxspv-type rs) :new
                                  (isa.spirv:spv-op m OpCompositeConstruct (isa.spirv::sps-t-v4bool sh) :new c c c c)
                                  (rsxspv-fp-input rs insn (+ 4 k)) v))))))

(defun rsxspv-fp-src (rs insn k)
  "source K of the FP instruction INSN as a vec4 id (FP-OPERAND)"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type (unsigned-byte 2) k))
  (let* ((sh (rss-sh rs))
         (operand (ldb (byte 18 (case k (0 64) (1 32) (otherwise 0))) insn))
         (type (ldb (byte 2 0) operand)) (index (ldb (byte 6 2) operand)) (fp16 (ldb (byte 1 8) operand))
         (prec (ldb (byte 3 (case k (0 51) (1 54) (otherwise 57))) insn))
         (abs (ldb (byte 1 (case k (0 93) (1 50) (otherwise 18))) insn))
         (raw (case type
                (0 (rsxspv-fp-read rs index fp16))
                (1 (if (= (ldb (byte 1 30) insn) 1)
                       (rsxspv-fp-indexed-input rs insn)
                       (let ((i (ldb (byte 4 109) insn)))
                         (when (or (< i 4) (> i 13)) (setq prec 0))
                         (rsxspv-fp-input rs insn i))))
                (2 (isa.spirv::sps-uniform sh 1 (isa.spirv::sps-i32 sh (+ +rsx-fp-params+
                                                                          (aref (rss-slot-const rs) (+ (rss-pc rs) 1))))))
                (otherwise (isa.spirv::sps-splat sh 0.0))))
         ;; the 3-bit field again: ctil types a variable set in a branch (the inputs' SETQ) as any integer
         (prec (if (and (= type 0) (= fp16 1) (= prec 1)) 0 (ldb (byte 3 0) prec))))
    (rsxspv-vec-fp-operand-value sh raw (ldb (byte 8 9) operand) prec abs (ldb (byte 1 17) operand))))

(defun rsxspv-fp-lanes (rs insn)
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn))
  (rsxspv-lanes rs (ldb (byte 1 95) insn) (ldb (byte 8 85) insn) (ldb (byte 1 82) insn) (ldb (byte 1 83) insn)
                (ldb (byte 1 84) insn)))

(defun rsxspv-fp-result (sh v scale dh prec sat ex)
  "FP-RESULT-LANE on the v4f32 V, step by step"
  (declare (type isa.spirv::spv-shader sh) (type u32 v) (type u8 scale dh prec sat ex))
  (rsxspv-lane-fp-result-precision sh (rsxspv-lane-fp-half-if sh (rsxspv-lane-fp-scale-lane sh v scale) dh) dh prec sat ex))

(defun rsxspv-fp-write (rs insn v)
  "FP-WRITE-RESULT of the value id V"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type u32 v))
  (unless (= (ldb (byte 3 82) insn) 0)
    (let* ((sh (rss-sh rs))
           (lanes (rsxspv-write-cond 1 (ldb (byte 3 82) insn) (ldb (byte 1 95) insn) (ldb (byte 8 85) insn)))
           (scale (ldb (byte 3 60) insn))
           (mask (ldb (byte 4 105) insn)) (ccm (ldb (byte 1 94) insn)) (setcc (ldb (byte 1 104) insn)))
      (if (= (ldb (byte 1 126) insn) 1)
          (when (= setcc 1) (rsxspv-store rs 1 ccm (rsxspv-lane-fp-scale-lane sh v scale) mask lanes))
          (let* ((dh (ldb (byte 1 103) insn)) (op (isa.rsx:fp-opcode insn))
                 (v (rsxspv-fp-result sh v scale dh (ldb (byte 2 118) insn) (ldb (byte 1 127) insn)
                                      (if (isa.rsx::fp-exempt-p op) 1 0))))
            (rsxspv-fp-write-reg rs (ldb (byte 6 97) insn) dh v mask lanes)
            (when (= setcc 1) (rsxspv-store rs 1 ccm v mask lanes))))))
  nil)

(defun rsxspv-kill-if (rs cond)
  "discard the fragment where the bool COND holds (0: always)"
  (declare (type rsx-shade rs) (type u32 cond))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)))
    (if (= cond 0)
        (isa.spirv::sps-kill sh)
        (let ((k (isa.spirv::spv-id m)) (rest (isa.spirv::spv-id m)))
          (isa.spirv::sps-if sh cond k rest rest)
          (isa.spirv::sps-label sh k)
          (isa.spirv::sps-kill sh)
          (isa.spirv::sps-label sh rest)))
    nil))

(defun rsxspv-fp-sample (rs insn coords lod-kind lod dx dy flags)
  "a texture sample of unit tex, with the shader's share of the texture's format (the key's control bits)"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type u32 coords lod dx dy) (type u8 lod-kind flags))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (key (rss-key rs))
         (unit (ldb (byte 4 113) insn)) (kind (aref (rsk-tex-kind key) unit))
         (control (aref (rsk-tex-control key) unit))
         (dim (rsxspv-kind-dim kind)) (flags (logior flags (rsxspv-kind-flags kind))))
    (setf (rss-sampler-mask rs) (logior (rss-sampler-mask rs) (ash 1 unit)))
    (when (logbitp 12 control)
      ;; unnormalised coordinates: divided by the texture's size
      (isa.spirv::sps-sampler sh unit dim (if (logtest flags +shade-sample-shadow+) 1 0))
      (setq coords (rsxspv-op2 rs 3 coords (isa.spirv::sps-texture-size sh unit))))
    (let ((v (isa.spirv::sps-sample sh unit dim coords lod-kind lod dx dy flags)))
      ;; signed: an unsigned byte read as a signed one
      (unless (= (ldb (byte 4 4) control) 0)
        (let* ((b (rsxspv-op2 rs 2 v (isa.spirv::sps-splat sh 255.0)))
               (neg (isa.spirv:spv-op m OpFOrdGreaterThanEqual (isa.spirv::sps-t-v4bool sh) :new b (isa.spirv::sps-splat sh 127.5)))
               (s (isa.spirv::sps-select sh neg (rsxspv-op2 rs 1 b (isa.spirv::sps-splat sh 256.0)) b))
               (s (isa.spirv::sps-glsl sh FMax (rsxspv-type rs) (rsxspv-op2 rs 3 s (isa.spirv::sps-splat sh 127.0))
                                       (isa.spirv::sps-splat sh -1.0))))
          (setq v (isa.spirv::sps-merge sh v s (ldb (byte 4 4) control)))))
      ;; sRGB to linear
      (unless (= (ldb (byte 4 8) control) 0)
        (let* ((lo (rsxspv-op2 rs 3 v (isa.spirv::sps-splat sh 12.92)))
               (hi (isa.spirv::sps-glsl sh Pow (rsxspv-type rs)
                                        (rsxspv-op2 rs 3 (rsxspv-op2 rs 0 v (isa.spirv::sps-splat sh 0.055))
                                                    (isa.spirv::sps-splat sh 1.055))
                                        (isa.spirv::sps-splat sh 2.4)))
               (small (isa.spirv:spv-op m OpFOrdLessThanEqual (isa.spirv::sps-t-v4bool sh) :new v
                                        (isa.spirv::sps-splat sh 0.04045))))
          (setq v (isa.spirv::sps-merge sh v (isa.spirv::sps-select sh small lo hi) (ldb (byte 4 8) control)))))
      ;; expand: x * 2 - 1 (the texture's biased channels; every channel for the instruction's bx2)
      (let ((x (logior (ldb (byte 4 0) control) (if (= (ldb (byte 1 117) insn) 1) 15 0))))
        (unless (= x 0)
          (setq v (isa.spirv::sps-merge sh v (rsxspv-op2 rs 1 (rsxspv-op2 rs 2 v (isa.spirv::sps-splat sh 2.0))
                                                          (isa.spirv::sps-splat sh 1.0))
                                        x))))
      ;; alpha kill
      (when (logbitp 13 control)
        (rsxspv-kill-if rs (isa.spirv:spv-op m OpFOrdEqual (isa.spirv::sps-t-bool sh) :new (isa.spirv::sps-component sh v 3)
                                             (isa.spirv::sps-f32 sh 0.0))))
      v)))

(defun rsxspv-pack (rs u)
  "a packed u32 id as a float in every component"
  (declare (type rsx-shade rs) (type u32 u))
  (isa.spirv::sps-splat-of (rss-sh rs) (rsxspv-f32-of rs u)))

(defun rsxspv-fp-hand (rs insn index s0 s1 s2)
  "the hand-written fragment operations (not flow) -> a result id, 0 when nothing is written"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn) (type s32 index) (type u32 s0 s1 s2))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (v4 (rsxspv-type rs)) (u32 (isa.spirv::sps-t-u32 sh))
         (v2 (isa.spirv::sps-t-v2f32 sh)))
    (rsx-case isa.rsx::rsx-fp index
      (dp2 (isa.spirv::sps-splat-of sh (isa.spirv::sps-dot sh 2 s0 s1)))
      (dp3 (isa.spirv::sps-splat-of sh (isa.spirv::sps-dot sh 3 s0 s1)))
      (dp4 (isa.spirv::sps-splat-of sh (isa.spirv::sps-dot sh 4 s0 s1)))
      (dp2a (isa.spirv::sps-splat-of sh (rsxspv-fop rs 0 (isa.spirv::sps-dot sh 2 s0 s1) (isa.spirv::sps-component sh s2 2))))
      (dst (isa.spirv::sps-vec4-of sh (isa.spirv::sps-f32 sh 1.0)
                                   (rsxspv-fop rs 2 (isa.spirv::sps-component sh s0 1) (isa.spirv::sps-component sh s1 1))
                                   (isa.spirv::sps-component sh s0 2) (isa.spirv::sps-component sh s1 3)))
      ((lit lif) (rsxspv-lit rs s0))
      (ddx (setf (sif-derivatives (isa.spirv::sps-iface sh)) 1) (isa.spirv:spv-op m OpDPdx v4 :new s0))
      (ddy (setf (sif-derivatives (isa.spirv::sps-iface sh)) 1) (isa.spirv:spv-op m OpDPdy v4 :new s0))
      (pk4 (rsxspv-pack rs (isa.spirv::sps-glsl sh PackSnorm4x8 u32 s0)))
      (pkb (rsxspv-pack rs (isa.spirv::sps-glsl sh PackUnorm4x8 u32 s0)))
      (pk2 (rsxspv-pack rs (isa.spirv::sps-glsl sh PackHalf2x16 u32 (isa.spirv:spv-op m OpVectorShuffle v2 :new s0 s0 0 1))))
      (pk16 (rsxspv-pack rs (isa.spirv::sps-glsl sh PackUnorm2x16 u32 (isa.spirv:spv-op m OpVectorShuffle v2 :new s0 s0 0 1))))
      (up4 (isa.spirv::sps-glsl sh UnpackSnorm4x8 v4 (rsxspv-u32-of rs (isa.spirv::sps-component sh s0 0))))
      (upb (isa.spirv::sps-glsl sh UnpackUnorm4x8 v4 (rsxspv-u32-of rs (isa.spirv::sps-component sh s0 0))))
      (up2 (let ((h (isa.spirv::sps-glsl sh UnpackHalf2x16 v2 (rsxspv-u32-of rs (isa.spirv::sps-component sh s0 0)))))
             (isa.spirv:spv-op m OpVectorShuffle v4 :new h h 0 1 0 1)))
      (up16 (let ((h (isa.spirv::sps-glsl sh UnpackUnorm2x16 v2 (rsxspv-u32-of rs (isa.spirv::sps-component sh s0 0)))))
              (isa.spirv:spv-op m OpVectorShuffle v4 :new h h 0 1 0 1)))
      (pkg (let* ((c (isa.spirv::sps-sat sh s0))
                  (lo (rsxspv-op2 rs 2 c (isa.spirv::sps-splat sh 12.92)))
                  (hi (rsxspv-op2 rs 1 (rsxspv-op2 rs 2 (isa.spirv::sps-splat sh 1.055)
                                                   (isa.spirv::sps-glsl sh Pow v4 c (isa.spirv::sps-splat sh 0.41666666)))
                                  (isa.spirv::sps-splat sh 0.055)))
                  (small (isa.spirv:spv-op m OpFOrdLessThanEqual (isa.spirv::sps-t-v4bool sh) :new c
                                           (isa.spirv::sps-splat sh 0.0031308)))
                  (e (isa.spirv::sps-merge sh s0 (isa.spirv::sps-select sh small lo hi) 7)))
             (rsxspv-pack rs (isa.spirv::sps-glsl sh PackUnorm4x8 u32 e))))
      (upg (let* ((u (isa.spirv::sps-glsl sh UnpackUnorm4x8 v4 (rsxspv-u32-of rs (isa.spirv::sps-component sh s0 0))))
                  (lo (rsxspv-op2 rs 3 u (isa.spirv::sps-splat sh 12.92)))
                  (hi (isa.spirv::sps-glsl sh Pow v4 (rsxspv-op2 rs 3 (rsxspv-op2 rs 0 u (isa.spirv::sps-splat sh 0.055))
                                                                 (isa.spirv::sps-splat sh 1.055))
                                           (isa.spirv::sps-splat sh 2.4)))
                  (small (isa.spirv:spv-op m OpFOrdLessThanEqual (isa.spirv::sps-t-v4bool sh) :new u
                                           (isa.spirv::sps-splat sh 0.04045))))
             (isa.spirv::sps-merge sh u (isa.spirv::sps-select sh small lo hi) 7)))
      (bem (let ((a (isa.spirv::sps-swizzle sh s0 #b01000100))
                 (b0 (isa.spirv::sps-swizzle sh s1 0)) (c0 (isa.spirv::sps-swizzle sh s2 #b10001000))
                 (b1 (isa.spirv::sps-swizzle sh s1 #b01010101)) (c1 (isa.spirv::sps-swizzle sh s2 #b11011101)))
             (rsxspv-op2 rs 0 (rsxspv-op2 rs 0 a (rsxspv-op2 rs 2 b0 c0)) (rsxspv-op2 rs 2 b1 c1))))
      (refl (let* ((k (rsxspv-fop rs 3 (rsxspv-fop rs 2 (isa.spirv::sps-f32 sh 2.0) (isa.spirv::sps-dot sh 3 s0 s1))
                                  (isa.spirv::sps-dot sh 3 s0 s0))))
              (rsxspv-op2 rs 1 s1 (rsxspv-op2 rs 2 (isa.spirv::sps-splat-of sh k) s0))))
      (nrm (let* ((l (isa.spirv:spv-op m OpExtInst (isa.spirv::sps-t-f32 sh) :new (isa.spirv::sps-glsl-set sh)
                                       (isa.spirv::glsl-inst Sqrt) (isa.spirv::sps-dot sh 3 s0 s0)))
                  (n (rsxspv-op2 rs 3 s0 (isa.spirv::sps-splat-of sh l)))
                  (n (isa.spirv::sps-swizzle sh n #b10100100))
                  (pos (isa.spirv:spv-op m OpFOrdGreaterThan (isa.spirv::sps-t-bool sh) :new l (isa.spirv::sps-f32 sh 0.0))))
             (isa.spirv::sps-select sh (isa.spirv:spv-op m OpCompositeConstruct (isa.spirv::sps-t-v4bool sh) :new pos pos pos pos)
                                    n (isa.spirv::sps-swizzle sh s0 #b10100100))))
      (tex (rsxspv-fp-sample rs insn s0 (gfx-code shade-lod implicit) 0 0 0 0))
      (txp (rsxspv-fp-sample rs insn s0 (gfx-code shade-lod implicit) 0 0 0 +shade-sample-project+))
      (txd (rsxspv-fp-sample rs insn s0 (gfx-code shade-lod gradient) 0 s1 s2 0))
      (txl (rsxspv-fp-sample rs insn s0 (gfx-code shade-lod explicit) (isa.spirv::sps-component sh s1 0) 0 0 0))
      (txb (rsxspv-fp-sample rs insn s0 (gfx-code shade-lod bias) (isa.spirv::sps-component sh s1 0) 0 0 0))
      (otherwise 0))))

(defun rsxspv-fp-insn (rs insn)
  "one FP operation (not flow)"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn))
  (let ((index (isa.rsx:fp-decode insn)))
    (cond ((< index 0) (setf (rss-failures rs) (+ (rss-failures rs) 1)))
          ((rsx-case isa.rsx::rsx-fp index ((nop fenct fencb cal) t) (otherwise nil)) nil)
          ((= (ldb (byte 3 82) insn) 0) nil)  ; never executes
          ((= index (rsx-index isa.rsx::rsx-fp kil))
           (rsxspv-kill-if rs (let ((l (rsxspv-fp-lanes rs insn))) (if (= l 0) 0 (isa.spirv::sps-any (rss-sh rs) l)))))
          (t (let* ((uses (rsxspv-uses-rsx-fp index))
                    (s0 (if (logbitp 0 uses) (rsxspv-fp-src rs insn 0) 0))
                    (s1 (if (logbitp 1 uses) (rsxspv-fp-src rs insn 1) 0))
                    (s2 (if (logbitp 2 uses) (rsxspv-fp-src rs insn 2) 0))
                    (v (rsxspv-plan-rsx-fp (rss-sh rs) index s0 s1 s2)))
               (when (= v 0) (setq v (rsxspv-fp-hand rs insn index s0 s1 s2)))
               (if (= v 0)
                   (setf (rss-failures rs) (+ (rss-failures rs) 1))
                   (rsxspv-fp-write rs insn v))))))
  nil)

(defun rsxspv-fp-flow-cond (rs insn)
  "a flow operation's condition: 0 always, 1 never, else a bool id"
  (declare (type rsx-shade rs) (type (unsigned-byte 128) insn))
  (let ((bits (ldb (byte 3 82) insn)))
    (cond ((= bits 7) 0)
          ((= bits 0) 1)
          (t (isa.spirv::sps-any (rss-sh rs) (rsxspv-fp-lanes rs insn))))))

(defun rsxspv-exit-if (rs cond kind)
  "leave where COND holds (0 always): KIND 0 break the innermost loop, 1 return -> 1 when the block is closed"
  (declare (type rsx-shade rs) (type u32 cond) (type u8 kind))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (l (rss-loops rs)))
    (cond ((and (= kind 0) (= l 0)) 0)
          ((= cond 1) 0)
          ((= cond 0) (rsxspv-leave rs kind) 1)
          (t (let ((x (isa.spirv::spv-id m)) (rest (isa.spirv::spv-id m)))
               (isa.spirv::sps-if sh cond x rest rest)
               (isa.spirv::sps-label sh x)
               (rsxspv-leave rs kind)
               (isa.spirv::sps-label sh rest)
               0)))))

(defun rsxspv-leave (rs kind)
  "end the block: KIND 0 a break of the innermost loop, 1 a return"
  (declare (type rsx-shade rs) (type u8 kind))
  (let ((sh (rss-sh rs)))
    (if (= kind 0)
        (isa.spirv::sps-branch sh (aref (rss-loop-merge rs) (- (rss-loops rs) 1)))
        (progn (isa.spirv:spv-op (isa.spirv::sps-m sh) OpReturn) (setf (isa.spirv::sps-closed sh) 1))))
  nil)

(defun rsxspv-fp-range (rs from to)
  "translate slots FROM up to TO (structured: IFE and LOOP recurse) -> 1 when
   the block ends closed (an unconditional break, return, kill or the end)"
  (declare (type rsx-shade rs) (type u32 from to))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (s from) (address (rss-address rs)))
    (declare (type u32 s))
    (loop
      (when (or (>= s to) (>= s (rss-length rs))) (return 0))
      (let* ((insn (isa.rsx:fp-fetch address s)) (index (isa.rsx:fp-decode insn))
             (next (+ s 1 (isa.rsx:fp-has-constant insn))))
        (setf (rss-pc rs) s)
        (rsx-case isa.rsx::rsx-fp index
          (ife
           (let* ((else (ash (ldb (byte 31 32) insn) -2)) (end (ash (ldb (byte 32 0) insn) -2))
                  (c (rsxspv-fp-flow-cond rs insn)))
             (cond ((<= end next) nil)
                   ((= c 0) (when (= (rsxspv-fp-range rs next (min else end)) 1) (return 1)))
                   ((= c 1) (when (= (rsxspv-fp-range rs (min else end) end) 1) (return 1)))
                   (t (let ((then (isa.spirv::spv-id m)) (other (isa.spirv::spv-id m)) (merge (isa.spirv::spv-id m)))
                        (isa.spirv::sps-if sh c then (if (< else end) other merge) merge)
                        (isa.spirv::sps-label sh then)
                        (when (= (rsxspv-fp-range rs next (min else end)) 0) (isa.spirv::sps-branch sh merge))
                        (when (< else end)
                          (isa.spirv::sps-label sh other)
                          (when (= (rsxspv-fp-range rs else end) 0) (isa.spirv::sps-branch sh merge)))
                        (isa.spirv::sps-label sh merge))))
             (setq next (max next end))))
          ((loop rep)
           (let* ((end (ash (ldb (byte 32 0) insn) -2)) (count (ldb (byte 8 34) insn))
                  (start (ldb (byte 8 42) insn)) (step (sext 8 (ldb (byte 8 51) insn)))
                  (c (rsxspv-fp-flow-cond rs insn)) (d (rss-loops rs)) (i32 (isa.spirv::sps-t-i32 sh)))
             (unless (or (<= end next) (= count 0) (= c 1) (>= d 4))
               (let ((after (isa.spirv::spv-id m)) (pre (isa.spirv::spv-id m)) (header (isa.spirv::spv-id m))
                     (body (isa.spirv::spv-id m)) (cont (isa.spirv::spv-id m)) (merge (isa.spirv::spv-id m)))
                 (when (= (aref (rss-loop-count rs) d) 0)
                   (setf (aref (rss-loop-count rs) d) (isa.spirv::sps-private sh (isa.spirv::sps-p-priv-i32 sh))
                         (aref (rss-loop-index rs) d) (isa.spirv::sps-private sh (isa.spirv::sps-p-priv-i32 sh))))
                 (if (= c 0)
                     (isa.spirv::sps-branch sh pre)
                     (isa.spirv::sps-if sh c pre after after))
                 (isa.spirv::sps-label sh pre)
                 (isa.spirv:spv-op m OpStore (aref (rss-loop-count rs) d) (isa.spirv::sps-i32 sh count))
                 (isa.spirv:spv-op m OpStore (aref (rss-loop-index rs) d) (isa.spirv::sps-i32 sh start))
                 (isa.spirv::sps-branch sh header)
                 (isa.spirv::sps-label sh header)
                 (isa.spirv:spv-op m OpLoopMerge merge cont 'None)
                 (isa.spirv::sps-branch sh body)
                 (isa.spirv::sps-label sh body)
                 (setf (aref (rss-loop-merge rs) d) merge (rss-loops rs) (+ d 1))
                 (when (= (rsxspv-fp-range rs next end) 0) (isa.spirv::sps-branch sh cont))
                 (setf (rss-loops rs) d)
                 (isa.spirv::sps-label sh cont)
                 (let* ((n (isa.spirv:spv-op m OpISub i32 :new (isa.spirv:spv-op m OpLoad i32 :new (aref (rss-loop-count rs) d))
                                             (isa.spirv::sps-i32 sh 1)))
                        (i (isa.spirv:spv-op m OpIAdd i32 :new (isa.spirv:spv-op m OpLoad i32 :new (aref (rss-loop-index rs) d))
                                             (isa.spirv::sps-i32 sh step))))
                   (isa.spirv:spv-op m OpStore (aref (rss-loop-count rs) d) n)
                   (isa.spirv:spv-op m OpStore (aref (rss-loop-index rs) d) i)
                   (isa.spirv:spv-op m OpBranchConditional
                                     (isa.spirv:spv-op m OpSGreaterThan (isa.spirv::sps-t-bool sh) :new n (isa.spirv::sps-i32 sh 0))
                                     header merge)
                   (setf (isa.spirv::sps-closed sh) 1))
                 (isa.spirv::sps-label sh merge)
                 (isa.spirv::sps-branch sh after)
                 (isa.spirv::sps-label sh after)))
             (setq next (max next end))))
          (brk (when (= (rsxspv-exit-if rs (rsxspv-fp-flow-cond rs insn) 0) 1) (return 1)))
          (ret (when (= (rsxspv-exit-if rs (rsxspv-fp-flow-cond rs insn) 1) 1) (return 1)))
          (otherwise (rsxspv-fp-insn rs insn)))
        (when (= (ldb (byte 1 96) insn) 1)
          ;; the end of the program, wherever it is
          (when (> (+ (rss-loops rs) 0) 0)
            (isa.spirv:spv-op m OpReturn) (setf (isa.spirv::sps-closed sh) 1)
            (return 1))
          (return (if (< to (rss-length rs)) (progn (isa.spirv:spv-op m OpReturn) (setf (isa.spirv::sps-closed sh) 1) 1) 0)))
        (setq s next)))))

(defun rsxspv-fp-epilogue (rs)
  "the colour targets, alpha test and depth from the registers"
  (declare (type rsx-shade rs))
  (let* ((sh (rss-sh rs)) (m (isa.spirv::sps-m sh)) (key (rss-key rs))
         (wide (logtest (rsk-shader-control key) #x40)) (bool (isa.spirv::sps-t-bool sh)))
    (dotimes (i (min 4 (max 1 (rsk-targets key))))
      (let ((v (if wide
                   (rsxspv-fp-read rs (case i (0 0) (1 2) (2 3) (otherwise 4)) 0)
                   (rsxspv-fp-read rs (* 2 (case i (0 0) (1 2) (2 3) (otherwise 4))) 1))))
        (when (and (= i 0) (= (rsk-alpha-test key) 1) (/= (rsk-alpha-func key) 7))
          (let* ((a (isa.spirv::sps-component sh v 3)) (r (rsxspv-fp-param rs 0))
                 (pass (case (rsk-alpha-func key)
                         (0 (isa.spirv::sps-const sh 4 0))
                         (1 (isa.spirv:spv-op m OpFOrdLessThan bool :new a r))
                         (2 (isa.spirv:spv-op m OpFOrdEqual bool :new a r))
                         (3 (isa.spirv:spv-op m OpFOrdLessThanEqual bool :new a r))
                         (4 (isa.spirv:spv-op m OpFOrdGreaterThan bool :new a r))
                         (5 (isa.spirv:spv-op m OpFOrdNotEqual bool :new a r))
                         (otherwise (isa.spirv:spv-op m OpFOrdGreaterThanEqual bool :new a r)))))
            (rsxspv-kill-if rs (isa.spirv:spv-op m OpLogicalNot bool :new pass))))
        (isa.spirv::sps-output sh i (case (rsk-debug key)
                                      (1 (isa.spirv::sps-vec4-const sh 1.0 0.0 1.0 1.0))
                                      ;; 2: depth as grey, the draw's alpha in blue
                                      (2 (let ((z (isa.spirv::sps-component sh (isa.spirv::sps-input sh 0) 2)))
                                           (isa.spirv::sps-vec4-of sh z z (isa.spirv::sps-component sh v 3)
                                                                   (isa.spirv::sps-f32 sh 1.0))))
                                      (otherwise v)))))
    (when (logtest (rsk-shader-control key) #x0E)
      (isa.spirv::sps-output sh 4 (isa.spirv::sps-swizzle sh (rsxspv-fp-read rs 1 0) #b10101010)))
    nil))

(defun rsx-fp-translate (rs address)
  "the fragment program at ADDRESS (guest memory), under the key (RSS-KEY),
   as a SPIR-V module in RSS-WORDS -> its word count (0: failed). Its
   constants' slots are RSS-CONST-SLOT (RSS-CONST-COUNT of them)."
  (declare (type rsx-shade rs) (type u32 address))
  (let* ((sh (rss-sh rs)) (f (isa.spirv::sps-iface sh)) (key (rss-key rs))
         (col (if (= (rsk-flat key) 1) (gfx-code shade-interp flat) (gfx-code shade-interp smooth))))
    (setf (rss-failures rs) 0 (rss-sampler-mask rs) 0 (rss-address rs) address (rss-loops rs) 0)
    (dotimes (d 4) (setf (aref (rss-loop-count rs) d) 0 (aref (rss-loop-index rs) d) 0))
    (isa.spirv::sps-begin sh (gfx-code shade-stage fragment))
    (setf (isa.spirv::sps-harness sh) (rss-harness rs) (isa.spirv::sps-nan-preserve sh) (rsxspv-nan-preserve))
    (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
    (shade-iface-input f 1 (gfx-code shade-slot varying) 1 col)
    (shade-iface-input f 2 (gfx-code shade-slot varying) 2 col)
    (shade-iface-input f 3 (gfx-code shade-slot varying) 5 0)
    (dotimes (k 8) (shade-iface-input f (+ 4 k) (gfx-code shade-slot varying) (+ 7 k) 0))
    (shade-iface-input f 12 (gfx-code shade-slot varying) 15 0)
    (shade-iface-input f 13 (gfx-code shade-slot varying) 6 0)
    (shade-iface-input f 14 (gfx-code shade-slot front-facing) 0 0)
    (shade-iface-input f 15 (gfx-code shade-slot varying) 3 col)
    (shade-iface-input f 16 (gfx-code shade-slot varying) 4 col)
    (dotimes (i 4) (shade-iface-output f i (gfx-code shade-slot color) i))
    (shade-iface-output f 4 (gfx-code shade-slot depth) 0)
    (rsxspv-fp-scan rs address)
    (setf (aref (sif-bank-size f) 1) (+ +rsx-fp-params+ (rss-const-count rs)))
    (let ((body (isa.spirv::spv-id (isa.spirv::sps-m sh))))
      (isa.spirv::sps-call sh body)
      (rsxspv-fp-epilogue rs)
      (isa.spirv::sps-begin-function sh body)
      (rsxspv-fp-range rs 0 (rss-length rs)))
    (setf (rss-count rs) (isa.spirv::sps-finish sh (rss-words rs)))
    (rss-count rs)))
