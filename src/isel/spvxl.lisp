;;;; spvxl.lisp - the generated run-time translator of a shader ISA onto SPIR-V: fetch, decode, plans, guards, module.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors (render-target corner coordinate scaling, [SCARLETNX]).
;;;;
;;;; Step 9's gap G3. A guest whose invocation is one lane (SM53) is
;;;; translated at run time by code that this file generates from the ISA's
;;;; description and a host table, with no pair code. What does not depend
;;;; on SPIR-V (the plans as a graph of steps and a step table, the guard's
;;;; plan, an instruction's emitter, the walk of a block's rows, the reasons)
;;;; is gpuxl.lisp's, shared with the ROCm host's translator (rdnaxl.lisp);
;;;; this file gives it the leaves, the operations and the module:
;;;;
;;;;   (define-spv-translator sm53xl :isa isa.nvsass::sm53
;;;;     :hosts (:spv-float-flush :spv-float)
;;;;     :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard
;;;;     :skip isa.nvsass::sm53-sched-p
;;;;     :arrays ((isa.nvsass:*sm53-cb* :bank-words 16384 :set 1))
;;;;     :names (...) :combine 2)
;;;;
;;;; At build time the macro takes, for each instruction of NAMES, the
;;;; variants that the generic front and the cover give on the host table
;;;; (front.lisp, GUEST-SEARCH; spv.lisp, :spv-scalar), with up to COMBINE
;;;; modifiers set at once (1, the default: one at a time), and the plan of the
;;;; ISA's guard (GUARD, a macro of the instruction word: 1 where the word
;;;; runs), covered the same way. It makes, named from NAME:
;;;;
;;;;   NAME-XL                    the translator's state (MAKE-NAME-XL):
;;;;                              the shade builder (isa/spirv/shade.lisp),
;;;;                              the module's words, the program's words
;;;;                              (NAME-CODE), why it failed
;;;;   (NAME-translate x n entry harness)
;;;;                              words ENTRY .. N - 1 of NAME-CODE ->
;;;;                              the module's word count in NAME-WORDS, 0
;;;;                              when it failed (NAME-WHY, NAME-FAIL-PC,
;;;;                              NAME-FAIL-OP say why)
;;;;
;;;; The walk. From ENTRY each word is fetched; a word that SKIP (a macro of
;;;; its byte address and the address of NAME-CODE's first word, 0) names is
;;;; passed over (SM53's scheduling words). DECODE gives the instruction's number. Its guard's
;;;; plan is written first: a guard that the fields decide (PT) is no code,
;;;; a guard that is never true drops the instruction, and one read at run
;;;; time (a predicate of PR) opens a selection around the instruction. The
;;;; first variant whose field tests hold is written. A word with no
;;;; encoding, an instruction with no plan, or a variant whose static
;;;; choice has no plan for these fields is refused.
;;;;
;;;; A variant's plan. Its writes' plans are made one graph of steps at
;;;; build time (a value two writes read is one step). The graph is rows of
;;;; one step table (NAME's *STEPS*), so the generated code holds only the
;;;; static tests and the leaves: each step of an operation would otherwise
;;;; be code in each variant, and the lowered C of SM53 was 105 MB. The
;;;; static tests (fields) are evaluated first; NAME-LIVENESS marks a step
;;;; live when a write reads it on the path that the tests choose; the live
;;;; leaves are written, then NAME-RUN writes the live operations in order
;;;; (NAME-STEP-OP, one case for each distinct operation). Every write's value is
;;;; computed before a write is stored, so no write changes what another
;;;; reads. The leaves:
;;;;
;;;;   a constant, a field's form  an OpConstant (uint, or bool)
;;;;   (:reg f)                    OpLoad of the register's Private uint
;;;;                               variable, made on first use (the file's
;;;;                               :zero register reads 0, its writes are
;;;;                               dropped)
;;;;   (:slot s)                   OpLoad of the slot's Private variable
;;;;   (aref *array* i)            a word of a declared array (ARRAYS): bank
;;;;                               i / BANK-WORDS is a Uniform block of
;;;;                               uvec4s in descriptor set SET, binding the
;;;;                               bank; a word at UNIFORM-RANGE bytes or
;;;;                               past it is refused (default 16384, the
;;;;                               maxUniformBufferRange that Vulkan 1.0
;;;;                               requires of each device: the spec's
;;;;                               table of required limits, and
;;;;                               src/isa/vk/gen/limits.lisp)
;;;;
;;;; An array with :storage BINDING reads its banks through a table in a
;;;; storage buffer (set SET, binding BINDING): entry e at word 2 e (the
;;;; bank's first word) and 2 e + 1 (its size), every index clamped to the
;;;; buffer (NAME-STORAGE-WORD). Its index can also be read at run time (SM53's
;;;; LDC from a register): each declared array has a tile (:array A) of
;;;; gpuxl.lisp, whose operand is the index, and NAME-ARRAY-AT writes it:
;;;; bank i >> log2 BANK-WORDS and word i & (BANK-WORDS - 1), a bank past
;;;; :BANKS (default 64) reads 0, a word past its bank's size reads 0, and
;;;; the module reads all :BANKS banks (NAME-BANK-MASK). An array of
;;;; Uniform blocks refuses such an index (+SPVXL-WHY-RANGE+).
;;;;
;;;; The targets: (:gpr f) and (:slot s w) are stores of their variables. A
;;;; store to memory is refused (step 9h). An instruction that branches,
;;;; pushes or pops the control stack, or writes the register of :role :end
;;;; (SM53's DONE, at EXIT) or of :role :discard (KILLED, at KIL) is
;;;; control flow: spvxlf.lisp makes its
;;;; functions from its summary, and the walk there writes the program as
;;;; blocks in structured constructs (step 9d).
;;;;
;;;; The module (the state of each invocation): the registers and slots are
;;;; Private uint variables. main calls the program's function between an
;;;; init and a fini function, written after the walk, when it is known
;;;; which variables exist. HARNESS 1 (the tests): a compute shader of 64
;;;; invocations a workgroup on a storage buffer (set 2, binding 0) of
;;;; 256 uints for each invocation g: init reads registers 0 .. R - 1 from
;;;; words 256 g + r and the slots from the words after them (R = 128 less
;;;; the slots), fini writes the same at 256 g + 128 + r, as tests/isel/
;;;; gpurun.c reads them. HARNESS 0: the variables start at 0 and nothing is
;;;; read or written; the stage's interface (SHADE-IFACE from the SPH) is
;;;; step 9f's.
;;;;
;;;; The reasons a translation is refused (NAME-WHY): +SPVXL-WHY-ENCODING+
;;;; a word no encoding matches; +SPVXL-WHY-PLAN+ no plan for the
;;;; instruction or for its fields; +SPVXL-WHY-FLOW+ control flow that is
;;;; not described (no summary: JMP), a target outside the program, or a
;;;; discard (the register of :role :discard, SM53's KIL) in a stage other
;;;; than the fragment's or with no end of the lane;
;;;; +SPVXL-WHY-END+ a read of the end register; +SPVXL-WHY-MEMORY+ a store
;;;; or a window access; +SPVXL-WHY-RANGE+ an array word past the uniform
;;;; range; +SPVXL-WHY-OPEN+ control that runs on past word N - 1;
;;;; +SPVXL-WHY-FILE+ a register file other than the GPRs; +SPVXL-WHY-FLOAT+
;;;; a float instruction with no plan for its fields in any float
;;;; environment (MUFU under mle's policy, FFMA in a directed rounding);
;;;; +SPVXL-WHY-INTERFACE+ an attribute word with no slot of the stage's
;;;; interface (:io); +SPVXL-WHY-TEXTURE+ a texture operation the module
;;;; cannot take: no unit left, a unit sampled with two dimensions, depths
;;;; or layerings, or a form the stage has no operation for;
;;;; +SPVXL-WHY-TRAP+ an exception that the fields raise (a target from a
;;;; constant buffer, a test of state outside the lane); +SPVXL-WHY-CRS+ a
;;;; push past the control stack's size or a pop with no token, at
;;;; translation; +SPVXL-WHY-BRX+ a BRX whose register values are not all
;;;; known; +SPVXL-WHY-ROOM+ the blocks, stack nodes or BRX targets past
;;;; the build's bounds; +SPVXL-WHY-UNLISTED+ an instruction the
;;;; translator was not made with (outside :names), which no host covers,
;;;; so TRANSLATE-PARTS tries no other. A program that the structurizer
;;;; refuses is not refused: it takes the fallback (spvxlf.lisp,
;;;; NAME-FALLBACK).
;;;;
;;;; Textures (step 9g). `:io (:handles FILE)' names the register file of
;;;; the bound handles (SM53's TH). A texture tile of spv.lisp (an
;;;; operation (:tex what dim mode flags k)) takes a handle leaf, a word of
;;;; FILE at a static index, and the coordinates, the reference and the
;;;; level as ids. Each word is a texture unit of the module: the first
;;;; word read is unit UNIT-BASE, the next UNIT-BASE + 1, up to UNIT-COUNT
;;;; (the caller's, its stage's bindings of set 0); TEX-WORD[k] is the word
;;;; of unit UNIT-BASE + k, for the caller to bind. One operation gives the
;;;; four components of a block's sample (TEX-KEY), so a tile for each
;;;; component writes one image instruction. The rows of the step table
;;;; hold six arguments for these tiles.
;;;;
;;;; Floats (step 9e). HOSTS are float hosts of spv.lisp, each a float
;;;; environment (denormals preserved or flushed) and a policy (:exact,
;;;; mle's; :any-nan, hle's: step 9's Q4); with none, :spv-scalar. Each
;;;; host is searched apart, and an instruction has one emitter for each
;;;; distinct set of variants. A program takes the first host in which
;;;; each of its instructions has a plan (step 9's G9: DenormFlushToZero
;;;; first, then DenormPreserve), and its module declares the execution
;;;; modes (SPV_KHR_float_controls, [FLOATCTL]) that both the host asks
;;;; for and DEVICE-MODES allows when it has a float instruction
;;;; (NAME-FLOATS). DEVICE-MODES (default all three: :nan-preserve
;;;; :denorm-preserve :denorm-flush) are the modes the device has: an
;;;; :exact host that needs a missing one is dropped at build time; an
;;;; :any-nan host is kept and NAME-MODES-MISSING set without declaring
;;;; the missing modes. A fused host
;;;; (spv.lisp, -fma: OpFmaKHR, [SPVFMA]) needs :fma, the device's
;;;; shaderFmaFloat32: without it the host is dropped under both policies,
;;;; and its modules declare FMAKHR. NAME-ENV is the host the program took
;;;; (its place in HOSTS); NAME-RELAXED counts the instructions it wrote
;;;; under :any-nan whose meaning the policy relaxed (a NaN's payload,
;;;; FAPPROX, an FFMA on a host with no OpFmaKHR; an instruction counts once
;;;; for each time it is written).

(in-package :isel)

;; the reasons are the GPU translators' (gpuxl.lisp), under the names the SPIR-V side has always had
(defconstant +spvxl-why-encoding+ +gpuxl-why-encoding+)
(defconstant +spvxl-why-plan+ +gpuxl-why-plan+)
(defconstant +spvxl-why-flow+ +gpuxl-why-flow+)
(defconstant +spvxl-why-end+ +gpuxl-why-end+)
(defconstant +spvxl-why-memory+ +gpuxl-why-memory+)
(defconstant +spvxl-why-range+ +gpuxl-why-range+)
(defconstant +spvxl-why-open+ +gpuxl-why-open+)
(defconstant +spvxl-why-file+ +gpuxl-why-file+)
(defconstant +spvxl-why-float+ +gpuxl-why-float+)
(defconstant +spvxl-why-interface+ +gpuxl-why-interface+)
(defconstant +spvxl-why-texture+ +gpuxl-why-texture+)
(defconstant +spvxl-why-trap+ +gpuxl-why-trap+)
(defconstant +spvxl-why-crs+ +gpuxl-why-crs+)
(defconstant +spvxl-why-brx+ +gpuxl-why-brx+)
(defconstant +spvxl-why-room+ +gpuxl-why-room+)
(defconstant +spvxl-why-unlisted+ +gpuxl-why-unlisted+)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-spv-translator))

  (defun spvxl-type (kind)
    (ecase kind
      (:u32 '(isa.spirv::sps-t-u32 sh))
      (:bool '(isa.spirv::sps-t-bool sh))
      (:f32 '(isa.spirv::sps-t-f32 sh))
      (:f64 '(isa.spirv::sps-f64 sh))))

  (defun spvxl-leaf-form (name x kind arrays)
    "the form writing leaf X (of KIND) -> its id. A float leaf is a uint
     leaf's bits: a constant a float constant, else OpBitcast of the uint. A
     handle (:handle) is no id: its texture unit + 1 (NAME-HANDLE-UNIT)"
    (cond ((eq kind :handle)
           (cond ((or (and (consp x) (eq (car x) :rf) (gpuxl-io-file-p (second x) :handles))
                      (gpuxl-array-word-p x))
                  `(,(gpuxl-sym name "HANDLE-UNIT") x (wrap 32 ,(third x))))
                 ((and (consp x) (eq (car x) :reg))
                  `(,(gpuxl-sym name "HANDLE-REG-UNIT") x (wrap 32 ,(second x))))
                 (t `(,(gpuxl-sym name "FAIL") x ,+spvxl-why-texture+))))
          ((and (eq kind :f32) (integerp x))
           (let ((bits (ldb (byte 32 0) x)))
             (if (and (/= (ldb (byte 31 0) bits) 0) (= (ldb (byte 8 23) bits) 0))
                 `(progn (setf (,(gpuxl-sym name "FLOATS") x) 1)
                         (isa.spirv::sps-const sh 0
                                               (if (= (,(gpuxl-sym name "FLUSH-MISSING") x) 1)
                                                   ,(logand bits #x80000000)
                                                   ,bits)))
                 `(progn (setf (,(gpuxl-sym name "FLOATS") x) 1) (isa.spirv::sps-const sh 0 ,bits)))))
          ((and (eq kind :f64) (integerp x))
           `(progn (setf (,(gpuxl-sym name "FLOATS") x) 1) (isa.spirv::sps-const64 sh ,(ldb (byte 64 0) x))))
          ((eq kind :f32)
           `(let ((u ,(spvxl-leaf-form name x :u32 arrays)))
              (declare (type u32 u))
              (setf (,(gpuxl-sym name "FLOATS") x) 1)
              (if (= (,(gpuxl-sym name "FLUSH-MISSING") x) 1)
                  (,(gpuxl-sym name "FLUSH-U32-TO-F32") x u)
                  (isa.spirv:spv-op (isa.spirv::sps-m sh) OpBitcast (isa.spirv::sps-t-f32 sh) :new u))))
          ((integerp x) (if (eq kind :bool)
                            `(isa.spirv::sps-const sh 4 ,(if (= x 0) 0 1))
                            `(isa.spirv::sps-u32 sh ,(ldb (byte 32 0) x))))
          ((and (consp x) (eq (car x) :reg)) `(,(gpuxl-sym name "GPR-LOAD") x (wrap 32 ,(second x))))
          ;; the end's register and the next pc are no variables: a value read from them is control flow
          ((and (consp x) (eq (car x) :slot) (not (gpuxl-slot-p (second x))))
           `(,(gpuxl-sym name "FAIL") x ,(if (string= (symbol-name (second x)) "NPC") +spvxl-why-flow+ +spvxl-why-end+)))
          ((and (consp x) (eq (car x) :slot)) `(,(gpuxl-sym name "SLOT-LOAD") x ,(gpuxl-slot-index name (second x))))
          ;; a word of the stage's input file (an Input variable's component) or of its output file
          ;; (a Private uint, the Output variables' source at the end); an index read at run time is refused
          ((and (consp x) (eq (car x) :rf) (cddr x) (gpuxl-io-file-p (second x) :in)
                (not (mentions-p (third x) '(:reg :rf :slot))))
           `(,(gpuxl-sym name "IN-LOAD") x (wrap 32 ,(third x))))
          ((and (consp x) (eq (car x) :rf) (cddr x) (gpuxl-ufile-entry (second x))
                (not (mentions-p (third x) '(:reg :rf :slot))))
           `(,(gpuxl-sym name "UF-LOAD") x ,(gpuxl-ufile-index (second x)) (wrap 32 ,(third x))))
          ((and (consp x) (eq (car x) :rf) (cddr x) (gpuxl-io-file-p (second x) :out)
                (not (mentions-p (third x) '(:reg :rf :slot))))
           `(,(gpuxl-sym name "OUT-LOAD") x (wrap 32 ,(third x))))
          ((and (consp x) (eq (car x) :rf)) `(,(gpuxl-sym name "FAIL") x ,+spvxl-why-file+))
          ((gpuxl-array-word-p x)
           (let ((k (position (second x) arrays :key #'car)))
             (unless k (error "define-spv-translator ~S: the array ~S is not declared (:arrays)" name (second x)))
             `(,(gpuxl-sym name "ARRAY-LOAD") x ,k (wrap 32 ,(third x)))))
          ((eq kind :bool) `(isa.spirv::sps-const sh 4 (if (= ,x 0) 0 1)))
          (t `(isa.spirv::sps-u32 sh (wrap 32 ,x)))))

  (defun spvxl-float-op-p (key)
    "does operation KEY (op kind nargs) compute with or on a float (so the
     module declares its float modes)?"
    (destructuring-bind (op kind nargs) key
      (declare (ignore nargs))
      (or (member kind '(:f32 :f64))
          ;; Texture tiles (except queries), float-to-half, and double pack/unpack ops are float-dependent;
          ;; :array, :window, :mulhi, and integer GLSL ops stay host-independent.
          (and (consp op) (or (member (car op) '(:f32-to-half :u32x2-to-f64 :f64-to-lo :f64-to-hi :f64 :f64-to-f32))
                              (and (eq (car op) :tex) (not (eq (second op) :query)))))
          (and (stringp op) (or (and (> (length op) 3) (string= (subseq op 0 3) "OpF"))
                                (member op '("OpIsNan" "OpIsInf" "OpBitcast" "OpConvertSToF"
                                             "OpConvertUToF" "OpConvertFToS" "OpConvertFToU")
                                        :test #'string=))))))

  (defun spvxl-f32-exact-op-p (op)
    "Does f32 operation OP preserve non-subnormal invariants without explicit FTZ?"
    (or (member op '("OpFNegate" "OpSelect" "OpConvertSToF" "OpConvertUToF") :test #'equal)
        (equal op '(:half-to-f32))
        (and (consp op) (eq (car op) :glsl)
             (member (second op) '("FAbs" "Trunc" "Floor" "Ceil" "RoundEven") :test #'equal))))

  (defun spvxl-op-form (name key)
    "the form writing operation KEY (op kind nargs) on the ids A B C D"
    (destructuring-bind (op kind nargs) key
      (cond
        ((and (consp op) (eq (car op) :window))
         `(,(gpuxl-sym name "FAIL") x ,+spvxl-why-memory+))
        ((and (consp op) (eq (car op) :mulhi))
         `(isa.spirv:spv-op (isa.spirv::sps-m sh) OpCompositeExtract (isa.spirv::sps-t-u32 sh) :new
                            (isa.spirv:spv-op (isa.spirv::sps-m sh) ,(intern (string-upcase (second op)) :isa.spirv)
                                              (isa.spirv::sps-u32-pair sh) :new a b)
                            1))
        ((and (consp op) (eq (car op) :half-to-f32))
         `(isa.spirv:spv-op (isa.spirv::sps-m sh) OpCompositeExtract (isa.spirv::sps-t-f32 sh) :new
                            (isa.spirv::sps-glsl sh UnpackHalf2x16 (isa.spirv::sps-t-v2f32 sh) a)
                            0))
        ((and (consp op) (eq (car op) :f32-to-half))
         `(isa.spirv::sps-glsl sh PackHalf2x16 (isa.spirv::sps-t-u32 sh)
                               (isa.spirv:spv-op (isa.spirv::sps-m sh) OpCompositeConstruct
                                                 (isa.spirv::sps-t-v2f32 sh) :new
                                                 a (isa.spirv::sps-const sh 0 0))))
        ((and (consp op) (member (car op) '(:f64 :f64-to-f32)))
         (spvxl-op-form name (list (second op) kind nargs)))
        ((and (consp op) (eq (car op) :u32x2-to-f64))
         `(isa.spirv::sps-glsl sh PackDouble2x32 (isa.spirv::sps-f64 sh)
                               (isa.spirv:spv-op (isa.spirv::sps-m sh) OpCompositeConstruct
                                                 (isa.spirv::sps-t-v2u32 sh) :new a b)))
        ((and (consp op) (eq (car op) :f64-to-lo))
         `(isa.spirv:spv-op (isa.spirv::sps-m sh) OpCompositeExtract (isa.spirv::sps-t-u32 sh) :new
                            (isa.spirv::sps-glsl sh UnpackDouble2x32 (isa.spirv::sps-t-v2u32 sh) a) 0))
        ((and (consp op) (eq (car op) :f64-to-hi))
         `(isa.spirv:spv-op (isa.spirv::sps-m sh) OpCompositeExtract (isa.spirv::sps-t-u32 sh) :new
                            (isa.spirv::sps-glsl sh UnpackDouble2x32 (isa.spirv::sps-t-v2u32 sh) a) 1))
        ;; a word of a declared array at an index read at run time (gpuxl.lisp's tile): NAME-ARRAY-AT
        ((and (consp op) (eq (car op) :array))
         (let ((k (position (second op) *gpuxl-arrays* :key #'car)))
           (unless k (error "define-spv-translator ~S: the array ~S is not declared (:arrays)" name (second op)))
           `(,(gpuxl-sym name "ARRAY-AT") x ,k a)))
        ;; a texture tile (spv.lisp): its unit and operands to NAME-TEX, which writes the operation once
        ((and (consp op) (eq (car op) :tex))
         (destructuring-bind (what dim mode flags k) (cdr op)
           `(,(gpuxl-sym name "TEX") x ,(ecase what (:sample 0) (:fetch 1) (:gather 2) (:query 3) (:grad 4)
                                                    (:lod 5))
             ,dim ,mode ,flags ,k
             ,@(subseq '(a b c d e f a6 a7 a8 a9) 0 nargs)
             ,@(make-list (- 10 nargs) :initial-element 0))))
        ((and (eq kind :u32) (member op '("OpConvertSToF" "OpConvertUToF") :test #'equal))
         `(isa.spirv:spv-op (isa.spirv::sps-m sh) OpBitcast ,(spvxl-type :u32) :new
                            ,(spv-emit-step (list* nil op (subseq '(a b c d e f) 0 nargs))
                                            (lambda (o) (declare (ignore o)) (spvxl-type :f32)))))
        ((and (eq kind :f32) (equal op "OpBitcast"))
         `(if (= (,(gpuxl-sym name "FLUSH-MISSING") x) 1)
              (,(gpuxl-sym name "FLUSH-U32-TO-F32") x a)
              ,(spv-emit-step (list* nil op (subseq '(a b c d e f) 0 nargs))
                              (lambda (o) (declare (ignore o)) (spvxl-type :f32)))))
        (t
         (let ((step (spv-emit-step (list* nil op (subseq '(a b c d e f) 0 nargs))
                                    (lambda (o) (declare (ignore o)) (spvxl-type kind)))))
           (if (and (eq kind :f32) (not (spvxl-f32-exact-op-p op)))
               `(let ((res ,step))
                  (declare (type u32 res))
                  (if (= (,(gpuxl-sym name "FLUSH-MISSING") x) 1)
                      (,(gpuxl-sym name "FLUSH-F32") x res)
                      res))
               step))))))

  (defun spvxl-emitter ()
    "what the generated core (gpuxl.lisp) takes from this host: a leaf's form, and the shade builder SH that
     its forms and the operations' write into, bound in each emitter"
    (list :leaf-form #'spvxl-leaf-form
          :bind (lambda (name) `((sh (,(gpuxl-sym name "SH") x))))
          :declare '((type isa.spirv::spv-shader sh))
          :bound '(sh)
          ;; a block starts with no texture operation
          :begin (lambda (name) `((setf (,(gpuxl-sym name "TEX-ID") x) 0)))))

  (defun spvxl-array-cost (decl)
    "the cost of a read of the declared array DECL ((A key value ...)) at an index read at run time
     (NAME-ARRAY-AT): with a storage table, the bank and the word, the clamp of the bank, the entry's two
     indices, then STORAGE-WORD's three loads (STORAGE-AT's each), its compare, add and select; an array of
     Uniform blocks cannot take one (refused), so its cost is high"
    (let ((f (find-symbol "SPV-OP-COST-UNITS" :isa.spirv)))
      (if (not (getf (cdr decl) :storage))
          1000000
          (reduce #'+ (mapcar (lambda (o) (if (and f (fboundp f)) (or (funcall f o 'isa.spirv::i32) 1) 1))
                              (append '("OpShiftRightLogical" "OpBitwiseAnd" "OpULessThan" "OpSelect" "OpIAdd"
                                        "OpShiftLeftLogical" "OpBitwiseOr" "OpSelect"
                                        "OpULessThan" "OpIAdd" "OpSelect")
                                      '("OpArrayLength" "OpULessThan" "OpSelect" "OpAccessChain" "OpLoad" "OpSelect"
                                        "OpArrayLength" "OpULessThan" "OpSelect" "OpAccessChain" "OpLoad" "OpSelect"
                                        "OpArrayLength" "OpULessThan" "OpSelect" "OpAccessChain" "OpLoad" "OpSelect")))))))

  (defun spvxl-array-banks (decl)
    "the banks of the declared array DECL that a storage table holds (:banks, default 64, the bits of
     NAME-BANK-MASK): a bank past them reads 0"
    (let ((n (getf (cdr decl) :banks 64)))
      (unless (and (integerp n) (<= 1 n 64))
        (error "define-spv-translator: the array ~S has :banks ~S (1 to 64)" (car decl) n))
      n))

  (defun spvxl-modes (fenv)
    "the float modes of the device a module under FENV declares"
    (append (and (eq (getf fenv :nan) :preserve) '(:nan-preserve))
            (case (getf fenv :denorm) (:preserve '(:denorm-preserve)) (:flush '(:denorm-flush)))))

  (defun spvxl-entries (hosts device-modes)
    "the hosts the translator tries, in order: (name table fenv policy
     missing) each. A host whose modules declare a mode DEVICE-MODES lacks
     is dropped under :exact (mle), kept with MISSING 1 under :any-nan
     (hle); a fused host (OpFmaKHR) is dropped under both when DEVICE-MODES
     has no :fma; with none left, :spv-scalar (no float)"
    (or (loop for h in hosts
              for table = (isel-host h)
              for fenv = (getf table :fenv)
              for policy = (getf table :policy :exact)
              for missing = (set-difference (spvxl-modes fenv) device-modes)
              unless (or (and missing (eq policy :exact))
                         (and (getf fenv :fma) (not (member :fma device-modes))))
                collect (list h table fenv policy (if missing 1 0)))
        (list (list :spv-scalar (isel-host :spv-scalar) nil :exact 0)))))

  (defun spvxl-any-nan-rnd-relax (expr kind)
    "Under :any-nan (HLE), allow directed rounding modes on float arithmetic, conversions,
     and int-to-float ops to fall back to :rne, since SPIR-V instructions only round to nearest-even."
    (declare (ignore kind))
    (cond ((and (consp expr)
                (member (car expr) '(fadd fsub fmul ffma int-to-f))
                (member (second expr) '(:f16 :f32 :f64))
                (member (third expr) '(2 3 4 :rtz :rup :rdn)))
           (list `(,(car expr) ,(second expr) :rne ,@(cdddr expr))))
          ((and (consp expr)
                (eq (car expr) 'fcvt)
                (member (second expr) '(:f16 :f32 :f64))
                (member (third expr) '(:f16 :f32 :f64))
                (member (fourth expr) '(2 3 4 :rtz :rup :rdn)))
           (list `(fcvt ,(second expr) ,(third expr) :rne ,@(cddddr expr))))))

  (defun spvxl-ms-fetch-tiles ()
    "Multisampled texture fetch tiles (flags 8 = 2DMS, 12 = 2DMS array), emitted via OpImageFetch Sample."
    (let ((out nil))
      (dolist (dim '(0 1 2))
        (dolist (flags '(8 12))
          (dotimes (k 4)
            (push (list :op (list :tex :fetch dim 0 flags k) :rkind :u32 :lanes 1
                        :params '(h x y z lod) :okinds '(:handle :u32 :u32 :u32 :u32)
                        :body `(shade-tex-fetch ,k h ,dim ,flags x y z lod))
                  out))))
      (nreverse out)))

  (defun spvxl-host-table (e arrays)
    "Host table for entry E with declared ARRAYS; adds multisampled fetch tiles and, under :any-nan,
     allows directed rounding modes to relax to :rne."
    (let* ((base (gpuxl-array-host (second e) arrays #'spvxl-array-cost))
           (base-tiles (funcall (host-entry base :tiles)))
           (ms-tiles (when (find :tex base-tiles :key (lambda (tl)
                                                         (let ((op (getf tl :op)))
                                                           (and (consp op) (car op)))))
                       (append base-tiles (spvxl-ms-fetch-tiles))))
           (with-tex (if ms-tiles (list* :tiles (lambda () ms-tiles) base) base))
           (old (host-entry with-tex :alternatives 'vocabulary-alternatives)))
      (if (eq (fourth e) :any-nan)
          (list* :alternatives (lambda (expr kind)
                                 (append (funcall old expr kind) (spvxl-any-nan-rnd-relax expr kind)))
                 with-tex)
          with-tex)))

  (defun spvxl-combine-for (isa e combine)
    "Modifier combine list for ISA and entry E: under :any-nan, also combine RND with FMUL/FFMA
     modifiers so directed rounding with FTZ/NEG/SAT lowers cleanly."
    (if (and (eq (fourth e) :any-nan) (listp combine))
        (let* ((pkg (symbol-package isa))
               (extra (loop for names in '(("RND" "FMZ") ("RND" "NEG-B") ("RND" "SAT") ("RND" "NEG-C")
                                           ("RND" "FTZ") ("RND" "NEG-A") ("RND" "ABS-A") ("RND" "ABS-B")
                                           ("RND" "SIGNED") ("RND" "INT-RND")
                                           ("RND" "FMZ" "NEG-B") ("RND" "FMZ" "SAT")
                                           ("RND" "NEG-B" "SAT") ("RND" "NEG-B" "NEG-C")
                                           ("RND" "FTZ" "SAT"))
                            for syms = (mapcar (lambda (s) (find-symbol s pkg)) names)
                            when (every #'identity syms) collect syms)))
          (append combine extra))
        combine))

;;; ---- the macro ---------------------------------------------------------------------------------------

(defmacro define-spv-translator (name &key isa (host :spv-scalar) hosts
                                           (device-modes '(:nan-preserve :denorm-preserve :denorm-flush))
                                           names decode guard skip arrays io track-handle
                                           (code-words 4096) (uniform-range 16384) (combine 1))
  "the run-time translator NAME of ISA's programs onto SPIR-V (see the header); COMBINE, the most
   modifiers one variant sets at once, or the sets of them it plans together (GUEST-FRONT), a variable
   naming them taken for its value"
  (let* ((combine (if (and combine (symbolp combine)) (symbol-value combine) combine))
         (entries (spvxl-entries (or hosts (list host)) device-modes))
         (host-table (second (first entries)))
         ;; each host with a tile for each declared array (gpuxl.lisp): a word at an index read at run time
         (all-tilings (mapcar (lambda (e)
                                (pair-search (format nil "spvxl ~(~A~) ~(~A~) ~(~A~)"
                                                     name (core::isa-key (core::find-isa isa)) (first e))
                                             (lambda ()
                                               (guest-search isa (spvxl-host-table e arrays)
                                                             :names names :combine (spvxl-combine-for isa e combine)))))
                              entries))
         (gfile (gpuxl-gpr-file isa))
         (gcount (core::rf-count gfile))
         (gzero (core::rf-zero gfile))
         (end (gpuxl-end-slot isa))
         (*gpuxl-arrays* arrays)
         (*gpuxl-emitter* (spvxl-emitter))
         (*gpuxl-io* io)
         (*gpuxl-ufiles*
          (let ((base 0))
            (loop for f in (core::find-regs isa nil)
                  when (and (core::rf-count f) (core::rf-uniform f)
                            (not (eq (core::rf-role f) :gpr))
                            (not (member (core::rf-name f) (list (getf io :in) (getf io :out) (getf io :handles))
                                         :test #'core::same-name-p)))
                    collect (prog1 (list (guest-slot-sym (core::rf-name f)) (core::rf-count f) (core::rf-zero f) base)
                              (incf base (core::rf-count f))))))
         (uf-count (reduce #'+ *gpuxl-ufiles* :key #'second :initial-value 0))
         (uf-zeros (loop for u in *gpuxl-ufiles*
                         when (third u) collect (+ (fourth u) (third u))))
         (in-count (gpuxl-io-count isa (getf io :in)))
         (out-count (gpuxl-io-count isa (getf io :out)))
         (*gpuxl-slots* (remove-if (lambda (s) (or (eq (car s) 'npc) (and end (eq (car s) end))))
                                   (guest-slots isa)))
         (nslots (length *gpuxl-slots*))
         (disc (gpuxl-discard-slot isa))
         (disc-k (and disc (gpuxl-slot-index name disc)))
         (huf (min uf-count (max 0 (- 128 nslots 32))))
         (hregs (- 128 nslots huf))
         (ctrl (find-control isa nil))
         (width (core::isa-width (core::find-isa isa)))
         (bytes (getf ctrl :insn-bytes))
         (range uniform-range)
         (guard-plan (and guard (gpuxl-guard-plan isa host-table guard)))
         (corner-arr (find-if (lambda (a) (getf (cdr a) :storage)) arrays))
         (corner-set (and corner-arr (getf (cdr corner-arr) :set 1)))
         (corner-storage (and corner-arr (getf (cdr corner-arr) :storage)))
         (*gpuxl-rows* nil) (*gpuxl-ops* nil) (*gpuxl-max-steps* 1) (*gpuxl-max-tests* 1)
         (*gpuxl-max-args* 10) (*gpuxl-extra* nil)
         (fns nil) (cases nil))
    (multiple-value-bind (flow-forms flow)
        (spvxl-flow-forms name isa host-table (first all-tilings) arrays skip decode bytes gzero)
    ;; each instruction's emitter under each host (one for the hosts whose
    ;; plans are equal), chosen by the host being tried (NAME-ENV); a flow
    ;; instruction is written by the flow (spvxlf.lisp), not by its variants
    (dolist (x (remove-if (lambda (x) (member (insn-index (find-insn isa (car x))) flow)) (first all-tilings)))
      (let* ((insn (find-insn isa (car x)))
             (pkg (symbol-package (insn-name insn)))
             (why (if (spv-float-insn-p (insn-body insn) pkg) +spvxl-why-float+ +spvxl-why-plan+))
             (made nil) (arms nil))
        (loop for e in entries for tl in all-tilings for k from 0
              do (let* ((variants (cdr (assoc (car x) tl)))
                        (relaxed (and (eq (fourth e) :any-nan)
                                      (spv-relaxed-p (insn-body insn) pkg (not (getf (third e) :fma)))))
                        (old (assoc variants made :test #'equal))
                        (fn (cond ((null variants)
                                   (format t "~&plan: no variants for ~A under host ~S~%" (car x) (first e))
                                   nil)
                                  (old (cdr old))
                                  (t (let ((f (gpuxl-sym name (format nil "I~D-~D" (insn-index insn) k))))
                                       (push (gpuxl-insn-emitter name f insn variants end 'npc arrays why width) fns)
                                       (push (cons variants f) made)
                                       f)))))
                   (push `(,k ,(cond ((null fn) `(,(gpuxl-sym name "FAIL") x ,why))
                                     (relaxed `(progn (setf (,(gpuxl-sym name "RELAXED") x)
                                                            (+ (,(gpuxl-sym name "RELAXED") x) 1))
                                                      (,fn x word pc)))
                                     (t `(,fn x word pc))))
                         arms)))
        (push `(,(insn-index insn) (case (,(gpuxl-sym name "ENV") x)
                                     ,@(reverse arms)
                                     (otherwise (,(gpuxl-sym name "FAIL") x ,why))))
              cases)))
    (flet ((s (suffix) (gpuxl-sym name suffix)))
     (let* ((guard-fns (gpuxl-guard-forms name guard-plan arrays width))
            (rows (reverse *gpuxl-rows*))
            (table (or (loop for r in rows append r) (list 0 0 0 0 0 0 0)))
            (extra (or (reverse *gpuxl-extra*) (list 0)))
            (ops (reverse *gpuxl-ops*))
            (nmax *gpuxl-max-steps*) (tmax *gpuxl-max-tests*)
            (tab (s "*STEPS*")) (xtab (s "*EXTRA*")))
      `(progn
         (defstruct (,(s "XL") (:conc-name ,(s "")))
           (sh (isa.spirv::make-spv-shader) :type isa.spirv::spv-shader)
           (words (isa.spirv::make-spv-words) :type (simple-array (unsigned-byte 32) (,(isa.spirv::spv-total-words))))
           (count 0 :type u32)
           (code (make-array ,code-words :element-type '(unsigned-byte ,width) :initial-element 0)
            :type (simple-array (unsigned-byte ,width) (,code-words)))
           (why 0 :type u8) (fail-pc 0 :type u32) (fail-op -1 :type s32)
           ;; the host being tried (an index of the translator's hosts); the
           ;; instructions written under the :any-nan policy's identities; 1
           ;; when the module declares a float mode the device lacks (hle)
           (env 0 :type u8) (relaxed 0 :type u32) (modes-missing 0 :type u1) (flush-missing 0 :type u1)
           ;; 1 when the module computes with a float: only then it declares the float modes
           (floats 0 :type u1)
           ;; the word and the instruction being translated
           (pc 0 :type u32) (op -1 :type s32)
           ;; Private variables: a register's, a slot's (0: not made yet); a declared array's banks
           (gpr (make-array ,gcount :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (,gcount)))
           (ufs (make-array ,(max uf-count 1) :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (,(max uf-count 1))))
           (slots (make-array ,(max nslots 1) :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (,(max nslots 1))))
           (banks (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (64)))
           (bank-mask 0 :type u64)      ; bit b: the module reads a word of bank b of a declared array
           ;; a storage array's buffer variable, and its first entry of the table of banks (the caller's)
           (sbuf 0 :type u32) (array-base 0 :type u32)
           ;; the stage (a shade-stage code) and its interface (the caller's, SHADE-IFACE): the
           ;; input file's word i is component c of input slot s where IN-MAP[i] = 1 + 4 s + c (0: none),
           ;; times the input word IN-SCALE[i] - 1 when that is not 0; output slot s's component c is
           ;; the output file's word OUT-WORD[4 s + c] - 1, or the register OUT-REG[4 s + c] - 1 at the
           ;; end, or 0
           (stage 0 :type u8)
           (iface (make-shade-iface) :type shade-iface)
           (in-map (make-array ,in-count :element-type '(unsigned-byte 16) :initial-element 0)
            :type (simple-array (unsigned-byte 16) (,in-count)))
           (in-scale (make-array ,in-count :element-type '(unsigned-byte 16) :initial-element 0)
            :type (simple-array (unsigned-byte 16) (,in-count)))
           (out-word (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)
            :type (simple-array (unsigned-byte 16) (128)))
           (out-reg (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)
            :type (simple-array (unsigned-byte 16) (128)))
           ;; the output file's words: their Private variables (0: not made yet)
           (outs (make-array ,out-count :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (,out-count)))
           ;; the parts of a program that runs as one (a dual vertex program: VertexA, then VertexB):
           ;; part k is the words PART-ENTRY[k] .. PART-END[k] - 1 of CODE; an end in part k goes on
           ;; to part k + 1
           (parts 1 :type u8)
           (comps (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (4)))
           (part-entry (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (4)))
           (part-end (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (4)))
           ;; the last word that part k's walk read (its end, when the module was made)
           (part-last (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (4)))
           ;; the texture units (a handle file's words, :io :handles): unit u reads the word TEX-WORD[u - UNIT-BASE]
           ;; of the file (#xFFFFFFFF: none), units UNIT-BASE .. UNIT-BASE + UNIT-COUNT - 1 (the caller's: its
           ;; stage's bindings of set 0); TEX-USED bit u: the module samples unit u
           (unit-base 0 :type u8) (unit-count 16 :type u8) (tex-used 0 :type u32)
           (corner-slots 0 :type u32) (tex-corner-mask 0 :type u32) (tex-corner-unfit 0 :type u32)
           (fixed-point-size 0 :type u8) (alpha-test 0 :type u8)
           (tex-word (make-array 20 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
            :type (simple-array (unsigned-byte 32) (20)))
           (tex-bindless (make-array 20 :element-type '(unsigned-byte 64) :initial-element 0)
            :type (simple-array (unsigned-byte 64) (20)))
           ;; texture units seen in TXQ before their first sample/fetch/gather, so TRANSLATE-ENV
           ;; can pre-declare their real (dim, flags) on retry instead of TXQ defaulting to 2D
           (pre-dim (make-array 20 :element-type '(unsigned-byte 8) :initial-element #xFF)
            :type (simple-array (unsigned-byte 8) (20)))
           (pre-flags (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)
            :type (simple-array (unsigned-byte 8) (20)))
           (txq-seen 0 :type u32)
           (txq-retry 0 :type u1)
           ;; the last texture operation of the block being written: its key (what, dim, mode, flags, unit, up to
           ;; ten operand ids) and its vec4's id, so that its four components are one operation
           (tex-key (make-array 15 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (15)))
           (tex-id 0 :type u32)
           (p-priv 0 :type u32) (p-uni 0 :type u32) (bank-ptr 0 :type u32)
           (buf 0 :type u32) (gid 0 :type u32) (t-v3u32 0 :type u32)
           ;; a block's steps: each one's id, if it is live; its static tests' values
           (ids (make-array ,nmax :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (,nmax)))
           (live (make-array ,nmax :element-type '(unsigned-byte 8) :initial-element 0)
            :type (simple-array (unsigned-byte 8) (,nmax)))
           (tv (make-array ,tmax :element-type '(unsigned-byte 8) :initial-element 0)
            :type (simple-array (unsigned-byte 8) (,tmax)))
           ;; the flow's (spvxlf.lisp)
           ,@(spvxl-flow-slots code-words (core::find-stack isa nil)))

         ;; the step table: seven words a row (GPUXL-ROW), plus overflow args in *EXTRA*
         (declaim (type (simple-array (unsigned-byte 32) (,(length table))) ,tab))
         (defparameter ,tab
           (let ((a (make-array ,(length table) :element-type '(unsigned-byte 32)))
                 (i 0))
             (declare (type u32 i))
             (dolist (v ',table a)
               (setf (aref a i) v)
               (incf i))))
         (declaim (type (simple-array (unsigned-byte 32) (,(length extra))) ,xtab))
         (defparameter ,xtab
           (let ((a (make-array ,(length extra) :element-type '(unsigned-byte 32)))
                 (i 0))
             (declare (type u32 i))
             (dolist (v ',extra a)
               (setf (aref a i) v)
               (incf i))))

         ,(gpuxl-fail-form name)

         (defun ,(s "VAR") (x)
           "a new Private uint variable, 0 at the start"
           (declare (type ,(s "XL") x))
           (let ((sh (,(s "SH") x)))
             (isa.spirv::sps-private-init sh (,(s "P-PRIV") x) (isa.spirv::sps-u32 sh 0))))

         (defun ,(s "GPR-LOAD") (x r)
           (declare (type ,(s "XL") x) (type u32 r))
           (let ((sh (,(s "SH") x)))
             (cond ((>= r ,gcount) (,(s "FAIL") x ,+spvxl-why-file+))
                   ,@(and gzero `(((= r ,gzero) (isa.spirv::sps-u32 sh 0))))
                   (t (when (= (aref (,(s "GPR") x) r) 0) (setf (aref (,(s "GPR") x) r) (,(s "VAR") x)))
                      (isa.spirv:spv-op (isa.spirv::sps-m sh) OpLoad (isa.spirv::sps-t-u32 sh) :new
                                        (aref (,(s "GPR") x) r))))))

         (defun ,(s "GPR-STORE") (x r v)
           (declare (type ,(s "XL") x) (type u32 r v))
           (cond ((>= r ,gcount) (,(s "FAIL") x ,+spvxl-why-file+))
                 ,@(and gzero `(((= r ,gzero) 0)))
                 (t (when (= (aref (,(s "GPR") x) r) 0) (setf (aref (,(s "GPR") x) r) (,(s "VAR") x)))
                    (isa.spirv:spv-op (isa.spirv::sps-m (,(s "SH") x)) OpStore (aref (,(s "GPR") x) r) v)
                    0)))

         (defun ,(s "UF-LOAD") (x fi r)
           (declare (type ,(s "XL") x) (type u32 fi r) (ignorable x fi r))
           ,(if *gpuxl-ufiles*
                `(let ((sh (,(s "SH") x)))
                   (case fi
                     ,@(loop for (uname cnt z base) in *gpuxl-ufiles* for k from 0
                             collect `(,k (cond ((>= r ,cnt) (,(s "FAIL") x ,+spvxl-why-file+))
                                                ,@(and z `(((= r ,z) (isa.spirv::sps-u32 sh 0))))
                                                (t (let ((slot (+ ,base r)))
                                                     (when (= (aref (,(s "UFS") x) slot) 0)
                                                       (setf (aref (,(s "UFS") x) slot) (,(s "VAR") x)))
                                                     (isa.spirv:spv-op (isa.spirv::sps-m sh) OpLoad (isa.spirv::sps-t-u32 sh) :new
                                                                       (aref (,(s "UFS") x) slot)))))))
                     (otherwise (,(s "FAIL") x ,+spvxl-why-file+))))
                `(,(s "FAIL") x ,+spvxl-why-file+)))

         (defun ,(s "UF-STORE") (x fi r v)
           (declare (type ,(s "XL") x) (type u32 fi r v) (ignorable x fi r v))
           ,(if *gpuxl-ufiles*
                `(case fi
                   ,@(loop for (uname cnt z base) in *gpuxl-ufiles* for k from 0
                           collect `(,k (cond ((>= r ,cnt) (,(s "FAIL") x ,+spvxl-why-file+))
                                              ,@(and z `(((= r ,z) 0)))
                                              (t (let ((slot (+ ,base r)))
                                                   (when (= (aref (,(s "UFS") x) slot) 0)
                                                     (setf (aref (,(s "UFS") x) slot) (,(s "VAR") x)))
                                                   (isa.spirv:spv-op (isa.spirv::sps-m (,(s "SH") x)) OpStore
                                                                     (aref (,(s "UFS") x) slot) v)
                                                   0)))))
                   (otherwise (,(s "FAIL") x ,+spvxl-why-file+)))
                `(,(s "FAIL") x ,+spvxl-why-file+)))

         (defun ,(s "SLOT-LOAD") (x k)
           (declare (type ,(s "XL") x) (type u32 k))
           (let ((sh (,(s "SH") x)))
             (when (= (aref (,(s "SLOTS") x) k) 0) (setf (aref (,(s "SLOTS") x) k) (,(s "VAR") x)))
             (isa.spirv:spv-op (isa.spirv::sps-m sh) OpLoad (isa.spirv::sps-t-u32 sh) :new (aref (,(s "SLOTS") x) k))))

         (defun ,(s "SLOT-STORE") (x k v)
           (declare (type ,(s "XL") x) (type u32 k v))
           (when (= (aref (,(s "SLOTS") x) k) 0) (setf (aref (,(s "SLOTS") x) k) (,(s "VAR") x)))
           (isa.spirv:spv-op (isa.spirv::sps-m (,(s "SH") x)) OpStore (aref (,(s "SLOTS") x) k) v)
           0)

         (defun ,(s "IN-COMPONENT") (x e)
           "component E mod 4 of input slot E / 4, a float"
           (declare (type ,(s "XL") x) (type u32 e))
           (let ((sh (,(s "SH") x)))
             (isa.spirv:spv-op (isa.spirv::sps-m sh) OpCompositeExtract (isa.spirv::sps-t-f32 sh) :new
                               (isa.spirv::sps-input sh (ash e -2)) (logand e 3))))

         (defun ,(s "IN-LOAD") (x i)
           "word I of the input file: component c of its input slot (IN-MAP), times its scale word's
            (IN-SCALE), the bits as a uint; a word the interface does not name is refused"
           (declare (type ,(s "XL") x) (type u32 i))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)))
             (if (or (>= i ,in-count) (= (isa.spirv::sps-harness sh) 1) (= (aref (,(s "IN-MAP") x) i) 0))
                 (,(s "FAIL") x ,+spvxl-why-interface+)
                 (let ((f (,(s "IN-COMPONENT") x (- (aref (,(s "IN-MAP") x) i) 1))) (k (aref (,(s "IN-SCALE") x) i)))
                   (declare (type u32 f k))
                   (unless (= k 0)
                     (if (or (> k ,in-count) (= (aref (,(s "IN-MAP") x) (- k 1)) 0))
                         (,(s "FAIL") x ,+spvxl-why-interface+)
                         (setq f (isa.spirv:spv-op m OpFMul (isa.spirv::sps-t-f32 sh) :new f
                                                   (,(s "IN-COMPONENT") x (- (aref (,(s "IN-MAP") x) (- k 1)) 1))))))
                   (setf (,(s "FLOATS") x) 1)
                   (isa.spirv:spv-op m OpBitcast (isa.spirv::sps-t-u32 sh) :new f)))))

         (defun ,(s "OUT-VAR") (x i)
           "the Private variable of the output file's word I, made on first use (0 at the start)"
           (declare (type ,(s "XL") x) (type u32 i))
           (when (= (aref (,(s "OUTS") x) i) 0) (setf (aref (,(s "OUTS") x) i) (,(s "VAR") x)))
           (aref (,(s "OUTS") x) i))

         (defun ,(s "OUT-LOAD") (x i)
           (declare (type ,(s "XL") x) (type u32 i))
           (let ((sh (,(s "SH") x)))
             (if (>= i ,out-count)
                 (,(s "FAIL") x ,+spvxl-why-file+)
                 (isa.spirv:spv-op (isa.spirv::sps-m sh) OpLoad (isa.spirv::sps-t-u32 sh) :new (,(s "OUT-VAR") x i)))))

         (defun ,(s "OUT-STORE") (x i v)
           (declare (type ,(s "XL") x) (type u32 i v))
           (if (>= i ,out-count)
               (,(s "FAIL") x ,+spvxl-why-file+)
               (progn (isa.spirv:spv-op (isa.spirv::sps-m (,(s "SH") x)) OpStore (,(s "OUT-VAR") x i) v) 0)))

         (defun ,(s "OUTPUTS") (x)
           "at the end: each output slot of the interface from its words (OUT-WORD) or registers
            (OUT-REG), a component with neither 0"
           (declare (type ,(s "XL") x))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (f32 (isa.spirv::sps-t-f32 sh))
                  (f (isa.spirv::sps-iface sh)) (c (,(s "COMPS") x)))
             ,@(when corner-storage
                 `((when (and (/= (,(s "ALPHA-TEST") x) 0)
                              (= (,(s "STAGE") x) (gfx-code shade-stage fragment)))
                     (let* ((at (,(s "ALPHA-TEST") x))
                            (c0-slot 32))
                       (declare (type u8 at c0-slot))
                       (dotimes (slot 32)
                         (when (and (= (aref (sif-out-kind f) slot) (gfx-code shade-slot color))
                                    (= (aref (sif-out-index f) slot) 0))
                           (setq c0-slot slot)))
                       (let* ((a (if (< c0-slot 32)
                                     (let ((w (aref (,(s "OUT-WORD") x) (+ (* 4 c0-slot) 3)))
                                           (r (aref (,(s "OUT-REG") x) (+ (* 4 c0-slot) 3))))
                                       (declare (type u32 w r))
                                       (cond ((and (/= w 0) (<= w ,out-count) (/= (aref (,(s "OUTS") x) (- w 1)) 0))
                                              (isa.spirv:spv-op m OpBitcast f32 :new (,(s "OUT-LOAD") x (- w 1))))
                                             ((/= r 0)
                                              (isa.spirv:spv-op m OpBitcast f32 :new (,(s "GPR-LOAD") x (- r 1))))
                                             (t (isa.spirv::sps-f32 sh 0.0))))
                                     (isa.spirv::sps-f32 sh 0.0)))
                              (boolt (isa.spirv::sps-t-bool sh))
                              (pass (if (= at 1)
                                        (isa.spirv::sps-const sh 4 0)
                                        (progn
                                          (,(s "STORAGE-ENSURE") x ,corner-set ,corner-storage)
                                          (let ((ref (isa.spirv:spv-op m OpBitcast f32 :new
                                                                       (,(s "STORAGE-AT") x (isa.spirv::sps-u32 sh 309)))))
                                            (declare (type u32 ref))
                                            (case at
                                              (2 (isa.spirv:spv-op m OpFOrdLessThan boolt :new a ref))
                                              (3 (isa.spirv:spv-op m OpFOrdEqual boolt :new a ref))
                                              (4 (isa.spirv:spv-op m OpFOrdLessThanEqual boolt :new a ref))
                                              (5 (isa.spirv:spv-op m OpFOrdGreaterThan boolt :new a ref))
                                              (6 (isa.spirv:spv-op m OpFUnordNotEqual boolt :new a ref))
                                              (otherwise (isa.spirv:spv-op m OpFOrdGreaterThanEqual boolt :new a ref)))))))
                              (kill (isa.spirv::spv-id m))
                              (kept (isa.spirv::spv-id m)))
                         (declare (type u32 a boolt pass kill kept))
                         (isa.spirv::sps-if sh pass kept kill kept)
                         (isa.spirv::sps-label sh kill)
                         (isa.spirv::sps-kill sh)
                         (isa.spirv::sps-label sh kept))))))
             (dotimes (slot 32)
               (unless (= (aref (sif-out-kind f) slot) (gfx-code shade-slot none))
                 (dotimes (k 4)
                   (let ((w (aref (,(s "OUT-WORD") x) (+ (* 4 slot) k))) (r (aref (,(s "OUT-REG") x) (+ (* 4 slot) k))))
                     (declare (type u32 w r))
                     (setf (aref c k)
                           (cond ((and (/= w 0) (<= w ,out-count) (/= (aref (,(s "OUTS") x) (- w 1)) 0))
                                  (isa.spirv:spv-op m OpBitcast f32 :new (,(s "OUT-LOAD") x (- w 1))))
                                 ((/= r 0)
                                  (isa.spirv:spv-op m OpBitcast f32 :new (,(s "GPR-LOAD") x (- r 1))))
                                 (t (isa.spirv::sps-f32 sh 0.0))))))
                 (isa.spirv::sps-output sh slot (isa.spirv:spv-op m OpCompositeConstruct (isa.spirv::sps-t-v4f32 sh) :new
                                                                  (aref c 0) (aref c 1) (aref c 2) (aref c 3)))))
             ,@(when corner-storage
                 `((when (and (/= (,(s "FIXED-POINT-SIZE") x) 0)
                              (= (,(s "STAGE") x) (gfx-code shade-stage vertex)))
                     (let ((ps-slot 32))
                       (declare (type u8 ps-slot))
                       (dotimes (slot 32)
                         (when (= (aref (sif-out-kind f) slot) (gfx-code shade-slot point-size))
                           (setq ps-slot slot)))
                       ;; mode 1 (SET_ATTRIBUTE_POINT_SIZE on): emit SET_POINT_SIZE only when the program omits it;
                       ;; mode 2 (SET_ATTRIBUTE_POINT_SIZE off): always emit SET_POINT_SIZE.
                       (when (or (= ps-slot 32) (= (,(s "FIXED-POINT-SIZE") x) 2))
                         (when (= ps-slot 32)
                           (dotimes (slot 32)
                             (when (and (= ps-slot 32) (= (aref (sif-out-kind f) slot) (gfx-code shade-slot none)))
                               (setf (aref (sif-out-kind f) slot) (gfx-code shade-slot point-size)
                                     (aref (sif-out-index f) slot) 0)
                               (setq ps-slot slot))))
                         (when (< ps-slot 32)
                           (,(s "STORAGE-ENSURE") x ,corner-set ,corner-storage)
                           (let ((var (isa.spirv::sps-output-var sh ps-slot))
                                 (ps (isa.spirv:spv-op m OpBitcast f32 :new
                                                       (,(s "STORAGE-AT") x (isa.spirv::sps-u32 sh 308)))))
                             (declare (type u32 var ps))
                             (isa.spirv:spv-op m OpStore var ps))))))))
             nil))

         (defun ,(s "DISCARD-END") (x)
           "at the end of a fragment stage whose program discards (the register of :role :discard): where
            it is not 0, OpKill, before the outputs are written"
           (declare (type ,(s "XL") x))
           ,(if disc-k
                `(let ((sh (,(s "SH") x)) (v (aref (,(s "SLOTS") x) ,disc-k)))
                   (declare (type u32 v))
                   (unless (= v 0)
                     (let* ((m (isa.spirv::sps-m sh))
                            (b (isa.spirv:spv-op m OpINotEqual (isa.spirv::sps-t-bool sh) :new
                                                 (isa.spirv:spv-op m OpLoad (isa.spirv::sps-t-u32 sh) :new v)
                                                 (isa.spirv::sps-u32 sh 0)))
                            (kill (isa.spirv::spv-id m)) (kept (isa.spirv::spv-id m)))
                       (declare (type u32 b kill kept))
                       (isa.spirv::sps-if sh b kill kept kept)
                       (isa.spirv::sps-label sh kill)
                       (isa.spirv::sps-kill sh)
                       (isa.spirv::sps-label sh kept))))
                nil)
           nil)

         (defun ,(s "ARRAY-LOAD") (x a i)
           "word I of declared array A: its bank's Uniform block, the word's component of a uvec4"
           (declare (type ,(s "XL") x) (type u32 a i))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (u32 (isa.spirv::sps-t-u32 sh)))
             (case a
               ,@(loop for (bank-words set storage banks)
                         in (mapcar (lambda (a) (list (getf (cdr a) :bank-words) (getf (cdr a) :set 1)
                                                      (getf (cdr a) :storage) (spvxl-array-banks a)))
                                    arrays)
                       for k from 0
                       collect
                       (if storage
                       `(,k (let ((bank (floor i ,bank-words)) (w (mod i ,bank-words)))
                              (declare (type u32 bank w))
                              ;; a bank past the table's reads 0
                              (if (>= bank ,banks)
                                  (isa.spirv::sps-u32 sh 0)
                                  (progn
                                    (setf (,(s "BANK-MASK") x) (logior (,(s "BANK-MASK") x) (ash 1 bank)))
                                    (let ((e (+ (,(s "ARRAY-BASE") x) bank)))
                                      (declare (type u32 e))
                                      (,(s "STORAGE-WORD") x ,set ,storage (isa.spirv::sps-u32 sh (* 2 e))
                                       (isa.spirv::sps-u32 sh (+ (* 2 e) 1)) (isa.spirv::sps-u32 sh w)))))))
                       `(,k (let ((bank (floor i ,bank-words)) (w (mod i ,bank-words)))
                              (declare (type u32 bank w))
                              (cond ((or (>= (* w 4) ,range) (>= bank 64)) (,(s "FAIL") x ,+spvxl-why-range+))
                                    (t
                                     (setf (,(s "BANK-MASK") x) (logior (,(s "BANK-MASK") x) (ash 1 bank)))
                                     (when (= (,(s "P-UNI") x) 0)
                                       (setf (,(s "P-UNI") x) (isa.spirv:spv-op m OpTypePointer :new 'Uniform u32)))
                                     (when (= (aref (,(s "BANKS") x) bank) 0)
                                       (when (= (,(s "BANK-PTR") x) 0)
                                         (let* ((v4 (isa.spirv:spv-op m OpTypeVector :new u32 4))
                                                (arr (isa.spirv:spv-op m OpTypeArray :new v4
                                                                       (isa.spirv::sps-u32 sh ,(floor range 16))))
                                                (st (isa.spirv:spv-op m OpTypeStruct :new arr)))
                                           (isa.spirv:spv-op m OpDecorate arr 'ArrayStride 16)
                                           (isa.spirv:spv-op m OpMemberDecorate st 0 'Offset 0)
                                           (isa.spirv:spv-op m OpDecorate st 'Block)
                                           (setf (,(s "BANK-PTR") x) (isa.spirv:spv-op m OpTypePointer :new 'Uniform st))))
                                       (let ((var (isa.spirv:spv-op-in m :types OpVariable (,(s "BANK-PTR") x) :new
                                                                       'Uniform)))
                                         (isa.spirv:spv-op m OpDecorate var 'DescriptorSet ,set)
                                         (isa.spirv:spv-op m OpDecorate var 'Binding bank)
                                         (setf (aref (,(s "BANKS") x) bank) var)))
                                     (isa.spirv:spv-op m OpLoad u32 :new
                                                       (isa.spirv:spv-op m OpAccessChain (,(s "P-UNI") x) :new
                                                                         (aref (,(s "BANKS") x) bank)
                                                                         (isa.spirv::sps-u32 sh 0)
                                                                         (isa.spirv::sps-u32 sh (floor w 4))
                                                                         (isa.spirv::sps-u32 sh (mod w 4))))))))))
               (otherwise (,(s "FAIL") x ,+spvxl-why-range+)))))

         (defun ,(s "ARRAY-AT") (x a i)
           "word I (an id, an index read at run time: gpuxl.lisp's (:array A) tile) of declared array A -> its
            id. With a storage table: bank I / BANK-WORDS, word I mod BANK-WORDS; a bank past the array's
            :banks reads 0 (its entry is clamped to bank 0, then the word selected away), a word past its
            bank's size reads 0 (STORAGE-WORD), and the module reads every bank (NAME-BANK-MASK). An array of
            Uniform blocks has a binding for each bank, so its bank must be known: refused"
           (declare (type ,(s "XL") x) (type u32 a i))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (u32 (isa.spirv::sps-t-u32 sh))
                  (bool (isa.spirv::sps-t-bool sh)))
             (declare (ignorable m u32 bool))
             (case a
               ,@(loop for decl in arrays for k from 0
                       collect
                       (let ((bank-words (getf (cdr decl) :bank-words)) (set (getf (cdr decl) :set 1))
                             (storage (getf (cdr decl) :storage)) (banks (spvxl-array-banks decl)))
                         (if storage
                             (progn
                               (unless (and (integerp bank-words) (> bank-words 0) (= (logcount bank-words) 1))
                                 (error "define-spv-translator ~S: the storage array ~S has :bank-words ~S, ~
                                         not a power of two" name (car decl) bank-words))
                               `(,k (let* ((bank (isa.spirv:spv-op m OpShiftRightLogical u32 :new i
                                                                   (isa.spirv::sps-u32 sh ,(1- (integer-length bank-words)))))
                                           (w (isa.spirv:spv-op m OpBitwiseAnd u32 :new i
                                                                (isa.spirv::sps-u32 sh ,(1- bank-words))))
                                           (in (isa.spirv:spv-op m OpULessThan bool :new bank (isa.spirv::sps-u32 sh ,banks)))
                                           (e (isa.spirv:spv-op m OpIAdd u32 :new (isa.spirv::sps-u32 sh (,(s "ARRAY-BASE") x))
                                                                (isa.spirv:spv-op m OpSelect u32 :new in bank
                                                                                  (isa.spirv::sps-u32 sh 0))))
                                           (first (isa.spirv:spv-op m OpShiftLeftLogical u32 :new e (isa.spirv::sps-u32 sh 1)))
                                           (size (isa.spirv:spv-op m OpBitwiseOr u32 :new first (isa.spirv::sps-u32 sh 1))))
                                      (setf (,(s "BANK-MASK") x) (logior (,(s "BANK-MASK") x) ,(1- (ash 1 banks))))
                                      (isa.spirv:spv-op m OpSelect u32 :new in
                                                        (,(s "STORAGE-WORD") x ,set ,storage first size w)
                                                        (isa.spirv::sps-u32 sh 0)))))
                             `(,k (,(s "FAIL") x ,+spvxl-why-range+)))))
               (otherwise (,(s "FAIL") x ,+spvxl-why-range+)))))

         (defun ,(s "STORAGE-ENSURE") (x set binding)
           "declare the NonWritable BufferBlock of set SET, binding BINDING on first use"
           (declare (type ,(s "XL") x) (type u32 set binding))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (u32 (isa.spirv::sps-t-u32 sh)))
             (when (= (,(s "P-UNI") x) 0)
               (setf (,(s "P-UNI") x) (isa.spirv:spv-op m OpTypePointer :new 'Uniform u32)))
             (when (= (,(s "SBUF") x) 0)
               (let* ((rt (isa.spirv:spv-op m OpTypeRuntimeArray :new u32))
                      (st (isa.spirv:spv-op m OpTypeStruct :new rt))
                      (ptr (isa.spirv:spv-op m OpTypePointer :new 'Uniform st))
                      (var (isa.spirv:spv-op-in m :types OpVariable ptr :new 'Uniform)))
                 (isa.spirv:spv-op m OpDecorate rt 'ArrayStride 4)
                 (isa.spirv:spv-op m OpMemberDecorate st 0 'Offset 0)
                 (isa.spirv:spv-op m OpMemberDecorate st 0 'NonWritable)
                 (isa.spirv:spv-op m OpDecorate st 'BufferBlock)
                 (isa.spirv:spv-op m OpDecorate var 'DescriptorSet set)
                 (isa.spirv:spv-op m OpDecorate var 'Binding binding)
                 (setf (,(s "SBUF") x) var))))
           nil)

         (defun ,(s "STORAGE-WORD") (x set binding first size w)
           "word W (an id) of a bank in the storage table: the uints of set SET, binding BINDING hold the
            table, the bank's entry e at 2 e (the bank's first uint) and 2 e + 1 (its uints); FIRST and SIZE
            are the ids of these two indices. A word past the bank's size reads 0, and so does an index past
            the buffer (STORAGE-AT)"
           (declare (type ,(s "XL") x) (type u32 set binding first size w))
           (,(s "STORAGE-ENSURE") x set binding)
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (u32 (isa.spirv::sps-t-u32 sh))
                  (base (,(s "STORAGE-AT") x first))
                  (n (,(s "STORAGE-AT") x size))
                  (in (isa.spirv:spv-op m OpULessThan (isa.spirv::sps-t-bool sh) :new w n))
                  (v (,(s "STORAGE-AT") x (isa.spirv:spv-op m OpIAdd u32 :new base w))))
             (isa.spirv:spv-op m OpSelect u32 :new in v (isa.spirv::sps-u32 sh 0))))

         ,@(when corner-storage
             `((defun ,(s "CORNER-COORD") (x slot axis v)
                 "scale normalized coordinate V on AXIS (0 x, 1 y) by corner SLOT's share and clamp at its last texel centre"
                 (declare (type ,(s "XL") x) (type u32 slot axis v))
                 (,(s "STORAGE-ENSURE") x ,corner-set ,corner-storage)
                 (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (f32 (isa.spirv::sps-t-f32 sh))
                        (base (+ 180 (* 8 slot)))
                        (share (isa.spirv:spv-op m OpBitcast f32 :new
                                                 (,(s "STORAGE-AT") x (isa.spirv::sps-u32 sh (+ base axis)))))
                        (edge (isa.spirv:spv-op m OpBitcast f32 :new
                                                (,(s "STORAGE-AT") x (isa.spirv::sps-u32 sh (+ base 2 axis))))))
                   (isa.spirv::sps-glsl sh FMin f32 (isa.spirv:spv-op m OpFMul f32 :new v share) edge)))))

         (defun ,(s "STORAGE-AT") (x index)
           "the uint at the id INDEX of the storage buffer, 0 past the buffer's end: the load is at INDEX
            clamped to 0 there, so no access is out of the buffer (the table's words, and a bank's word
            past its size, can name any index)"
           (declare (type ,(s "XL") x) (type u32 index))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (u32 (isa.spirv::sps-t-u32 sh))
                  (in (isa.spirv:spv-op m OpULessThan (isa.spirv::sps-t-bool sh) :new index
                                        (isa.spirv:spv-op m OpArrayLength u32 :new (,(s "SBUF") x) 0)))
                  (at (isa.spirv:spv-op m OpSelect u32 :new in index (isa.spirv::sps-u32 sh 0))))
             (isa.spirv:spv-op m OpSelect u32 :new in
                               (isa.spirv:spv-op m OpLoad u32 :new
                                                 (isa.spirv:spv-op m OpAccessChain (,(s "P-UNI") x) :new (,(s "SBUF") x)
                                                                   (isa.spirv::sps-u32 sh 0) at))
                               (isa.spirv::sps-u32 sh 0))))

         (defun ,(s "HANDLE-UNIT") (x i)
           "the texture unit of word I of the handle file -> the unit + 1 (a new one at its first use), 0 when
            the stage's units are all taken (refused)"
           (declare (type ,(s "XL") x) (type u32 i))
           (let ((n (min (,(s "UNIT-COUNT") x) 20)))
             (dotimes (k n)
               (when (= (aref (,(s "TEX-WORD") x) k) i) (return-from ,(s "HANDLE-UNIT") (+ (,(s "UNIT-BASE") x) k 1)))
               (when (= (aref (,(s "TEX-WORD") x) k) #xFFFFFFFF)
                 (setf (aref (,(s "TEX-WORD") x) k) i
                       (aref (,(s "TEX-BINDLESS") x) k) 0)
                 (return-from ,(s "HANDLE-UNIT") (+ (,(s "UNIT-BASE") x) k 1))))
             (,(s "FAIL") x ,+spvxl-why-texture+)))

         (defun ,(s "HANDLE-REG-UNIT") (x r)
           "the texture unit of a bindless handle in GPR R (via TRACK-HANDLE) -> the unit + 1, 0 when
            unresolved or the stage's units are all taken (refused)"
           (declare (type ,(s "XL") x) (type u32 r) (ignorable r))
           ,(if track-handle
                `(let ((tag (,track-handle (,(s "CODE") x) (,(s "I-BLOCK") x) (,(s "B-START") x)
                                           (,(s "B-END") x) (,(s "I-TERM") x) (,(s "I-A") x)
                                           (,(s "EXITB") x) (,(s "PC") x) r)))
                   (declare (type (unsigned-byte 64) tag))
                   (when (= tag 0) (return-from ,(s "HANDLE-REG-UNIT") (,(s "FAIL") x ,+spvxl-why-texture+)))
                   (let ((n (min (,(s "UNIT-COUNT") x) 20)))
                     (dotimes (k n)
                       (when (and (= (aref (,(s "TEX-WORD") x) k) #xFFFFFFFE)
                                  (= (aref (,(s "TEX-BINDLESS") x) k) tag))
                         (return-from ,(s "HANDLE-REG-UNIT") (+ (,(s "UNIT-BASE") x) k 1)))
                       (when (= (aref (,(s "TEX-WORD") x) k) #xFFFFFFFF)
                         (setf (aref (,(s "TEX-WORD") x) k) #xFFFFFFFE
                               (aref (,(s "TEX-BINDLESS") x) k) tag)
                         (return-from ,(s "HANDLE-REG-UNIT") (+ (,(s "UNIT-BASE") x) k 1))))
                     (,(s "FAIL") x ,+spvxl-why-texture+)))
                `(,(s "FAIL") x ,+spvxl-why-texture+)))

         (defun ,(s "TEX") (x what dim mode flags k u a b c d e a6 a7 a8 a9)
           "component K's bits of the texture operation WHAT (0 a sample: MODE the level's kind; 1 a fetch; 2 a
            gather: MODE the component; 3 a query; 4 explicit-gradient sample) of DIM and FLAGS on unit U - 1
            (a handle leaf's), the operand ids A .. A9 -> its id; the block's one operation for its four
            components (TEX-KEY); 0 when refused (the unit, the dimension, the stage)"
           (declare (type ,(s "XL") x) (type u32 what dim mode flags k u a b c d e a6 a7 a8 a9))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (key (,(s "TEX-KEY") x)) (same 1))
             (declare (type u32 same))
             (when (or (= u 0) (> u 20)) (return-from ,(s "TEX") (,(s "FAIL") x ,+spvxl-why-texture+)))
             (unless (= (,(s "TEX-ID") x) 0)
               (when (or (/= (aref key 0) what) (/= (aref key 1) dim) (/= (aref key 2) mode) (/= (aref key 3) flags)
                         (/= (aref key 4) u) (/= (aref key 5) a) (/= (aref key 6) b) (/= (aref key 7) c)
                         (/= (aref key 8) d) (/= (aref key 9) e) (/= (aref key 10) a6) (/= (aref key 11) a7)
                         (/= (aref key 12) a8) (/= (aref key 13) a9))
                 (setq same 0)))
             (when (or (= (,(s "TEX-ID") x) 0) (= same 0))
               (let ((slot (- u 1)) (ca a) (cb b))
                 (declare (type u32 slot ca cb))
                 (if (= what 3)
                     (when (and (< slot 20) (= (aref (,(s "PRE-DIM") x) slot) #xFF))
                       (setf (,(s "TXQ-SEEN") x) (logior (,(s "TXQ-SEEN") x) (ash 1 slot))))
                     (when (and (< slot 20) (= (aref (,(s "PRE-DIM") x) slot) #xFF)
                                (logbitp slot (,(s "TXQ-SEEN") x)))
                       (setf (aref (,(s "PRE-DIM") x) slot) dim
                             (aref (,(s "PRE-FLAGS") x) slot) flags)
                       (when (or (/= dim (gfx-code shade-dim dim-2d)) (/= flags 0))
                         (setf (,(s "TXQ-RETRY") x) 1))))
                 (when (or (/= what 0) (/= dim (gfx-code shade-dim dim-2d))
                           (logtest flags (logior +shade-sample-shadow+ +shade-sample-array+ +shade-sample-project+ 8)))
                   (setf (,(s "TEX-CORNER-UNFIT") x) (logior (,(s "TEX-CORNER-UNFIT") x) (ash 1 slot))))
                 ,@(when corner-storage
                     `((when (and (= what 0) (= (,(s "STAGE") x) (gfx-code shade-stage fragment))
                                  (= (isa.spirv::sps-harness sh) 0) (= dim (gfx-code shade-dim dim-2d))
                                  (not (logtest flags (logior +shade-sample-shadow+ +shade-sample-array+ +shade-sample-project+ 8)))
                                  (logbitp slot (,(s "CORNER-SLOTS") x)))
                         (setq ca (,(s "CORNER-COORD") x slot 0 a)
                               cb (,(s "CORNER-COORD") x slot 1 b)))))
                 (setf (aref key 0) what (aref key 1) dim (aref key 2) mode (aref key 3) flags (aref key 4) u
                       (aref key 5) a (aref key 6) b (aref key 7) c (aref key 8) d (aref key 9) e
                       (aref key 10) a6 (aref key 11) a7 (aref key 12) a8 (aref key 13) a9
                       (,(s "TEX-USED") x) (logior (,(s "TEX-USED") x) (ash 1 slot))
                       (,(s "TEX-ID") x)
                       (case what
                         (0 (isa.spirv::sps-tex-sample sh slot dim mode flags ca cb c d e))
                         (1 (isa.spirv::sps-tex-fetch sh slot dim flags a b c d))
                         (2 (isa.spirv::sps-tex-gather sh slot dim flags mode a b c d))
                         (3 (isa.spirv::sps-tex-query sh slot a))
                         (4 (isa.spirv::sps-tex-grad sh slot dim flags a b c d e a6 a7 a8 a9))
                         (5 (isa.spirv::sps-tex-lod sh slot dim flags a b c))
                         (otherwise 0)))))
             (if (= (,(s "TEX-ID") x) 0)
                 (,(s "FAIL") x ,+spvxl-why-texture+)
                 ;; a size query (3) and a LOD query (5) give uints; the others give floats
                 (if (or (= what 3) (= what 5))
                     (isa.spirv:spv-op m OpCompositeExtract (isa.spirv::sps-t-u32 sh) :new (,(s "TEX-ID") x) k)
                     (isa.spirv:spv-op m OpBitcast (isa.spirv::sps-t-u32 sh) :new
                                       (isa.spirv:spv-op m OpCompositeExtract (isa.spirv::sps-t-f32 sh) :new
                                                         (,(s "TEX-ID") x) k))))))

         (defun ,(s "FLUSH-U32-TO-F32") (x u)
           "flush a binary32 subnormal in uint id U to signed zero -> float id"
           (declare (type ,(s "XL") x) (type u32 u))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh))
                  (u32 (isa.spirv::sps-t-u32 sh))
                  (abs (isa.spirv:spv-op m OpBitwiseAnd u32 :new u (isa.spirv::sps-u32 sh #x7FFFFFFF)))
                  (sub (isa.spirv:spv-op m OpULessThan (isa.spirv::sps-t-bool sh) :new abs (isa.spirv::sps-u32 sh #x00800000)))
                  (sgn (isa.spirv:spv-op m OpBitwiseAnd u32 :new u (isa.spirv::sps-u32 sh #x80000000)))
                  (res (isa.spirv:spv-op m OpSelect u32 :new sub sgn u)))
             (isa.spirv:spv-op m OpBitcast (isa.spirv::sps-t-f32 sh) :new res)))

         (defun ,(s "FLUSH-F32") (x f)
           "flush a binary32 subnormal in float id F to signed zero -> float id"
           (declare (type ,(s "XL") x) (type u32 f))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)))
             (,(s "FLUSH-U32-TO-F32") x (isa.spirv:spv-op m OpBitcast (isa.spirv::sps-t-u32 sh) :new f))))

         (defun ,(s "STEP-OP") (x k a b c d e f a6 a7 a8 a9)
           "operation K of the step table on the ids A .. F, A6 .. A9 -> its id"
           (declare (type ,(s "XL") x) (type u32 k a b c d e f a6 a7 a8 a9)
                    (ignorable a b c d e f a6 a7 a8 a9))
           (let ((sh (,(s "SH") x)))
             (declare (type isa.spirv::spv-shader sh) (ignorable sh))
             (case k
               ,@(loop for key in ops for k from 0
                       collect `(,k ,(if (spvxl-float-op-p key)
                                         `(progn (setf (,(s "FLOATS") x) 1) ,(spvxl-op-form name key))
                                         (spvxl-op-form name key))))
               (otherwise 0))))

         ,@(gpuxl-run-forms name tab 10 xtab)

         ,@guard-fns

         ,@(reverse fns)

         (defun ,(s "DISPATCH") (x index word pc)
           (declare (type ,(s "XL") x) (type s32 index) (type (unsigned-byte ,width) word) (type u64 pc))
           (case index
             ,@(reverse cases)
             (otherwise (,(s "FAIL") x ,+spvxl-why-unlisted+) 0)))

         (defun ,(s "INSN") (x index word pc)
           "data instruction INDEX (WORD at byte address PC) under its guard"
           (declare (type ,(s "XL") x) (type s32 index) (type (unsigned-byte ,width) word) (type u64 pc))
           (let ((g (,(s "GUARD-STATIC") word)) (sh (,(s "SH") x)) (merge 0))
             (declare (type s64 g) (type u32 merge))
             (cond ((= g 0) 0)
                   ((= g -2) (,(s "FAIL") x ,+spvxl-why-plan+))
                   (t
                    ;; a guard read at run time: a selection around the instruction
                    (unless (= g 1)
                      (let* ((m (isa.spirv::sps-m sh))
                             (c (isa.spirv:spv-op m OpINotEqual (isa.spirv::sps-t-bool sh) :new
                                                  (,(s "GUARD-EMIT") x word) (isa.spirv::sps-u32 sh 0)))
                             (then (isa.spirv::spv-id m)))
                        (setq merge (isa.spirv::spv-id m))
                        (isa.spirv::sps-if sh c then merge merge)
                        (isa.spirv::sps-label sh then)))
                    ;; one call of the dispatch: each call is a copy in the lowered C
                    (,(s "DISPATCH") x index word pc)
                    (unless (= merge 0)
                      (isa.spirv::sps-branch sh merge)
                      (isa.spirv::sps-label sh merge))
                    0))))

         ,@flow-forms

         (defun ,(s "PART-FLOW") (x k)
           "part K's flow (NAME-FLOW) into the function being written -> the last word of its blocks
            in PART-LAST[K]"
           (declare (type ,(s "XL") x) (type u32 k))
           (,(s "FLOW") x (aref (,(s "PART-END") x) k) (aref (,(s "PART-ENTRY") x) k))
           (let ((last 0))
             (declare (type u32 last))
             (dotimes (b (,(s "NBLOCKS") x))
               (unless (= b (,(s "EXITB") x))
                 (setq last (max last (aref (,(s "B-END") x) b)))))
             (setf (aref (,(s "PART-LAST") x) k) last))
           nil)

         (defun ,(s "WALK") (x)
           "the parts into the body function, in order: one part is the body itself; with more, each
            part is a function that the body calls, so the end of part k (its return) goes on to part
            k + 1 (the same registers and outputs: one lane's), and the last one's ends the program"
           (declare (type ,(s "XL") x))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (np (min (,(s "PARTS") x) 4)) (fallback 0))
             (declare (type u32 np) (type u8 fallback))
             (if (<= np 1)
                 (,(s "PART-FLOW") x 0)
                 (progn
                   (dotimes (k np)
                     (setf (aref (,(s "PART-FN") x) k) (isa.spirv::spv-id m))
                     (isa.spirv::sps-call sh (aref (,(s "PART-FN") x) k)))
                   (dotimes (k np)
                     (when (= (,(s "WHY") x) 0)
                       (isa.spirv::sps-begin-function sh (aref (,(s "PART-FN") x) k))
                       (,(s "PART-FLOW") x k)
                       (setq fallback (max fallback (,(s "FALLBACK") x)))))
                   (setf (,(s "FALLBACK") x) fallback))))
           nil)

         (defun ,(s "HARNESS-BASE") (x)
           "the id of 256 g, the first word of this invocation's (g's) uints in the harness's storage buffer"
           (declare (type ,(s "XL") x))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (u32 (isa.spirv::sps-t-u32 sh)))
             (when (= (,(s "BUF") x) 0)
               (let* ((rt (isa.spirv:spv-op m OpTypeRuntimeArray :new u32))
                      (st (isa.spirv:spv-op m OpTypeStruct :new rt))
                      (ptr (isa.spirv:spv-op m OpTypePointer :new 'Uniform st))
                      (v3 (isa.spirv::sps-v3u32 sh))
                      (pg (isa.spirv:spv-op m OpTypePointer :new 'Input v3)))
                 (isa.spirv:spv-op m OpDecorate rt 'ArrayStride 4)
                 (isa.spirv:spv-op m OpMemberDecorate st 0 'Offset 0)
                 (isa.spirv:spv-op m OpDecorate st 'BufferBlock)
                 (when (= (,(s "P-UNI") x) 0)
                   (setf (,(s "P-UNI") x) (isa.spirv:spv-op m OpTypePointer :new 'Uniform u32)))
                 (setf (,(s "BUF") x) (isa.spirv:spv-op-in m :types OpVariable ptr :new 'Uniform)
                       (,(s "GID") x) (isa.spirv:spv-op-in m :types OpVariable pg :new 'Input)
                       (,(s "T-V3U32") x) v3)
                 (isa.spirv:spv-op m OpDecorate (,(s "BUF") x) 'DescriptorSet 2)
                 (isa.spirv:spv-op m OpDecorate (,(s "BUF") x) 'Binding 0)
                 (isa.spirv:spv-op m OpDecorate (,(s "GID") x) 'BuiltIn 'GlobalInvocationId)
                 ;; the entry point lists it (SPS-FINISH)
                 (setf (isa.spirv::sps-gid sh) (,(s "GID") x))))
             (let ((g (isa.spirv:spv-op m OpCompositeExtract u32 :new
                                        (isa.spirv:spv-op m OpLoad (,(s "T-V3U32") x) :new (,(s "GID") x)) 0)))
               (isa.spirv:spv-op m OpIMul u32 :new g (isa.spirv::sps-u32 sh 256)))))

         (defun ,(s "HARNESS-AT") (x base word)
           "a pointer to uint BASE + WORD of the harness's storage buffer"
           (declare (type ,(s "XL") x) (type u32 base word))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)))
             (isa.spirv:spv-op m OpAccessChain (,(s "P-UNI") x) :new (,(s "BUF") x) (isa.spirv::sps-u32 sh 0)
                               (isa.spirv:spv-op m OpIAdd (isa.spirv::sps-t-u32 sh) :new base
                                                 (isa.spirv::sps-u32 sh word)))))

         (defun ,(s "HARNESS-IO") (x out)
           "OUT 0: the variables of the registers and slots that the program uses from the harness's input
            words; 1: each variable into its output word, the input word where the program made none"
           (declare (type ,(s "XL") x) (type u1 out))
           (let* ((sh (,(s "SH") x)) (m (isa.spirv::sps-m sh)) (u32 (isa.spirv::sps-t-u32 sh))
                  (base (,(s "HARNESS-BASE") x)))
             (dotimes (k 128)
               (let ((var (cond ((< k ,hregs) (if (and ,(if gzero `(/= k ,gzero) t) (< k ,gcount))
                                                   (aref (,(s "GPR") x) k)
                                                   0))
                                ,@(when (> huf 0)
                                    `(((and (>= k ,hregs) (< k ,(+ hregs huf)))
                                       (let ((u (- k ,hregs)))
                                         (if (member u ',uf-zeros) 0 (aref (,(s "UFS") x) u))))))
                                (t (aref (,(s "SLOTS") x) (- k ,(+ hregs huf)))))))
                 (declare (type u32 var))
                 (cond ((and (= out 0) (/= var 0))
                        (isa.spirv:spv-op m OpStore var (isa.spirv:spv-op m OpLoad u32 :new (,(s "HARNESS-AT") x base k))))
                       ((= out 1)
                        (isa.spirv:spv-op m OpStore (,(s "HARNESS-AT") x base (+ 128 k))
                                          (if (= var 0)
                                              (isa.spirv:spv-op m OpLoad u32 :new (,(s "HARNESS-AT") x base k))
                                              (isa.spirv:spv-op m OpLoad u32 :new var)))))))
             nil))

         (defun ,(s "TRANSLATE-ENV") (x harness)
           "the parts of NAME-CODE under host NAME-ENV -> the module's word count in NAME-WORDS, 0 when it
            was refused; HARNESS 0: a module of NAME-STAGE with NAME-IFACE as its interface"
           (declare (type ,(s "XL") x) (type u1 harness))
           (let* ((sh (,(s "SH") x)) (env (,(s "ENV") x)))
             (declare (type u8 env) (ignorable env))
             (dotimes (i 20)
               (setf (aref (,(s "PRE-DIM") x) i) #xFF
                     (aref (,(s "PRE-FLAGS") x) i) 0))
             (dotimes (pass 21 0)
               (isa.spirv::sps-begin sh (if (= harness 1) (gfx-code shade-stage vertex) (,(s "STAGE") x)))
             (let ((f (isa.spirv::sps-iface sh)) (g (,(s "IFACE") x)))
               (dotimes (i 32)
                 (setf (aref (sif-in-kind f) i) (aref (sif-in-kind g) i) (aref (sif-in-index f) i) (aref (sif-in-index g) i)
                       (aref (sif-in-interp f) i) (aref (sif-in-interp g) i)
                       (aref (sif-out-kind f) i) (aref (sif-out-kind g) i) (aref (sif-out-index f) i) (aref (sif-out-index g) i))))
             (setf (,(s "FLOATS") x) 0)
             ;; the module's float modes: what the host asks for and DEVICE-MODES allows
             (setf (isa.spirv::sps-nan-preserve sh)
                   (case env ,@(loop for e in entries for k from 0
                                     collect `(,k ,(if (and (member :nan-preserve (spvxl-modes (third e)))
                                                            (member :nan-preserve device-modes))
                                                       1
                                                       0)))
                     (otherwise 0))
                   (isa.spirv::sps-denorm sh)
                   (case env ,@(loop for e in entries for k from 0
                                     collect `(,k ,(case (getf (third e) :denorm)
                                                     (:preserve (if (member :denorm-preserve device-modes) 1 0))
                                                     (:flush (if (member :denorm-flush device-modes) 2 0))
                                                     (t 0))))
                     (otherwise 0))
                   (isa.spirv::sps-fma sh)
                   (case env ,@(loop for e in entries for k from 0 collect `(,k ,(if (getf (third e) :fma) 1 0)))
                     (otherwise 0))
                   (,(s "MODES-MISSING") x)
                   (case env ,@(loop for e in entries for k from 0 collect `(,k ,(fifth e))) (otherwise 0))
                   (,(s "FLUSH-MISSING") x)
                   (case env ,@(loop for e in entries for k from 0
                                     collect `(,k ,(if (and (eq (getf (third e) :denorm) :flush)
                                                            (not (member :denorm-flush device-modes)))
                                                       1
                                                       0)))
                     (otherwise 0))
                   (,(s "RELAXED") x) 0)
             (setf (isa.spirv::sps-harness sh) harness
                   (,(s "WHY") x) 0 (,(s "FAIL-PC") x) 0 (,(s "FAIL-OP") x) -1 (,(s "COUNT") x) 0
                   (,(s "P-UNI") x) 0 (,(s "BANK-PTR") x) 0 (,(s "BUF") x) 0 (,(s "GID") x) 0
                   (,(s "BANK-MASK") x) 0 (,(s "SBUF") x) 0)
             (dotimes (i ,out-count) (setf (aref (,(s "OUTS") x) i) 0))
             (dotimes (i 20)
               (setf (aref (,(s "TEX-WORD") x) i) #xFFFFFFFF
                     (aref (,(s "TEX-BINDLESS") x) i) 0))
             (setf (,(s "TEX-USED") x) 0 (,(s "TEX-ID") x) 0
                   (,(s "TEX-CORNER-MASK") x) 0 (,(s "TEX-CORNER-UNFIT") x) 0
                   (,(s "TXQ-SEEN") x) 0 (,(s "TXQ-RETRY") x) 0)
             (dotimes (i ,gcount) (setf (aref (,(s "GPR") x) i) 0))
             (dotimes (i ,(max uf-count 1)) (setf (aref (,(s "UFS") x) i) 0))
             (dotimes (i ,(max nslots 1)) (setf (aref (,(s "SLOTS") x) i) 0))
             (dotimes (i 64) (setf (aref (,(s "BANKS") x) i) 0))
             (let* ((m (isa.spirv::sps-m sh))
                    (init (isa.spirv::spv-id m)) (body (isa.spirv::spv-id m)) (fini (isa.spirv::spv-id m)))
               (setf (,(s "P-PRIV") x) (isa.spirv:spv-op m OpTypePointer :new 'Private (isa.spirv::sps-t-u32 sh)))
               (isa.spirv::sps-call sh init)
               (isa.spirv::sps-call sh body)
               (isa.spirv::sps-call sh fini)
               (isa.spirv::sps-begin-function sh body)
               (dotimes (s 20)
                 (let ((pd (aref (,(s "PRE-DIM") x) s)))
                   (when (/= pd #xFF)
                     (isa.spirv::sps-tex-unit sh s pd (aref (,(s "PRE-FLAGS") x) s)))))
               (,(s "WALK") x)
               (let ((cap (if (and (= (,(s "STAGE") x) (gfx-code shade-stage fragment)) (= harness 0))
                              (logand (,(s "TEX-USED") x) (lognot (,(s "TEX-CORNER-UNFIT") x)))
                              0)))
                 (declare (type u32 cap))
                 (setf (,(s "TEX-CORNER-MASK") x) cap)
                 (when (and (= (,(s "WHY") x) 0) (/= (logand (,(s "CORNER-SLOTS") x) (lognot cap)) 0))
                   (,(s "FAIL") x ,+spvxl-why-texture+)))
               (when (= (,(s "RECONVERGE") x) 1)
                 (isa.spirv:spv-op m OpExtension "SPV_KHR_maximal_reconvergence")
                 (isa.spirv:spv-op m OpExecutionMode (isa.spirv::sps-main sh) 'MaximallyReconvergesKHR))
               (isa.spirv::sps-begin-function sh init)
               (when (= harness 1) (,(s "HARNESS-IO") x 0))
               (isa.spirv::sps-begin-function sh fini)
               (if (= harness 1) (,(s "HARNESS-IO") x 1) (progn (,(s "DISCARD-END") x) (,(s "OUTPUTS") x))))
             (unless (and (< pass 20) (= (,(s "TXQ-RETRY") x) 1) (= (,(s "WHY") x) ,+spvxl-why-texture+))
               (when (= (,(s "FLOATS") x) 0)
                 (setf (isa.spirv::sps-nan-preserve sh) 0 (isa.spirv::sps-denorm sh) 0 (isa.spirv::sps-fma sh) 0
                       (,(s "MODES-MISSING") x) 0 (,(s "FLUSH-MISSING") x) 0))
               (let ((k (isa.spirv::sps-finish sh (,(s "WORDS") x))))
                 (setf (,(s "COUNT") x) (if (= (,(s "WHY") x) 0) k 0))
                 (return (,(s "COUNT") x)))))))

         (defun ,(s "TRANSLATE") (x n entry harness)
           "words ENTRY .. N - 1 of NAME-CODE, one part -> NAME-TRANSLATE-PARTS's"
           (declare (type ,(s "XL") x) (type u32 n entry) (type u1 harness))
           (setf (,(s "PARTS") x) 1 (aref (,(s "PART-ENTRY") x) 0) entry (aref (,(s "PART-END") x) 0) n)
           (,(s "TRANSLATE-PARTS") x harness))

         (defun ,(s "TRANSLATE-PARTS") (x harness)
           "the parts of NAME-CODE (NAME-PARTS, -PART-ENTRY, -PART-END) -> the module's word count in
            NAME-WORDS, 0 when it was refused: under each host in turn, the first that covers every
            instruction (step 9's G9: a program whose float instructions all flush is written under
            DenormFlushToZero where that host comes first, a program with one that does not under
            DenormPreserve)"
           (declare (type ,(s "XL") x) (type u1 harness))
           (let ((k 0) (count 0))
             (declare (type u8 k) (type u32 count))
             (loop
               (setf (,(s "ENV") x) k)
               (setq count (,(s "TRANSLATE-ENV") x harness))
               (when (or (/= count 0) (>= (+ k 1) ,(length entries))
                         (not (or (= (,(s "WHY") x) ,+spvxl-why-plan+) (= (,(s "WHY") x) ,+spvxl-why-float+))))
                 (return count))
               (setq k (+ k 1)))))))))))
