;;;; decode.lisp - declarative core:definsn registration and decoder for SPIR-V 1.6 and GLSL.std.450.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each SPIR-V core instruction starts with a 32-bit header word:
;;;;   [31:16] word-count - total instruction length in 32-bit words (>= 1)
;;;;   [15:0]  opcode     - 16-bit SPIR-V opcode from gen/insts.lisp
;;;; Extended instructions in GLSL.std.450 are dispatched via OpExtInst (12)
;;;; using a 32-bit extended instruction number (1..81).
;;;;
;;;; Each lowered DEFINSN body instantiates the canonical DEFSPV semantic
;;;; expression (spv-sem-lambda) from sem.lisp / int.lisp / flt.lisp / comp.lisp
;;;; / mem.lisp / ext450.lisp / math.lisp / glsl.lisp over SPV-STATE's
;;;; architectural value registers (gpr[1..] / pred[1..] -> gpr[0] / pred[0]).
;;;; Width-polymorphic integer ops dispatch on (reg width) across 8/16/32/64
;;;; bits and width-polymorphic float ops across 32/64 bits (defaulting to 32),
;;;; refusing unsupported widths by name via (no-core-body ...).
;;;; Instructions whose DEFSPV is reference/environment-only or requires
;;;; non-scalar composite/matrix literals outside the 32-bit header word are
;;;; marked (no-core-body ...); only instructions lacking any DEFSPV entry use
;;;; (unsourced ...).
;;;;
;;;; Loaded after all grammar, semantic, module emitter, optimizer, and cost
;;;; files in src/isa/spirv/files.cmake so every SPV-INST-INFO and DEFSPV
;;;; definition is already in place.

(in-package :isa.spirv)

(defstruct (spv-state (:conc-name spvst-))
  (r (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (p (make-array 64 :element-type '(unsigned-byte 1) :initial-element 0)
   :type (simple-array (unsigned-byte 1) (64)))
  (width 32 :type (unsigned-byte 8))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8)))

(defisa spirv :width 32 :endian :little :state spv-state :insn-bytes :variable
  :doc "Khronos SPIR-V 1.6 core instruction set (32-bit header word: word-count:16 opcode:16)")
(defisa spirv-glsl450 :width 32 :endian :little :state spv-state :insn-bytes :variable
  :doc "SPIR-V GLSL.std.450 extended instruction set (32-bit extended opcode)")

(defregs spv-state
  (gpr :count 64 :width 64 :role :gpr :slot spvst-r)
  (pred :count 64 :width 1 :slot spvst-p)
  (width :width 8 :slot spvst-width))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spv-core-insts-sorted ()
    "All SPIR-V core instructions sorted ascending by 16-bit opcode."
    (sort (copy-list *spv-inst-list*) #'< :key #'spvi-opcode))

  (defun spv-glsl450-insts-sorted ()
    "All GLSL.std.450 extended instructions sorted ascending by opcode."
    (let ((out nil))
      (maphash (lambda (k v)
                 (when (and (equal (spvi-set v) "GLSL.std.450")
                            (string= k (spv-inst-key "GLSL.std.450" (spvi-name v))))
                   (push v out)))
               *spv-insts*)
      (sort out #'< :key #'spvi-opcode)))

  (defun spv-definsn-types (inst &optional (w 32))
    "Return (values rtype ops lits widths) for canonical DEFSPV instantiation of INST at width W, or NIL.
     WIDTHS is the list of supported component bit-widths for runtime (reg width) dispatch, or NIL for fixed-width ops."
    (let* ((sem (spvi-sem inst))
           (name (spvi-name inst))
           (cls (spvi-class inst))
           (ity (list :int w))
           (fty (list :float w)))
      (when (and sem (not (spvs-reference sem)))
        (let* ((params (spvs-params sem))
               (has-rest (find :rest params :key #'third))
               (n (count-if-not (lambda (p) (spv-nonvalue-kind-p (second p))) params))
               (clauses (spvs-clauses sem)))
          (cond
            ((member name '("OpIAddCarry" "OpISubBorrow" "OpUMulExtended" "OpSMulExtended") :test #'string=)
             (values `(:struct ,ity ,ity) (list ity ity) nil '(8 16 32 64)))
            ((or (string= name "OpUConvert") (string= name "OpSConvert"))
             (values 'i32 '(i16) nil '(32)))
            ((string= name "OpFConvert")
             (values 'f32 '(f16) nil '(32)))
            ((or (string= name "OpConvertFToU") (string= name "OpConvertFToS"))
             (values 'i32 '(f32) nil '(32)))
            ((or (string= name "OpConvertSToF") (string= name "OpConvertUToF"))
             (values 'f32 '(i32) nil '(32)))
            ((or (string= name "OpSatConvertSToU") (string= name "OpSatConvertUToS"))
             (values 'i32 '(i32) nil '(32)))
            ((or (string= name "OpQuantizeToF16") (string= name "OpRoundFToTF32INTEL"))
             (values 'f32 '(f32) nil '(32)))
            ((string= name "OpConvertFToBF16INTEL")
             (values 'i16 '(f32) nil '(32)))
            ((string= name "OpConvertBF16ToFINTEL")
             (values 'f32 '(i16) nil '(32)))
            ((string= name "OpSelect")
             (values ity (list 'bool ity ity) nil '(8 16 32 64)))
            ((string= name "OpCopyObject")
             (values ity (list ity) nil '(8 16 32 64)))
            ((string= name "OpBitcast")
             (values 'i32 '(f32) nil '(32)))
            ((or (string= name "OpAny") (string= name "OpAll"))
             (values 'bool '(v4bool) nil '(32)))
            ((string= name "OpDot")
             (values 'f32 '(v4f32 v4f32) nil '(32)))
            ((member name '("OpSDot" "OpUDot" "OpSUDot") :test #'string=)
             (values 'i32 '(v4i8 v4i8) '(0) '(32)))
            ((member name '("OpSDotAccSat" "OpUDotAccSat" "OpSUDotAccSat") :test #'string=)
             (values 'i32 '(v4i8 v4i8 i32) '(0) '(32)))
            ((string= name "OpLoad")
             (values 'i32 '((:ptr :storage-buffer i32)) nil '(32)))
            ((string= name "OpStore")
             (values 'void '((:ptr :storage-buffer i32) i32) nil '(32)))
            ((or (spvs-expander sem) has-rest (= n 0))
             nil)
            ((member name '("FindILsb" "FindUMsb" "FindSMsb") :test #'string=)
             (values 'i32 '(i32) nil '(32)))
            ((or (string= cls "Relational_and_Logical")
                 (member name '("OpIsNan" "OpIsInf" "OpIsFinite" "OpIsNormal"
                                "OpSignBitSet" "OpLessOrGreater" "OpOrdered" "OpUnordered")
                         :test #'string=))
             (let ((ck (caar clauses)))
               (case ck
                 (:bool  (values 'bool (make-list n :initial-element 'bool) nil nil))
                 (:float (values 'bool (make-list n :initial-element fty) nil '(32 64)))
                 (:int   (values 'bool (make-list n :initial-element ity) nil '(8 16 32 64))))))
            (clauses
             (let ((ck (caar clauses)))
               (case ck
                 (:bool  (values 'bool (make-list n :initial-element 'bool) nil nil))
                 (:float (values fty (make-list n :initial-element fty) nil '(32 64)))
                 (:int   (values ity (make-list n :initial-element ity) nil '(8 16 32 64)))))))))))

  (defun spv-definsn-case-form (inst ext-p rtype ops lits)
    "Emit one concrete body form for INST instantiated at (RTYPE OPS LITS)."
    (let* ((op-desig (if ext-p
                         (list 'glsl (intern (string-upcase (spvi-name inst)) :isa.spirv))
                         (intern (string-upcase (spvi-name inst)) :isa.spirv)))
           (lam (spv-sem-lambda op-desig rtype :ops ops :lits lits))
           (params (second lam))
           (decls (third lam))
           (expr (fourth lam))
           (rbits (spv-type-bits rtype))
           (reg-idx 1)
           (pred-idx 1)
           (bindings
             (loop for p in params
                   for ty in ops
                   for bits = (spv-type-bits ty)
                   collect (cond
                             ((equal (spv-type ty) '(:bool))
                              (let ((i pred-idx))
                                (incf pred-idx)
                                `(,p (reg pred ,i))))
                             ((> bits 64)
                              (let ((hi reg-idx) (lo (1+ reg-idx)))
                                (incf reg-idx 2)
                                `(,p (logior (ash (reg gpr ,hi) 64) (reg gpr ,lo)))))
                             ((= bits 64)
                              (let ((i reg-idx))
                                (incf reg-idx)
                                `(,p (reg gpr ,i))))
                             (t
                              (let ((i reg-idx))
                                (incf reg-idx)
                                `(,p (logand (reg gpr ,i) ,(1- (ash 1 bits)))))))))
           (action
             (cond
               ((equal (spv-type rtype) '(:void)) expr)
               ((equal (spv-type rtype) '(:bool)) `(set-reg pred 0 (logand ,expr 1)))
               ((> rbits 64)
                `(let ((res ,expr))
                   (set-reg gpr 0 (ldb (byte 64 64) res))
                   (set-reg gpr 1 (ldb (byte 64 0) res))))
               (t `(set-reg gpr 0 ,expr)))))
      (if bindings
          `(let ,bindings
             ,decls
             ,action)
          action)))

  (defun spv-definsn-body (inst ext-p)
    "Build core:definsn body for SPIR-V / GLSL.std.450 instruction INST from DEFSPV, or (no-core-body / unsourced ...)."
    (multiple-value-bind (rtype ops lits widths) (spv-definsn-types inst 32)
      (cond
        ((null rtype)
         (cond
           ((and ext-p (spvi-sem inst))
            `((no-core-body "[SPIRV-GLSL450]: described in DEFSPV, no scalar core body yet")))
           ((spvi-sem inst)
            `((no-core-body "[SPIRV-SPEC]: described in DEFSPV, no scalar core body yet")))
           (t
            `((unsourced "[SPIRV-SPEC]: no DEFSPV description")))))
        (widths
         `((case (reg width)
             ,@(loop for w in widths
                     collect (multiple-value-bind (rt os ls) (spv-definsn-types inst w)
                               `(,w ,(spv-definsn-case-form inst ext-p rt os ls))))
             (otherwise
              (no-core-body ,(if ext-p
                                 "[SPIRV-GLSL450]: unsupported component bit-width"
                                 "[SPIRV-SPEC]: unsupported component bit-width"))))))
        (t
         `(,(spv-definsn-case-form inst ext-p rtype ops lits)))))))

(defun spv-encode-header (word-count opcode)
  "Pack (WORD-COUNT OPCODE) into a 32-bit SPIR-V instruction header word."
  (declare (type (unsigned-byte 16) word-count opcode))
  (logior (ash word-count 16) opcode))

(defmacro define-spv-definsns ()
  (let ((forms nil))
    (dolist (inst (spv-core-insts-sorted))
      (let* ((name (spvi-name inst))
             (sym (intern (string-upcase name) :isa.spirv))
             (op (spvi-opcode inst))
             (enc (format nil "word-count:16 ~16,'0B" op))
             (doc (or (and (spvi-sem inst) (spvs-doc (spvi-sem inst))) name)))
        (push `(definsn spirv ,sym ,enc
                 (:asm ,name)
                 (:doc ,doc)
                 (:props :opcode ,op :class ,(spvi-class inst))
                 ,@(spv-definsn-body inst nil))
              forms)))
    (dolist (inst (spv-glsl450-insts-sorted))
      (let* ((name (spvi-name inst))
             (sym (intern (format nil "GLSL-~A" (string-upcase name)) :isa.spirv))
             (op (spvi-opcode inst))
             (enc (format nil "~32,'0B" op))
             (doc (or (and (spvi-sem inst) (spvs-doc (spvi-sem inst))) name)))
        (push `(definsn spirv-glsl450 ,sym ,enc
                 (:asm ,(format nil "GLSL.std.450.~A" name))
                 (:doc ,doc)
                 (:props :set "GLSL.std.450" :opcode ,op)
                 ,@(spv-definsn-body inst t))
              forms)))
    `(progn ,@(nreverse forms))))

(define-spv-definsns)
(define-decoder spv-decode spirv)
(define-decoder spv-glsl450-decode spirv-glsl450)
