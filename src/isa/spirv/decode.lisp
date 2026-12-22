;;;; decode.lisp - declarative core:definsn registration and decoder for SPIR-V 1.6 and GLSL.std.450.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each SPIR-V core instruction starts with a 32-bit header word:
;;;;   [31:16] word-count - total instruction length in 32-bit words (>= 1)
;;;;   [15:0]  opcode     - 16-bit SPIR-V opcode from gen/insts.lisp
;;;; Extended instructions in GLSL.std.450 are dispatched via OpExtInst (12)
;;;; using a 32-bit extended instruction number (1..81).
;;;;
;;;; Each sourced DEFINSN body instantiates the canonical DEFSPV semantic
;;;; expression (spv-sem-lambda) from sem.lisp / int.lisp / flt.lisp / comp.lisp
;;;; / mem.lisp / ext450.lisp / math.lisp / glsl.lisp over SPV-STATE's
;;;; architectural value registers (gpr[1..] / pred[1..] -> gpr[0] / pred[0]).
;;;; Instructions whose DEFSPV is reference/environment-only, requires
;;;; non-scalar composite/matrix literals outside the 32-bit header word, or has
;;;; no DEFSPV entry are marked (unsourced "[SPIRV-SPEC]: ...") or
;;;; (unsourced "[SPIRV-GLSL450]: ...").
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
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8)))

(defisa spirv :width 32 :endian :little :state spv-state :insn-bytes :variable
  :doc "Khronos SPIR-V 1.6 core instruction set (32-bit header word: word-count:16 opcode:16)")
(defisa spirv-glsl450 :width 32 :endian :little :state spv-state :insn-bytes :variable
  :doc "SPIR-V GLSL.std.450 extended instruction set (32-bit extended opcode)")

(defregs spv-state
  (gpr :count 64 :width 64 :role :gpr :slot spvst-r)
  (pred :count 64 :width 1 :slot spvst-p))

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

  (defun spv-definsn-types (inst)
    "Return (values rtype ops lits) for canonical DEFSPV instantiation of INST, or NIL."
    (let* ((sem (spvi-sem inst))
           (name (spvi-name inst))
           (cls (spvi-class inst)))
      (when (and sem (not (spvs-reference sem)))
        (let* ((params (spvs-params sem))
               (has-rest (find :rest params :key #'third))
               (n (count-if-not (lambda (p) (spv-nonvalue-kind-p (second p))) params))
               (clauses (spvs-clauses sem)))
          (cond
            ((member name '("OpIAddCarry" "OpISubBorrow" "OpUMulExtended" "OpSMulExtended") :test #'string=)
             (values '(:struct (:int 32) (:int 32)) '(i32 i32) nil))
            ((or (string= name "OpUConvert") (string= name "OpSConvert"))
             (values 'i32 '(i16) nil))
            ((string= name "OpFConvert")
             (values 'f32 '(f16) nil))
            ((or (string= name "OpConvertFToU") (string= name "OpConvertFToS"))
             (values 'i32 '(f32) nil))
            ((or (string= name "OpConvertSToF") (string= name "OpConvertUToF"))
             (values 'f32 '(i32) nil))
            ((or (string= name "OpSatConvertSToU") (string= name "OpSatConvertUToS"))
             (values 'i32 '(i32) nil))
            ((or (string= name "OpQuantizeToF16") (string= name "OpRoundFToTF32INTEL"))
             (values 'f32 '(f32) nil))
            ((string= name "OpConvertFToBF16INTEL")
             (values 'i16 '(f32) nil))
            ((string= name "OpConvertBF16ToFINTEL")
             (values 'f32 '(i16) nil))
            ((string= name "OpSelect")
             (values 'i32 '(bool i32 i32) nil))
            ((string= name "OpCopyObject")
             (values 'i32 '(i32) nil))
            ((string= name "OpBitcast")
             (values 'i32 '(f32) nil))
            ((or (string= name "OpAny") (string= name "OpAll"))
             (values 'bool '(v4bool) nil))
            ((string= name "OpDot")
             (values 'f32 '(v4f32 v4f32) nil))
            ((member name '("OpSDot" "OpUDot" "OpSUDot") :test #'string=)
             (values 'i32 '(v4i8 v4i8) '(0)))
            ((member name '("OpSDotAccSat" "OpUDotAccSat" "OpSUDotAccSat") :test #'string=)
             (values 'i32 '(v4i8 v4i8 i32) '(0)))
            ((string= name "OpLoad")
             (values 'i32 '((:ptr :storage-buffer i32)) nil))
            ((string= name "OpStore")
             (values 'void '((:ptr :storage-buffer i32) i32) nil))
            ((or (spvs-expander sem) has-rest (= n 0))
             nil)
            ((or (string= cls "Relational_and_Logical")
                 (member name '("OpIsNan" "OpIsInf" "OpIsFinite" "OpIsNormal"
                                "OpSignBitSet" "OpLessOrGreater" "OpOrdered" "OpUnordered")
                         :test #'string=))
             (let ((ck (caar clauses)))
               (case ck
                 (:bool  (values 'bool (make-list n :initial-element 'bool) nil))
                 (:float (values 'bool (make-list n :initial-element 'f32) nil))
                 (:int   (values 'bool (make-list n :initial-element 'i32) nil)))))
            (clauses
             (let ((ck (caar clauses)))
               (case ck
                 (:bool  (values 'bool (make-list n :initial-element 'bool) nil))
                 (:float (values 'f32 (make-list n :initial-element 'f32) nil))
                 (:int   (values 'i32 (make-list n :initial-element 'i32) nil))))))))))

  (defun spv-definsn-body (inst ext-p)
    "Build core:definsn body for SPIR-V / GLSL.std.450 instruction INST from DEFSPV, or (unsourced ...)."
    (multiple-value-bind (rtype ops lits) (spv-definsn-types inst)
      (if (null rtype)
          (cond
            (ext-p
             `((unsourced "[SPIRV-GLSL450]: reference-only DEFSPV clause, no scalar core body")))
            ((spvi-sem inst)
             `((unsourced "[SPIRV-SPEC]: reference-only or non-scalar DEFSPV, no core body")))
            (t
             `((unsourced "[SPIRV-SPEC]: no DEFSPV semantics body"))))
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
                `((let ,bindings
                    ,decls
                    ,action))
                `(,action)))))))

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
