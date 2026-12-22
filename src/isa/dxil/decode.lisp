;;;; decode.lisp - declarative core:definsn registration and decoder for DXIL (LLVM 3.7 bitcode).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each DXIL instruction registered in gen/ops.lisp is normalized to a 32-bit
;;;; key word reflecting its LLVM 3.7 bitcode Function-block encoding:
;;;;   [31:24] record  - LLVM Function-block record code (+func-inst-binop+,
;;;;                     +func-inst-cast+, +func-inst-cmp2+, +func-inst-vselect+,
;;;;                     or +func-inst-call+ for dx.op.* intrinsics)
;;;;   [23:16] sub     - discriminator (1 for float binop vs 0 for int binop;
;;;;                     atomicBinOp sub-opcode 0..8; 0 otherwise)
;;;;   [15:0]  code    - LLVM opcode, cmp predicate, or dx.op.* opcode number
;;;;
;;;; Each DEFINSN body instantiates the canonical DEFDXIL semantic expression
;;;; from sem.lisp / int.lisp / flt.lisp / mem.lisp over DXIL-STATE's
;;;; architectural value registers (r[1..N] / p[1..N] -> r[0] / p[0]) so isel
;;;; and the generalized solver inspect the real operation.
;;;;
;;;; Loaded after sem.lisp, int.lisp, flt.lisp, mem.lisp, cost.lisp, and emit.lisp
;;;; so every semantic entry is already defined.

(in-package :isa.dxil)

(defstruct (dxil-state (:conc-name dxst-))
  (r (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (p (make-array 64 :element-type '(unsigned-byte 1) :initial-element 0)
   :type (simple-array (unsigned-byte 1) (64)))
  (exc 0 :type (unsigned-byte 8)))

(defisa dxil :width 32 :endian :little :state dxil-state :insn-bytes :variable
  :doc "DirectX Intermediate Language (DXIL / LLVM 3.7 bitcode)")

(defregs dxil
  (gpr :count 64 :width 64 :role :gpr :slot dxst-r)
  (pred :count 64 :width 1 :slot dxst-p))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dxil-inst-record (inst)
    "LLVM 3.7 Function-block record code for DXIL instruction INST."
    (case (dxili-kind inst)
      (:binop  +func-inst-binop+)
      (:cast   +func-inst-cast+)
      ((:icmp :fcmp) +func-inst-cmp2+)
      (:select +func-inst-vselect+)
      (otherwise +func-inst-call+)))

  (defun dxil-inst-sub (inst)
    "8-bit discriminator (float binop flag or atomic sub-opcode) for INST."
    (cond ((eq (dxili-kind inst) :binop)
           (if (string= (dxili-class inst) "Float") 1 0))
          ((dxili-subcode inst) (dxili-subcode inst))
          (t 0)))

  (defun dxil-inst-key (inst)
    "Normalized 32-bit DXIL instruction key word for INST."
    (logior (ash (dxil-inst-record inst) 24)
            (ash (dxil-inst-sub inst) 16)
            (dxili-code inst)))

  (defun dxil-definsn-types (inst)
    "Return (values rtype ops) for canonical instantiation of DXIL instruction INST."
    (let* ((name (dxili-name inst))
           (kind (dxili-kind inst))
           (sem (dxili-sem inst))
           (n (length (dxils-params sem))))
      (cond
        ((string= name "select")            (values 'i32 '(bool i32 i32)))
        ((string= name "trunc")             (values 'i16 '(i32)))
        ((or (string= name "zext")
             (string= name "sext"))         (values 'i32 '(i16)))
        ((string= name "bitcast")           (values 'i32 '(f32)))
        ((or (string= name "fptoui")
             (string= name "fptosi"))       (values 'i32 '(f32)))
        ((or (string= name "uitofp")
             (string= name "sitofp"))       (values 'f32 '(i32)))
        ((string= name "fptrunc")           (values 'f16 '(f32)))
        ((string= name "fpext")             (values 'f32 '(f16)))
        ((or (string= name "isnan")
             (string= name "isinf"))        (values 'bool '(f32)))
        ((eq kind :icmp)                    (values 'bool '(i32 i32)))
        ((eq kind :fcmp)                    (values 'bool '(f32 f32)))
        ((eq kind :dxop-dot)                (values 'f32 (make-list n :initial-element 'f32)))
        ((string= name "bufferload")        (values 'i32 '(i32)))
        ((string= name "bufferstore")       (values 'void '(i32 i32)))
        ((eq kind :dxop-atomic)             (values 'i32 (make-list n :initial-element 'i32)))
        ((string= name "barrier")           (values 'void '(i32)))
        ((string= name "loadinput")         (values 'f32 '(i32 i32 i8 i32)))
        ((string= name "storeoutput")       (values 'void '(i32 i32 i8 f32)))
        ((string= name "createhandle")      (values 'i32 '(i8 i32 i32 bool)))
        ((string= name "cbufferloadlegacy") (values 'v4f32 '(i32 i32)))
        ((string= name "sample")            (values 'v4f32 '(i32 i32 f32 f32 f32 f32)))
        ((or (string= name "samplebias")
             (string= name "samplelevel"))  (values 'v4f32 '(i32 i32 f32 f32 f32 f32 f32)))
        ((string= name "samplegrad")        (values 'v4f32 '(i32 i32 f32 f32 f32 f32 f32 f32 f32 f32 f32 f32)))
        ((or (string= name "samplecmp")
             (string= name "samplecmplz"))  (values 'f32 '(i32 i32 f32 f32 f32 f32 f32)))
        ((string= name "textureload")       (values 'v4f32 '(i32 i32 i32 i32 i32)))
        ((string= name "getdimensions")     (values 'v4i32 '(i32 i32)))
        ((string= name "texturegather")     (values 'v4f32 '(i32 i32 f32 f32 f32 f32 i32)))
        ((string= name "texturegathercmp")  (values 'v4f32 '(i32 i32 f32 f32 f32 f32 i32 f32)))
        ((string= name "discard")           (values 'void '(bool)))
        ((or (string= name "threadid")
             (string= name "groupid")
             (string= name "threadidingroup")) (values 'i32 '(i32)))
        ((string= name "flatthreadid")      (values 'i32 nil))
        (t
         (let ((ck (caar (dxils-clauses sem))))
           (ecase ck
             (:bool  (values 'bool (make-list n :initial-element 'bool)))
             (:float (values 'f32 (make-list n :initial-element 'f32)))
             (:int   (values 'i32 (make-list n :initial-element 'i32)))))))))

  (defun dxil-definsn-body (inst)
    "Build the DEFINSN semantics body for DXIL instruction INST on DXIL-STATE."
    (multiple-value-bind (rtype ops) (dxil-definsn-types inst)
      (let* ((lam (dxil-sem-lambda (dxili-name inst) rtype :ops ops))
             (params (second lam))
             (decls (third lam))
             (expr (fourth lam))
             (rbits (dxil-type-bits rtype))
             (bindings
               (loop for p in params
                     for idx from 1
                     for ty in ops
                     for bits = (dxil-type-bits ty)
                     collect (cond
                               ((eq ty 'bool)
                                `(,p (aref (dxst-p cpu) ,idx)))
                               ((= bits 64)
                                `(,p (aref (dxst-r cpu) ,idx)))
                               (t
                                `(,p (logand (aref (dxst-r cpu) ,idx) ,(1- (ash 1 bits))))))))
             (action
               (cond
                 ((eq rtype 'void) expr)
                 ((eq rtype 'bool) `(setf (aref (dxst-p cpu) 0) (logand ,expr 1)))
                 ((> rbits 64)
                  `(let ((res ,expr))
                     (setf (aref (dxst-r cpu) 0) (ldb (byte 64 0) res)
                           (aref (dxst-r cpu) 1) (ldb (byte 64 64) res))))
                 (t `(setf (aref (dxst-r cpu) 0) ,expr)))))
        (if bindings
            `((let ,bindings
                ,decls
                ,action)
              0)
            `(,action 0))))))

(defun dxil-encode-key (record sub code)
  "Pack (RECORD SUB CODE) into a 32-bit DXIL decoder key word."
  (declare (type (unsigned-byte 8) record sub)
           (type (unsigned-byte 16) code))
  (logior (ash record 24) (ash sub 16) code))

(defmacro define-dxil-definsns ()
  (let ((forms nil)
        (insts (dxil-inst-list)))
    (dolist (inst insts)
      (let* ((name (dxili-name inst))
             (sym (intern (string-upcase name) :isa.dxil))
             (sem (dxili-sem inst))
             (enc (format nil "~8,'0B ~8,'0B ~16,'0B"
                          (dxil-inst-record inst)
                          (dxil-inst-sub inst)
                          (dxili-code inst)))
             (doc (or (and sem (dxils-doc sem)) name)))
        (push `(definsn dxil ,sym ,enc
                 (:asm ,name)
                 (:doc ,doc)
                 (:operands ,@(dxili-params inst))
                 (:props :kind ,(dxili-kind inst) :class ,(dxili-class inst) :code ,(dxili-code inst))
                 ,@(dxil-definsn-body inst))
              forms)))
    `(progn ,@(nreverse forms))))

(define-dxil-definsns)
(define-decoder dxil-decode dxil)
