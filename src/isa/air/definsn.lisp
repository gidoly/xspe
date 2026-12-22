;;;; definsn.lisp - core:definsn registration, decoder, and executor for Apple Metal IR (AIR 2.9).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exposes every AIR 2.9 operation registered in schema.lisp to the
;;;; generalized solver via CORE:DEFISA / CORE:DEFINSN over a normalized
;;;; 32-bit instruction word:
;;;;
;;;;   bits 31..24 : fmf:8      (fast-math flags: +air-fmf-none+..+air-fmf-fast+)
;;;;   bits 23..16 : ty:8       (normalized type/lane tag)
;;;;   bits 15..10 : fn_code:6  (LLVM FUNC_CODE_INST_*: binop/cast/select/cmp2/call/unop)
;;;;   bit   9     : fp:1       (1 for float binop/unop/fcmp, 0 otherwise)
;;;;   bits  8..0  : subop:9    (LLVM binop/unop/cast/cmp code, or deterministic 1-based intrinsic ID)
;;;;
;;;; Each DEFINSN body instantiates the canonical DEFAIR semantic tree from
;;;; int.lisp / flt.lisp over AIR-STATE's architectural value registers
;;;; (r[1..N] / p[1..N] -> r[0] / p[0]) so isel inspects the real operation.

(in-package :isa.air)

(defstruct (air-state (:conc-name airst-))
  (r (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (64)))
  (p (make-array 64 :element-type '(unsigned-byte 1) :initial-element 0)
   :type (simple-array (unsigned-byte 1) (64)))
  (last-op 0 :type u32)
  (last-fmf 0 :type u8)
  (last-ty 0 :type u8)
  (insn-count 0 :type u32)
  (exc 0 :type u8))

(defisa air :width 32 :endian :little :state air-state :insn-bytes :variable
  :doc "Apple Metal IR (AIR 2.9) normalized 32-bit instruction set")

(defregs air
  (gpr :count 64 :width 64 :role :gpr :slot airst-r)
  (pred :count 64 :width 1 :slot airst-p))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun air-op-fn-code (kind)
    (ecase kind
      (:binop +fn-code-binop+)
      (:unop +fn-code-unop+)
      (:cast +fn-code-cast+)
      (:select +fn-code-select+)
      (:icmp +fn-code-cmp2+)
      (:fcmp +fn-code-cmp2+)
      ((:intr :tex :deriv :barrier) +fn-code-call+)))

  (defun air-op-fp-bit (name kind)
    (if (or (eq kind :unop)
            (eq kind :fcmp)
            (and (eq kind :binop)
                 (member name '("fadd" "fsub" "fmul" "fdiv" "frem") :test #'string=)))
        1
        0))

  (defun air-op-word (op &optional (fmf 0) (ty 0))
    "Build the normalized 32-bit AIR instruction word for OP with FMF and TY."
    (let ((sym (intern (string-upcase (air-op-key op)) :isa.air)))
      (isa-encode 'air sym :fmf fmf :ty ty)))

  (defun air-definsn-types (o)
    "Return (values rtype ops) for canonical instantiation of AIR op O,
     or NIL for texture/derivative/barrier ops."
    (let* ((name (airo-name o))
           (kind (airo-kind o))
           (sem (airo-sem o))
           (n (length (airs-params sem))))
      (cond
        ((member kind '(:tex :deriv :barrier)) nil)
        ((string= name "select") (values 'i32 '(bool i32 i32)))
        ((string= name "trunc") (values 'i16 '(i32)))
        ((or (string= name "zext") (string= name "sext")) (values 'i32 '(i16)))
        ((or (string= name "fptoui") (string= name "fptosi")) (values 'i32 '(f32)))
        ((or (string= name "uitofp") (string= name "sitofp")) (values 'f32 '(i32)))
        ((string= name "fptrunc") (values 'f16 '(f32)))
        ((string= name "fpext") (values 'f32 '(f16)))
        ((string= name "bitcast") (values 'i32 '(f32)))
        ((string= name "air.dot") (values 'f32 '(float2 float2)))
        ((eq kind :icmp) (values 'bool '(i32 i32)))
        ((eq kind :fcmp) (values 'bool '(f32 f32)))
        ((or (string= name "air.isnan") (string= name "air.isinf")) (values 'bool '(f32)))
        (t
         (let ((ck (caar (airs-clauses sem))))
           (ecase ck
             (:bool (values 'bool (make-list n :initial-element 'bool)))
             (:float (values 'f32 (make-list n :initial-element 'f32)))
             (:int (values 'i32 (make-list n :initial-element 'i32)))))))))

  (defun air-definsn-body (o word16)
    "Build the DEFINSN semantics body for AIR op O on AIR-STATE."
    (let* ((kind (airo-kind o))
           (meta `((setf (airst-last-op cpu) ,word16
                         (airst-last-fmf cpu) fmf
                         (airst-last-ty cpu) ty
                         (airst-insn-count cpu) (wrap 32 (+ (airst-insn-count cpu) 1)))
                   ,word16)))
      (cond
        ((eq kind :barrier) meta)
        ((member kind '(:tex :deriv))
         `((setf (airst-exc cpu) 1) ,@meta))
        (t
         (multiple-value-bind (rtype ops) (air-definsn-types o)
           (let* ((lam (air-sem-lambda (airo-name o) rtype :ops ops :fenv *air-ieee-fenv*))
                  (params (second lam))
                  (decls (third lam))
                  (expr (fourth lam))
                  (bindings
                    (loop for p in params
                          for idx from 1
                          for ty in ops
                          for bits = (air-type-bits ty)
                          collect (cond
                                    ((eq ty 'bool)
                                     `(,p (aref (airst-p cpu) ,idx)))
                                    ((= bits 64)
                                     `(,p (aref (airst-r cpu) ,idx)))
                                    (t
                                     `(,p (logand (aref (airst-r cpu) ,idx) ,(1- (ash 1 bits))))))))
                  (store (if (eq rtype 'bool)
                             `(setf (aref (airst-p cpu) 0) (logand ,expr 1))
                             `(setf (aref (airst-r cpu) 0) ,expr))))
             `((let ,bindings
                 ,decls
                 ,store)
               ,@meta))))))))

(defmacro define-air-definsns ()
  (let ((forms nil)
        (seen (make-hash-table :test 'eql))
        (next-intr 0))
    (dolist (o *air-op-list*)
      (let* ((name (airo-name o))
             (kind (airo-kind o))
             (fn-code (air-op-fn-code kind))
             (fp (air-op-fp-bit name kind))
             (subop (cond
                      ((member kind '(:binop :unop :cast :icmp :fcmp)) (airo-code o))
                      ((eq kind :select) 0)
                      (t (incf next-intr))))
             (word16 (logior (ash fn-code 10) (ash fp 9) subop))
             (sym (intern (string-upcase name) :isa.air))
             (sem (airo-sem o))
             (enc (format nil "fmf:8 ty:8 ~6,'0B ~1,'0B ~9,'0B" fn-code fp subop))
             (doc (or (and sem (airs-doc sem))
                      (airo-doc o)
                      (string-downcase (symbol-name kind)))))
        (when (gethash word16 seen)
          (error "AIR definsn encoding collision for ~A and ~A (word16=#x~4,'0X)"
                 name (gethash word16 seen) word16))
        (setf (gethash word16 seen) name)
        (push `(definsn air ,sym ,enc
                 (:asm ,name)
                 (:doc ,doc)
                 (:operands ,@(when sem (airs-params sem)))
                 (:props :kind ,kind :fn-code ,fn-code :fp ,fp :subop ,subop :code ,(airo-code o))
                 ,@(air-definsn-body o word16))
              forms)))
    `(progn ,@(nreverse forms))))

(define-air-definsns)

(defun air-illegal (cpu insn)
  (declare (type air-state cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (setf (airst-exc cpu) 1)
  0)

(define-decoder air-decode air)
(define-executor air-execute air :illegal air-illegal)
