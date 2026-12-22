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
  ;; Normalized type tags for the 8-bit TY field in AIR's 32-bit instruction word
  ;; (0 = canonical default: i32 for integer ops, f32 for float ops).
  ;; Values 1, 5, 6, 7, 8, 9 match +aty-* in shade.lisp.
  (defconstant +air-ty-default+ 0)
  (defconstant +air-ty-f32+     1)
  (defconstant +air-ty-i32+     5)
  (defconstant +air-ty-i64+     6)
  (defconstant +air-ty-i8+      7)
  (defconstant +air-ty-i1+      8)
  (defconstant +air-ty-f16+     9)
  (defconstant +air-ty-i16+    10)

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

  (defun air-definsn-case-form (name rtype ops fenv)
    "Build a single instantiated LET/SETF form for AIR op NAME at (RTYPE, OPS, FENV)."
    (let* ((lam (air-sem-lambda name rtype :ops ops :fenv fenv))
           (params (second lam))
           (decls (third lam))
           (expr (fourth lam))
           (bindings
             (loop for p in params
                   for idx from 1
                   for op-ty in ops
                   for bits = (air-type-bits op-ty)
                   collect (cond
                             ((eq op-ty 'bool)
                              `(,p (aref (airst-p cpu) ,idx)))
                             ((= bits 64)
                              `(,p (aref (airst-r cpu) ,idx)))
                             (t
                              `(,p (logand (aref (airst-r cpu) ,idx) ,(1- (ash 1 bits))))))))
           (store (if (eq rtype 'bool)
                      `(setf (aref (airst-p cpu) 0) (logand ,expr 1))
                      `(setf (aref (airst-r cpu) 0) ,expr))))
      `(let ,bindings
         ,decls
         ,store)))

  (defun air-definsn-fenv-form (name rtype ops)
    "Dispatch float op NAME between *air-strict-fenv* (default: f32 FTZ, NaN/Inf preserved)
     and *air-fast-fenv* when FMF enables fast-math NaN/Inf flags."
    `(if (/= (logand fmf ,(logior +air-fmf-nnan+ +air-fmf-ninf+)) 0)
         ,(air-definsn-case-form name rtype ops *air-fast-fenv*)
         ,(air-definsn-case-form name rtype ops *air-strict-fenv*)))

  (defun air-definsn-body (o word16)
    "Build the DEFINSN semantics body for AIR op O on AIR-STATE, respecting TY and FMF."
    (let* ((name (airo-name o))
           (kind (airo-kind o))
           (sem (airo-sem o))
           (n (and sem (length (airs-params sem)))))
      (cond
        ((eq kind :barrier) (list word16))
        ((member kind '(:tex :deriv))
         `((setf (airst-exc cpu) 1) ,word16))
        ((string= name "select")
         `((case ty
             (,+air-ty-i8+  ,(air-definsn-case-form name 'i8  '(bool i8 i8)   *air-strict-fenv*))
             (,+air-ty-i16+ ,(air-definsn-case-form name 'i16 '(bool i16 i16) *air-strict-fenv*))
             (,+air-ty-f16+ ,(air-definsn-case-form name 'f16 '(bool f16 f16) *air-strict-fenv*))
             (,+air-ty-i64+ ,(air-definsn-case-form name 'i64 '(bool i64 i64) *air-strict-fenv*))
             (otherwise     ,(air-definsn-case-form name 'i32 '(bool i32 i32) *air-strict-fenv*)))
           ,word16))
        ((string= name "trunc")
         `((case ty
             (,+air-ty-i8+  ,(air-definsn-case-form name 'i8  '(i32) *air-strict-fenv*))
             (,+air-ty-i32+ ,(air-definsn-case-form name 'i32 '(i64) *air-strict-fenv*))
             (otherwise     ,(air-definsn-case-form name 'i16 '(i32) *air-strict-fenv*)))
           ,word16))
        ((or (string= name "zext") (string= name "sext"))
         `((case ty
             (,+air-ty-i16+ ,(air-definsn-case-form name 'i16 '(i8)  *air-strict-fenv*))
             (,+air-ty-i64+ ,(air-definsn-case-form name 'i64 '(i32) *air-strict-fenv*))
             (otherwise     ,(air-definsn-case-form name 'i32 '(i16) *air-strict-fenv*)))
           ,word16))
        ((or (string= name "fptoui") (string= name "fptosi"))
         `((case ty
             (,+air-ty-f16+ ,(air-definsn-fenv-form name 'i32 '(f16)))
             (,+air-ty-i64+ ,(air-definsn-fenv-form name 'i64 '(f32)))
             (otherwise     ,(air-definsn-fenv-form name 'i32 '(f32))))
           ,word16))
        ((or (string= name "uitofp") (string= name "sitofp"))
         `((case ty
             (,+air-ty-f16+ ,(air-definsn-fenv-form name 'f16 '(i32)))
             (,+air-ty-i64+ ,(air-definsn-fenv-form name 'f32 '(i64)))
             (otherwise     ,(air-definsn-fenv-form name 'f32 '(i32))))
           ,word16))
        ((string= name "fptrunc")
         `(,(air-definsn-fenv-form name 'f16 '(f32))
           ,word16))
        ((string= name "fpext")
         `(,(air-definsn-fenv-form name 'f32 '(f16))
           ,word16))
        ((string= name "bitcast")
         `((if (or (= ty ,+air-ty-f16+) (= ty ,+air-ty-i16+))
               ,(air-definsn-case-form name 'i16 '(f16) *air-strict-fenv*)
               ,(air-definsn-case-form name 'i32 '(f32) *air-strict-fenv*))
           ,word16))
        ((string= name "air.dot")
         `((if (= ty ,+air-ty-f16+)
               ,(air-definsn-fenv-form name 'f16 '(half2 half2))
               ,(air-definsn-fenv-form name 'f32 '(float2 float2)))
           ,word16))
        ((eq kind :icmp)
         `((case ty
             (,+air-ty-i8+  ,(air-definsn-case-form name 'bool '(i8 i8)   *air-strict-fenv*))
             (,+air-ty-i16+ ,(air-definsn-case-form name 'bool '(i16 i16) *air-strict-fenv*))
             (,+air-ty-i64+ ,(air-definsn-case-form name 'bool '(i64 i64) *air-strict-fenv*))
             (otherwise     ,(air-definsn-case-form name 'bool '(i32 i32) *air-strict-fenv*)))
           ,word16))
        ((or (eq kind :fcmp) (string= name "air.isnan") (string= name "air.isinf"))
         `((if (= ty ,+air-ty-f16+)
               ,(air-definsn-fenv-form name 'bool (make-list n :initial-element 'f16))
               ,(air-definsn-fenv-form name 'bool (make-list n :initial-element 'f32)))
           ,word16))
        (t
         (let ((ck (caar (airs-clauses sem))))
           (ecase ck
             (:bool
              `(,(air-definsn-case-form name 'bool (make-list n :initial-element 'bool) *air-strict-fenv*)
                ,word16))
             (:float
              `((if (= ty ,+air-ty-f16+)
                    ,(air-definsn-fenv-form name 'f16 (make-list n :initial-element 'f16))
                    ,(air-definsn-fenv-form name 'f32 (make-list n :initial-element 'f32)))
                ,word16))
             (:int
              `((case ty
                  (,+air-ty-i8+  ,(air-definsn-case-form name 'i8  (make-list n :initial-element 'i8)  *air-strict-fenv*))
                  (,+air-ty-i16+ ,(air-definsn-case-form name 'i16 (make-list n :initial-element 'i16) *air-strict-fenv*))
                  (,+air-ty-i64+ ,(air-definsn-case-form name 'i64 (make-list n :initial-element 'i64) *air-strict-fenv*))
                  (otherwise     ,(air-definsn-case-form name 'i32 (make-list n :initial-element 'i32) *air-strict-fenv*)))
                ,word16)))))))))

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
