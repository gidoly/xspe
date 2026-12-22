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

(in-package :isa.air)

(defstruct (air-state (:conc-name airst-))
  (last-op 0 :type u32)
  (last-fmf 0 :type u8)
  (last-ty 0 :type u8)
  (insn-count 0 :type u32)
  (exc 0 :type u8))

(defisa air :width 32 :endian :little :state air-state :insn-bytes :variable
  :doc "Apple Metal IR (AIR 2.9) normalized 32-bit instruction set")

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
      (isa-encode 'air sym :fmf fmf :ty ty))))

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
                 (setf (airst-last-op cpu) ,word16
                       (airst-last-fmf cpu) fmf
                       (airst-last-ty cpu) ty
                       (airst-insn-count cpu) (wrap 32 (+ (airst-insn-count cpu) 1)))
                 ,word16)
              forms)))
    `(progn ,@(nreverse forms))))

(define-air-definsns)

(defun air-illegal (cpu insn)
  (declare (type air-state cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (setf (airst-exc cpu) 1)
  0)

(define-decoder air-decode air)
(define-executor air-execute air :illegal air-illegal)
