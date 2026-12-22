;;;; definsn.lisp - core:definsn registration, decoder, and executor for DXBC SM 5.0/5.1.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exposes every SM 5.0/5.1 wire opcode from gen/ops.lisp to the generalized
;;;; solver via CORE:DEFISA / CORE:DEFINSN over DXBC's 32-bit opcode token:
;;;;
;;;;   bit  31     : ext:1    (+dxbc-insn-ext+ extended opcode token follows)
;;;;   bits 30..24 : len:7    (instruction length in 32-bit DWORDs)
;;;;   bits 23..11 : ctrl:13  (control/modifier flags: _sat, _nz, sync, globalFlags)
;;;;   bits 10..0  : opcode   (11-bit SM 5.0/5.1 opcode constant)
;;;;
;;;; Each DEFINSN body instantiates the canonical DEFDXBC semantic tree from
;;;; int.lisp / flt.lisp / mem.lisp / ctrl.lisp over DXBC-DECODED's architectural
;;;; 32-bit temp register bank (r[1..N] -> r[0], plus r[1] for dual-dst ops) so
;;;; isel inspects the real operation.

(in-package :isa.dxbc)

(defisa dxbc :width 32 :endian :little :state dxbc-decoded :insn-bytes :variable
  :doc "DirectX Bytecode (SM 5.0/5.1) SHDR/SHEX 32-bit opcode token ISA")

(defregs dxbc
  (gpr :count 64 :width 32 :role :gpr :slot dxbcd-r))

(defun dxbc-sat-f32 (x)
  "DXBC _sat modifier: clamp f32 bits X to [+0.0, 1.0]; NaN and -0.0 become +0.0."
  (declare (type (unsigned-byte 32) x))
  (cond ((= (flt :f32 #x3F800000 x) 1) #x3F800000)
        ((= (flt :f32 0 x) 1) x)
        (t 0)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dxbc-definsn-types (inst)
    "Return (values rtype ops) for canonical 32-bit scalar instantiation of DXBC INST."
    (let* ((cls (dxbci-class inst))
           (rclass (dxbci-result-class inst))
           (sem (dxbci-sem inst))
           (n (length (dxbcs-params sem))))
      (cond
        ((member cls '("Memory" "Atomic" "Sync" "Control" "Declaration") :test #'string=)
         (values (if (eq rclass :void) 'void 'u32)
                 (make-list n :initial-element 'u32)))
        (t
         (let* ((ck (caar (dxbcs-clauses sem)))
                (op-ty (ecase ck
                         (:int 'u32)
                         (:float 'f32)))
                (rt (ecase rclass
                      (:same op-ty)
                      (:int 'u32)
                      (:float 'f32)
                      (:void 'void))))
           (values rt (make-list n :initial-element op-ty)))))))

  (defun dxbc-definsn-maybe-sat (expr sat-p)
    (if sat-p
        `(if (/= (ldb (byte 1 2) ctrl) 0)
             (dxbc-sat-f32 ,expr)
             ,expr)
        expr))

  (defun dxbc-definsn-bindings (params)
    (loop for p in params
          for idx from 1
          collect (if (eq p 'test-nz)
                      ;; Bit 18 of the opcode token (D3D10_SB_INSTRUCTION_TEST_BOOLEAN)
                      ;; is bit 7 of ctrl (bits 23..11).
                      `(,p (ldb (byte 1 7) ctrl))
                      `(,p (aref (dxbcd-r cpu) ,idx)))))

  (defun dxbc-definsn-sem-forms (group)
    "Build the instantiated DEFDXBC semantic forms for GROUP (1 or 2 sub-ops sharing an opcode)."
    (let* ((sorted (sort (copy-list group) #'< :key (lambda (i) (or (dxbci-dst-slot i) 0))))
           (first-inst (first sorted)))
      (if (= (length sorted) 1)
          (multiple-value-bind (rtype ops) (dxbc-definsn-types first-inst)
            (let* ((lam (dxbc-sem-lambda (dxbci-name first-inst) rtype :ops ops))
                   (params (second lam))
                   (decls (third lam))
                   (sat-p (or (eq rtype 'f32)
                              (member (dxbci-name first-inst) '("mov" "movc") :test #'string=)))
                   (expr (dxbc-definsn-maybe-sat (fourth lam) sat-p))
                   (action (if (eq rtype 'void)
                               expr
                               `(setf (aref (dxbcd-r cpu) 0) ,expr))))
              (if (null params)
                  (list action)
                  `((let ,(dxbc-definsn-bindings params)
                      ,decls
                      ,action)))))
          (let* ((rtypes nil)
                 (lams (mapcar (lambda (inst)
                                 (multiple-value-bind (rtype ops) (dxbc-definsn-types inst)
                                   (push rtype rtypes)
                                   (dxbc-sem-lambda (dxbci-name inst) rtype :ops ops)))
                               sorted))
                 (rtypes (nreverse rtypes))
                 (params (second (first lams)))
                 (decls (third (first lams)))
                 (bindings (dxbc-definsn-bindings params))
                 (stores (loop for inst in sorted
                               for lam in lams
                               for rt in rtypes
                               append `((aref (dxbcd-r cpu) ,(or (dxbci-dst-slot inst) 0))
                                        ,(dxbc-definsn-maybe-sat (fourth lam) (eq rt 'f32))))))
            `((let ,bindings
                ,decls
                (setf ,@stores))))))))

(defmacro define-dxbc-definsns ()
  (let ((forms nil)
        (seen (make-hash-table :test 'eql))
        (ordered (reverse *dxbc-inst-list*)))
    (dolist (inst ordered)
      (let ((op (dxbci-opcode inst)))
        (unless (gethash op seen)
          (setf (gethash op seen) t)
          (let* ((group (loop for other in ordered
                              when (= (dxbci-opcode other) op)
                              collect other))
                 (raw-name (dxbci-name inst))
                 (dot (and (> (dxbci-dst-count inst) 1) (position #\. raw-name)))
                 (base-name (if dot (subseq raw-name 0 dot) raw-name))
                 (sub-ops (when dot (mapcar #'dxbci-name group)))
                 (cls (dxbci-class inst))
                 (sym (intern (string-upcase base-name) :isa.dxbc))
                 (enc (format nil "ext:1 len:7 ctrl:13 ~11,'0B" op))
                 (sem-forms (dxbc-definsn-sem-forms group)))
            (push `(definsn dxbc ,sym ,enc
                     (:asm ,base-name)
                     (:doc ,cls)
                     (:operands ,@(dxbci-params inst))
                     (:props :opcode ,op :class ,cls
                             :dst-count ,(dxbci-dst-count inst)
                             :result-class ,(dxbci-result-class inst)
                             ,@(when sub-ops `(:sub-ops ,sub-ops)))
                     ,@sem-forms
                     ,op)
                  forms)))))
    `(progn ,@(nreverse forms))))

(define-dxbc-definsns)

(defun dxbc-illegal (cpu insn)
  (declare (type dxbc-decoded cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (setf (dxbcd-err cpu) 4)
  0)

(define-decoder dxbc-decode dxbc)
(define-executor dxbc-execute dxbc :illegal dxbc-illegal)
