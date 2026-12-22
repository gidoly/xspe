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

(in-package :isa.dxbc)

(defisa dxbc :width 32 :endian :little :state dxbc-decoded :insn-bytes :variable
  :doc "DirectX Bytecode (SM 5.0/5.1) SHDR/SHEX 32-bit opcode token ISA")

(defmacro define-dxbc-definsns ()
  (let ((forms nil)
        (seen (make-hash-table :test 'eql))
        (ordered (reverse *dxbc-inst-list*)))
    (dolist (inst ordered)
      (let ((op (dxbci-opcode inst)))
        (unless (gethash op seen)
          (setf (gethash op seen) t)
          (let* ((raw-name (dxbci-name inst))
                 (dot (and (> (dxbci-dst-count inst) 1) (position #\. raw-name)))
                 (base-name (if dot (subseq raw-name 0 dot) raw-name))
                 (sub-ops (when dot
                            (loop for other in ordered
                                  when (= (dxbci-opcode other) op)
                                  collect (dxbci-name other))))
                 (cls (dxbci-class inst))
                 (sym (intern (string-upcase base-name) :isa.dxbc))
                 (enc (format nil "ext:1 len:7 ctrl:13 ~11,'0B" op))
                 (update
                   (cond
                     ((or (= op +dxbc-op-dcl-uav-structured+)
                          (= op +dxbc-op-dcl-uav-raw+))
                      '((setf (dxbcd-uav-count cpu) (wrap 32 (+ (dxbcd-uav-count cpu) 1)))))
                     ((or (string= cls "Memory") (string= cls "Atomic"))
                      '((setf (dxbcd-mem-count cpu) (wrap 32 (+ (dxbcd-mem-count cpu) 1)))))
                     ((or (string= cls "Declaration") (string= cls "Sync"))
                      nil)
                     (t
                      '((setf (dxbcd-alu-count cpu) (wrap 32 (+ (dxbcd-alu-count cpu) 1))))))))
            (push `(definsn dxbc ,sym ,enc
                     (:asm ,base-name)
                     (:doc ,cls)
                     (:operands ,@(dxbci-params inst))
                     (:props :opcode ,op :class ,cls
                             :dst-count ,(dxbci-dst-count inst)
                             :result-class ,(dxbci-result-class inst)
                             ,@(when sub-ops `(:sub-ops ,sub-ops)))
                     ,@update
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
