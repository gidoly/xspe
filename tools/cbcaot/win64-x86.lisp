;;;; win64-x86.lisp - Win64 x64 ABI thunk and host-call shadow-space hooks for cbcaot --format=coff / --abi=win64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before src/rec/aot.lisp for the x86-64 cbcaot target (tools/cbcaot/CMakeLists.txt), deriving
;;;; all Win64 argument registers (RCX, RDX, R8, R9; XMM0..XMM3) from src/core/abi.lisp's (defabi win64).

(in-package :rec)

(defmacro define-cbcaot-win64-x86 ()
  (let* ((wregs (mapcar (lambda (r) (abi-reg-number 'win64 r)) (abi-args 'win64 :int)))
         (nflt (length (abi-args 'win64 :float)))
         (xmm-entry (find "XMM" (abi 'win64 :callee-saved-bits)
                          :key (lambda (e) (symbol-name (first e))) :test #'string-equal))
         (xmm-lo (second xmm-entry))
         (xmm-hi (third xmm-entry))
         (xmm-stride (ash (fifth xmm-entry) -3))
         (xmm-frame (* (1+ (- xmm-hi xmm-lo)) xmm-stride)))
    `(progn
       (defun rec-aot-win64-hcall-pre ()
         "allocate 32-byte Win64 home/shadow space before a host call"
         (rec-x86 (rec-form sub.r/m64.imm8) 0 4 0 32)
         nil)

       (defun rec-aot-win64-hcall-post ()
         "release 32-byte Win64 home/shadow space after a host call"
         (rec-x86 (rec-form add.r/m64.imm8) 0 4 0 32)
         nil)

       (defun aot-win64-sysv-save-bytes () ,xmm-frame)

       (defun rec-aot-win64-sysv-save ()
         "save Win64 callee-saved XMM registers (DEFABI win64 :callee-saved-bits) before a sysv_abi host call"
         (rec-x86 (rec-form sub.r/m64.imm32) 0 4 0 ,xmm-frame)
         ,@(loop for r from xmm-lo to xmm-hi for off from 0 by xmm-stride
                 collect `(rec-x86-at (rec-form movdqu.xmm/m128.xmm) ,r 4 ,off 0))
         nil)

       (defun rec-aot-win64-sysv-restore ()
         "restore Win64 callee-saved XMM registers after a sysv_abi host call"
         ,@(loop for r from xmm-lo to xmm-hi for off from 0 by xmm-stride
                 collect `(rec-x86-at (rec-form movdqu.xmm.xmm/m128) ,r 4 ,off 0))
         (rec-x86 (rec-form add.r/m64.imm32) 0 4 0 ,xmm-frame)
         nil)

       (defun rec-aot-emit-win64-thunk ()
         "emit Win64 x64 C-to-CBC thunk: 32B shadow + 112B regs[14] + 8B align = 152B frame"
         (setq *rec-pos* 0 *rec-aot-nrel* 0)
         (rec-x86 (rec-form sub.r/m64.imm32) 0 4 0 152)
         ,@(loop for r in wregs for k from 0
                 collect `(rec-x86-at (rec-form mov.r/m64.r64) ,r 4 ,(+ 32 (* 8 k)) 0))
         (rec-mov-imm 0 0)
         (rec-x86-at (rec-form mov.r/m64.r64) 0 4 64 0)
         (rec-x86-at (rec-form mov.r/m64.r64) 0 4 72 0)
         (dotimes (k ,nflt)
           (rec-x86-at (rec-form movsd.xmm/m64.xmm) k 4 (+ 80 (* 8 k)) 0))
         (rec-emit-m (rec-form lea.r64.m) ,(first wregs) 16 (rec-no-index) 1 0 0 0)
         (rec-aot-note 0 4)
         (rec-emit-m (rec-form lea.r64.m) ,(second wregs) 4 (rec-no-index) 1 32 0 0)
         (rec-x86 (rec-form call.rel32) 0 0 0 0)
         (rec-aot-note 0 0)
         (rec-x86 (rec-form movq.xmm.r/m64) 0 0 0 0)
         (rec-x86 (rec-form add.r/m64.imm32) 0 4 0 152)
         (rec-x86 (rec-form ret) 0 0 0 0)
         nil))))
(define-cbcaot-win64-x86)
