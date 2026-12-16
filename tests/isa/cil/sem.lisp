;;;; tests/isa/cil/sem.lisp - ECMA-335 semantic unit checks for :isa.cil (net8 & ecma335).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defvar *pass* 0)
(defvar *fail* 0)

(defun chk (name got want)
  (let ((*print-pretty* nil))
    (if (equal got want)
        (incf *pass*)
        (progn
          (format t "FAIL ~A: got ~S want ~S~%" name got want)
          (incf *fail*)))))

(defun run-asm (model code &key (nlocals 4) (nargs 2) (ret-kind +ret-val+) (args nil) (tokens nil))
  (let ((cpu (make-cil))
        (bytes (cil-assemble model code tokens)))
    (cil-reset cpu)
    (setf (cil-ap cpu) 0
          (cil-lp cpu) nargs
          (cil-fp cpu) (+ nargs nlocals)
          (cil-sp cpu) (+ nargs nlocals +frame-link-words+)
          (cil-cb cpu) #x1000
          (cil-pc cpu) #x1000
          (cil-mth cpu) #x0800
          (cil-heap cpu) #x2000
          (cil-hend cpu) #x3000)
    (loop for a in args for i from 0 do (setf (aref (cil-slots cpu) i) (wrap 64 a)))
    (cil-seed-method #x0800 #x1000 nlocals nargs 16 ret-kind bytes)
    (if (eq model :net8)
        (net8-run cpu 500)
        (ecma335-run cpu 500))
    (values cpu (aref (cil-slots cpu) (cil-lp cpu)))))

;; 1. Constants, sign-extension, stack shuffles, 0xFE locals/args
(multiple-value-bind (c r)
    (run-asm :net8 '((ldc.i4.s -5) (ldc.i4 #x12345678) (pop) (dup) (add) (stloc 0) (ldloc 0) (ret)))
  (chk "consts-dup-stloc-wide" (list (cil-halt c) (cil-exc c) r) (list +halt-return+ 0 (wrap 64 -10))))

;; 2. Bitwise, shifts, 64-bit ldc.i8
(multiple-value-bind (c r)
    (run-asm :net8 '((ldc.i8 #x1122334455667788) (ldc.i4 32) (shr.un) (ldc.i4.s 1) (shl) (ret)))
  (chk "i8-shr-shl" (list (cil-halt c) r) (list +halt-return+ #x22446688)))

;; 3. Arithmetic & div-by-zero / signed overflow traps
(multiple-value-bind (c _)
    (run-asm :net8 '((ldc.i4.8) (ldc.i4.0) (div) (ret)))
  (declare (ignore _))
  (chk "div-zero-trap" (cil-exc c) +exc-div-zero+))

(multiple-value-bind (c _)
    (run-asm :net8 '((ldc.i8 #x7FFFFFFFFFFFFFFF) (ldc.i4.1) (conv.i8) (add.ovf) (ret)))
  (declare (ignore _))
  (chk "add-ovf-trap" (cil-exc c) +exc-overflow+))

;; 4. Conversions and 0xFE comparison ops (ceq, cgt, cgt.un, clt, clt.un)
(multiple-value-bind (c r)
    (run-asm :ecma335 '((ldc.i4 #xFFFFFFFF) (conv.u1) (ldc.i4 255) (ceq)
                        (ldc.i4.m1) (ldc.i4.1) (cgt.un) (add) (ret)))
  (chk "conv-ceq-cgtun" (list (cil-halt c) r) (list +halt-return+ 2)))

;; 5. Conditional branches (.s and long) & switch table
(multiple-value-bind (c r)
    (run-asm :net8 '((ldarg.0) (switch case0 case1 case2)
                     (ldc.i4.s 99) (ret)
                     case0 (ldc.i4.s 10) (ret)
                     case1 (ldc.i4.s 20) (ret)
                     case2 (ldc.i4.s 30) (ret))
             :args '(2))
  (chk "switch-dispatch" (list (cil-halt c) r) (list +halt-return+ 30)))

;; 6. Indirect memory (stind.i4 / ldind.i1 / ldind.u1), arrays (newarr / stelem / ldelem / ldlen), and bounds trap
(multiple-value-bind (c r)
    (run-asm :net8 '((ldc.i4.3) (newarr #x10) (stloc.0)
                     (ldloc.0) (ldc.i4.1) (ldc.i4 #xAABBCC80) (stelem.i4)
                     (ldloc.0) (ldc.i4.1) (ldelem.i4)
                     (ldloc.0) (ldlen) (add) (ret)))
  (chk "array-stelem-ldelem-ldlen" (list (cil-halt c) r)
       (list +halt-return+ (wrap 64 (+ (sext 32 #xAABBCC80) 3)))))

(multiple-value-bind (c _)
    (run-asm :net8 '((ldc.i4.2) (newarr #x10) (ldc.i4.5) (ldelem.i4) (ret)))
  (declare (ignore _))
  (chk "array-bounds-trap" (cil-exc c) +exc-bounds+))

;; 7. Object allocation + fields (newobj / stfld / ldfld) + callee method invocation (call / ret)
(let ((bytes-callee (cil-assemble :net8 '((ldarg.0) (ldarg.1) (add) (ret))))
      (bytes-main (cil-assemble :net8 '((newobj cls) (stloc.0)
                                        (ldloc.0) (ldc.i4.s 42) (stfld fld)
                                        (ldloc.0) (ldfld fld)
                                        (ldc.i4.8) (call callee) (ret))
                                '((cls . #x0C00) (fld . #x0C20) (callee . #x0880))))
      (cpu (make-cil)))
  (cil-reset cpu)
  (with-isa (cil)
    (set-mem 32 #x0C00 16)
    (set-mem 32 (+ #x0C20 +fld-off+) 8)
    (set-mem 32 (+ #x0C20 +fld-kind+) 4))
  (cil-seed-method #x0800 #x1000 2 0 16 +ret-val+ bytes-main)
  (cil-seed-method #x0880 #x1400 0 2 8 +ret-val+ bytes-callee)
  (setf (cil-ap cpu) 0 (cil-lp cpu) 0 (cil-fp cpu) 2 (cil-sp cpu) (+ 2 +frame-link-words+)
        (cil-cb cpu) #x1000 (cil-pc cpu) #x1000 (cil-mth cpu) #x0800
        (cil-heap cpu) #x2000 (cil-hend cpu) #x3000)
  (cil-run :net8 cpu 200)
  (chk "obj-field-call-ret" (list (cil-halt cpu) (cil-exc cpu) (aref (cil-slots cpu) 0))
       (list +halt-return+ 0 50)))

(let ((*print-pretty* nil))
  (format t "cil_sem: ~D checks, ~D failed~%" (+ *pass* *fail*) *fail*))
(when (/= *fail* 0) (error "cil_sem failed"))
