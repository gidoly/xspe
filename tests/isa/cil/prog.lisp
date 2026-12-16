;;;; tests/isa/cil/prog.lisp - multi-method .NET CIL factorial + array sum program (eval and lowered C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defvar *cpu* (make-cil))
(declaim (type cil *cpu*))

(defmacro seed-asm (mth-addr code-addr nlocals nargs max-stack ret-kind code &optional tokens)
  (let ((bytes (cil-assemble :net8 code tokens)))
    `(with-isa (cil)
       (set-mem 32 (+ ,mth-addr +mth-code+) ,code-addr)
       (set-mem 32 (+ ,mth-addr +mth-nlocals+) ,nlocals)
       (set-mem 32 (+ ,mth-addr +mth-nargs+) ,nargs)
       (set-mem 32 (+ ,mth-addr +mth-max-stack+) ,max-stack)
       (set-mem 32 (+ ,mth-addr +mth-ret-kind+) ,ret-kind)
       ,@(loop for b in bytes for i from 0 collect `(set-mem 8 (+ ,code-addr ,i) ,b)))))

(define-entry main "main" ()
  (let ((cpu *cpu*)
        (steps 0)
        (res 0))
    (declare (type cil cpu) (type (unsigned-byte 32) steps) (type (unsigned-byte 64) res))
    (cil-reset cpu)
    (with-isa (cil)
      ;; Type/field metadata in guest memory
      (set-mem 32 #x0C00 16)
      (set-mem 32 (+ #x0C20 +fld-off+) 8)
      (set-mem 32 (+ #x0C20 +fld-kind+) 4))
    ;; Callee #x0880: iterative factorial(n) -> n!
    (seed-asm #x0880 #x1400 2 1 8 +ret-val+
              ((ldc.i4.1) (stloc.0)
               loop_top
               (ldarg.0) (ldc.i4.1) (ble.s loop_end)
               (ldloc.0) (ldarg.0) (mul) (stloc.0)
               (ldarg.0) (ldc.i4.1) (sub) (starg.s 0)
               (br.s loop_top)
               loop_end
               (ldloc.0) (ret)))
    ;; Main #x0800: obj.val = fact(5) (120), arr[0..2] = {10,20,30}, return obj.val + sum + arr.len
    (seed-asm #x0800 #x1000 3 0 16 +ret-val+
              ((newobj cls) (stloc.0)
               (ldloc.0) (ldc.i4.5) (call fact) (stfld fld)
               (ldc.i4.3) (newarr #x10) (stloc.1)
               (ldloc.1) (ldc.i4.0) (ldc.i4.s 10) (stelem.i4)
               (ldloc.1) (ldc.i4.1) (ldc.i4.s 20) (stelem.i4)
               (ldloc.1) (ldc.i4.2) (ldc.i4.s 30) (stelem.i4)
               (ldloc.0) (ldfld fld)
               (ldloc.1) (ldc.i4.0) (ldelem.i4) (add)
               (ldloc.1) (ldc.i4.1) (ldelem.i4) (add)
               (ldloc.1) (ldc.i4.2) (ldelem.i4) (add)
               (ldloc.1) (ldlen) (add)
               (ret))
              ((cls . #x0C00) (fld . #x0C20) (fact . #x0880)))
    (setf (cil-ap cpu) 0
          (cil-lp cpu) 0
          (cil-fp cpu) 3
          (cil-sp cpu) (+ 3 +frame-link-words+)
          (cil-cb cpu) #x1000
          (cil-pc cpu) #x1000
          (cil-mth cpu) #x0800
          (cil-heap cpu) #x2000
          (cil-hend cpu) #x3000)
    (setq steps (cil-run :net8 cpu 500))
    (setq res (aref (cil-slots cpu) (cil-lp cpu)))
    (host-write-string "cil: halt ")
    (host-write-dec (cil-halt cpu))
    (host-write-string ", exc ")
    (host-write-dec (cil-exc cpu))
    (host-write-string ", steps ")
    (host-write-dec steps)
    (host-write-string ", res ")
    (host-write-dec res)
    (host-newline))
  0)
