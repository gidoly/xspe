;;;; stack.lisp - .NET CIL constants, locals/arguments, stack shuffles, and break.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defcil nop () nil)
(defcil break () (setf (cil-halt cpu) +halt-break+))

(defcil-n "LDARG.~D" (0 1 2 3) n () (arg n))
(defcil-n "LDLOC.~D" (0 1 2 3) n () (local n))
(defcil-n "STLOC.~D" (0 1 2 3) n (v) (set-local n v))

(defcil ldarg.s () (arg index))
(defcil starg.s (v) (set-arg index v))
(defcil ldloc.s () (local index))
(defcil stloc.s (v) (set-local index v))

(defcil ldarg () (arg index))
(defcil starg (v) (set-arg index v))
(defcil ldloc () (local index))
(defcil stloc (v) (set-local index v))

(defcil ldnull () 0)
(defcil ldc.i4.m1 () #xFFFFFFFFFFFFFFFF)
(defcil-n "LDC.I4.~D" (0 1 2 3 4 5 6 7 8) n () n)
(defcil ldc.i4.s () (wrap 64 (sext 8 val)))
(defcil ldc.i4 () (wrap 64 (sext 32 val)))
(defcil ldc.i8 () (mem 64 (+ (insn-pc) 1)))
(defcil ldc.r4 () (wrap 64 val))
(defcil ldc.r8 () (mem 64 (+ (insn-pc) 1)))

(defcil dup (v1) (push-slots v1 v1))
(defcil pop (v) nil)
