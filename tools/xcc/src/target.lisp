;;;; target.lisp - the targets: what the C standard leaves to an implementation (util.c's struct cc_target)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; *TARGETS* is generated into gen/targets.lisp by tools/xcc/targets.cmake from src/core/abi.lisp,
;;;; src/isa/*/abi.lisp, src/isa/*/(defisa ...), src/isa/*/cpuhost.cmake and src/isa/*/cabi.cmake
;;;; (same entries and order as gen/targets.h for the C xcc). A target is its index here.

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun target-index-by-name (name)
    (or (position name *targets* :key #'first :test #'string=) 0)))

(defconstant +ntargets+ #.(length *targets*))
(defconstant +tg-x86-64+ #.(target-index-by-name "x86_64-sysv"))
(defconstant +tg-x86-64-win64+ #.(target-index-by-name "x86_64-win64"))
(defconstant +tg-x86-64-darwin+ #.(target-index-by-name "x86_64-darwin"))
(defconstant +tg-aarch64+ #.(target-index-by-name "aarch64-aapcs"))
(defconstant +tg-arm+ #.(target-index-by-name "arm-aapcs"))
(defconstant +tg-aarch64-darwin+ #.(target-index-by-name "aarch64-darwin"))
(defconstant +tg-i386+ #.(target-index-by-name "i386-sysv"))

(defun tg-aarch64-p (tg)
  "1-bit predicate: T when TG is an AArch64 target (Linux/Android AAPCS64 or Apple Silicon Darwin)"
  (declare (type (unsigned-byte 32) tg))
  (or (= tg +tg-aarch64+) (= tg +tg-aarch64-darwin+)))

(defun tg-darwin-p (tg)
  "T when TG is a macOS/Darwin Mach-O target (x86_64-darwin or aarch64-darwin)"
  (declare (type (unsigned-byte 32) tg))
  (or (= tg +tg-x86-64-darwin+) (= tg +tg-aarch64-darwin+)))

(defun tg-win-p (tg)
  "T when TG is a Windows target (x86_64-win64)"
  (declare (type (unsigned-byte 32) tg))
  (= tg +tg-x86-64-win64+))

(defun tg-size-wchar (tg)
  "bytes of wchar_t (2 on Windows, 4 elsewhere)"
  (declare (type (unsigned-byte 32) tg))
  (if (tg-win-p tg) 2 4))

(defun tg-wchar-unsigned-p (tg)
  "T when wchar_t is unsigned (Windows unsigned short, ARM/AArch64 AAPCS Linux unsigned int)"
  (declare (type (unsigned-byte 32) tg))
  (or (= tg +tg-x86-64-win64+) (= tg +tg-aarch64+) (= tg +tg-arm+)))

(macrolet ((field (fn k doc)
             `(defun ,fn (tg)
                ,doc
                (declare (type (unsigned-byte 32) tg))
                (case tg
                  ,@(loop for e in *targets* for i from 0 collect `((,i) ,(nth k e)))
                  (t 0)))))
  (field tg-size-short 1 "bytes of short")
  (field tg-size-int 2 "bytes of int")
  (field tg-size-long 3 "bytes of long")
  (field tg-size-llong 4 "bytes of long long")
  (field tg-size-ptr 5 "bytes of a pointer")
  (field tg-size-ldouble 6 "bytes of long double")
  (field tg-max-align 7 "the greatest alignment: each type's is its size, up to this")
  (field tg-char-signed 8 "1: plain char is signed")
  (field tg-big-endian 9 "1: big-endian")
  (field tg-x86 10 "an x86 target's width, 64 or 32; 0 for another")
  (field tg-elf 13 "1: Unix/ELF target")
  (field tg-char-bits 14 "bits of a char (CHAR_BIT)")
  (field tg-unwind 15 "how the ABI unwinds: 0 not said, 1 tables, 2 a flag"))

(defmacro tg-name-to (tg emit)
  "the target's name, a byte at a time, each by (EMIT byte)"
  `(case ,tg
     ,@(loop for e in *targets* for i from 0
             collect `((,i) ,@(loop for c across (first e) collect `(,emit ,(char-code c)))))))

(defun scr-target-name (tg) (declare (type (unsigned-byte 32) tg)) (tg-name-to tg scr-byte))
(defun out-target-name (tg) (declare (type (unsigned-byte 32) tg)) (tg-name-to tg out-byte))
(defun msg-target-name (tg) (declare (type (unsigned-byte 32) tg)) (tg-name-to tg msg-byte))

(defun target-find-scr (off len)
  "the target named by the scratch's LEN bytes at OFF, or #xFFFFFFFF"
  (declare (type (unsigned-byte 32) off len))
  (let ((r #xFFFFFFFF))
    (declare (type (unsigned-byte 32) r))
    (macrolet ((tries ()
                 `(progn
                    ,@(loop for e in *targets* for i from 0
                            collect `(when (and (= r #xFFFFFFFF) (= len ,(length (first e)))
                                                ,@(loop for c across (first e) for j from 0
                                                        collect `(= (tx scr (+ off ,j)) ,(char-code c))))
                                       (setq r ,i))))))
      (tries))
    r))
