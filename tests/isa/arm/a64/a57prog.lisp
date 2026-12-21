;;;; a57prog.lisp - a program on the a57 model from reset to EL0 and back through the MMU, evaluated and lowered to C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The words are llvm-mc's (LLVM 19.1.7, --triple=aarch64), at RVBAR_EL3
;;;; #x40000000: EL3 enters Non-secure EL1 by ERET; EL1 turns the MMU on
;;;; (T0SZ 25, the 4 KiB tables MAIN writes at #x40100000: the code a 2 MiB
;;;; block for EL1, the data the next block for EL0 too), loads through it
;;;; and enters EL0; EL0 loads, adds, stores and calls SVC #0x42, whose
;;;; handler at VBAR_EL1 + #x400 reads its syndrome. The same file is
;;;; evaluated (a64_a57prog, with run.lisp calling MAIN) and lowered
;;;; (lower_a57): both print the same.
(in-package :isa.a64)

(defconstant +org+ #x40000000)
(defparameter *code*
  (coerce
   (list #xD2808020    ; mov x0, #0x401
         #xD51E1100    ; msr scr_el3, x0
         #xD2B00000    ; mov x0, #(1 << 31)
         #xD51C1100    ; msr hcr_el2, x0
         #xD28078A0    ; mov x0, #0x3c5
         #xD51E4000    ; msr spsr_el3, x0
         #x10000060    ; adr x0, el1
         #xD51E4020    ; msr elr_el3, x0
         #xD69F03E0    ; eret
         #x10003EE0    ; el1: adr x0, vec
         #xD518C000    ; msr vbar_el1, x0
         #xD29FE080    ; mov x0, #0xff04
         #xD518A200    ; msr mair_el1, x0
         #xD2800320    ; mov x0, #0x19
         #xF2A01000    ; movk x0, #0x80, lsl #16
         #xD5182040    ; msr tcr_el1, x0
         #xD2A80200    ; mov x0, #0x40100000
         #xD5182000    ; msr ttbr0_el1, x0
         #xD5381000    ; mrs x0, sctlr_el1
         #xB2400000    ; orr x0, x0, #1
         #xD5181000    ; msr sctlr_el1, x0
         #xD5033FDF    ; isb
         #xD2A80402    ; mov x2, #0x40200000
         #xF9400043    ; ldr x3, [x2]
         #xD518401F    ; msr spsr_el1, xzr
         #x10000060    ; adr x0, el0
         #xD5184020    ; msr elr_el1, x0
         #xD69F03E0    ; eret
         #xF9400444    ; el0: ldr x4, [x2, #8]
         #x91000484    ; add x4, x4, #1
         #xF9000844    ; str x4, [x2, #16]
         #xD4000841)   ; svc #0x42
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (32)) *code*))
;; at VBAR_EL1 + #x400 (#x40000C00): the synchronous exception from EL0
(defparameter *handler*
  (coerce
   (list #xD5385205    ; mrs x5, esr_el1
         #xD5384026    ; mrs x6, elr_el1
         #xD5384247    ; mrs x7, CurrentEL
         #xF9400848    ; ldr x8, [x2, #16]
         #x14000000)   ; done: b done
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (5)) *handler*))
(defvar *cpu* (make-a64))
(declaim (type a64 *cpu*))

(defun show (what v)
  (declare (type simple-string what) (type (unsigned-byte 64) v))
  (host-write-string what)
  (host-write-string " ")
  (host-write-hex v 16)
  (host-newline))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (host-wmem-reserve 39)
    (dotimes (i (length *code*)) (a64-bus-write32 (+ +org+ (* 4 i)) 0 (aref *code* i)))
    (dotimes (i (length *handler*)) (a64-bus-write32 (+ +org+ #xC00 (* 4 i)) 0 (aref *handler* i)))
    ;; L1[1] -> L2; L2[0] the code's block (AP 00), L2[1] the data's (AP 01); AF, SH 11, Attr1
    (a64-bus-write64 #x40100008 1 #x40101003)
    (a64-bus-write64 #x40101000 1 #x40000705)
    (a64-bus-write64 #x40101008 1 #x40200745)
    (a64-bus-write64 #x40200000 1 #x1111)
    (a64-bus-write64 #x40200008 1 #x41)
    (setf (a64-mpidr cpu) #x80000001 (a64-rvbar cpu) +org+)
    (a64-reset cpu)
    (let ((n (a64-run cpu (+ +org+ #xC10) 1000)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (a64-exc cpu))
      (host-newline))
    (show "pc" (a64-pc cpu))
    (show "x3, EL1 through the MMU" (aref (a64-x cpu) 3))
    (show "x4, EL0's" (aref (a64-x cpu) 4))
    (show "x5, ESR_EL1" (aref (a64-x cpu) 5))
    (show "x6, ELR_EL1" (aref (a64-x cpu) 6))
    (show "x7, CurrentEL" (aref (a64-x cpu) 7))
    (show "x8, EL0's store" (aref (a64-x cpu) 8))
    (show "PSTATE" (a64-pstate cpu))
    (show "SCTLR_EL1" (aref (a64-sr cpu) +sr-sctlr-el1+))))
