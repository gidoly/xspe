;;;; insn.lisp - the MME's instructions: the ALU, add immediate, the bitfield moves, a register read, the branch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/mme.c (result, alu, step;
;;;; [SCARLETNX]), which is ported from Eden (src/video_core/macro.cpp, the
;;;; interpreter, and macro.h, its Opcode fields):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2020 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; An instruction is one 32-bit word (Eden's Opcode):
;;;;
;;;;   bits 2:0    the operation: 0 ALU, 1 add immediate, 2 insert a
;;;;               bitfield, 3 extract at a register's bit, 4 extract at
;;;;               an immediate's bit, 5 read a 3D register, 7 branch
;;;;   bits 6:4    the result operation (below); for a branch, bit 4 is
;;;;               "branch when not zero" and bit 5 "annul" (no delay slot)
;;;;   bit 7       exit (src/isa/nvmme/mme-exec.lisp)
;;;;   bits 10:8   the destination register
;;;;   bits 13:11  register A
;;;;   bits 16:14  register B
;;;;   bits 21:17  the ALU operation, or the bitfield's source bit
;;;;   bits 26:22  the bitfield's size
;;;;   bits 31:27  the bitfield's destination bit
;;;;   bits 31:14  the immediate, signed (it covers B and the fields above)
;;;;
;;;; The result operation says what happens to an ALU, add immediate or
;;;; bitfield result R, of destination D ("fetch" takes the call's next
;;;; parameter, 0 past the last; "send" sends a value to the method address
;;;; and moves the address by its increment):
;;;;
;;;;   0 D = fetch (R unused)        4 D = R, send R
;;;;   1 D = R                       5 D = fetch, method address = R
;;;;   2 D = R, method address = R   6 D = R, method address = R, send fetch
;;;;   3 D = fetch, send R           7 D = R, method address = R, send R's bits 17:12
;;;;
;;;; The ALU operations: 0 add, 1 add with carry, 2 subtract, 3 subtract
;;;; with borrow (the carry clear), 8 xor, 9 or, 10 and, 11 and-not, 12
;;;; nand. The add and subtract set the carry (an add's carry out; a
;;;; subtract's carry is 1 when it does not borrow); the others keep it.
;;;; The other codes (4 to 7, 13 to 31) are no operation of the hardware.
;;;; The mode decides what such a word does (the mme-alu-zero switch, the
;;;; maintainer's answer to question D3):
;;;;
;;;;   * mle (the switch off): it is no instruction. exec.lisp skips it and
;;;;     counts it (*MME-ILLEGAL*), as operation 6 is in both modes.
;;;;   * hle (the switch on): the result is 0, with its result operation, as
;;;;     ScarletNX gives it (mme.c, alu): counted (*MME-ALU-ZERO*), said once.

(in-package :isa.nvmme)

;;; ---- the method address and the sends ------------------------------------------------------------------------

(defmacro mme-set-method (v)
  "the method address from a result: its method and increment fields"
  `(set-reg maddr (logand ,v #x3FFFF)))

(defmacro mme-out (v)
  "V to the method address's method, the address then moved by its increment (in 12 bits)"
  (let ((at (gensym "AT")) (val (gensym "V")))
    `(let ((,at (reg-field maddr method)) (,val ,v))
       (declare (type (unsigned-byte 32) ,at ,val))
       (set-reg-field maddr method (logand (+ ,at (reg-field maddr incr)) #xFFF))
       (mme-send ,at ,val))))

(defmacro mme-result (rop d v)
  "result V of destination D, by result operation ROP (the header's table)"
  (let ((r (gensym "R")))
    `(let ((,r ,v))
       (declare (type (unsigned-byte 32) ,r))
       (case ,rop
         (0 (set-reg gpr ,d (mme-param)))
         (1 (set-reg gpr ,d ,r))
         (2 (set-reg gpr ,d ,r) (mme-set-method ,r))
         (3 (set-reg gpr ,d (mme-param)) (mme-out ,r))
         (4 (set-reg gpr ,d ,r) (mme-out ,r))
         (5 (set-reg gpr ,d (mme-param)) (mme-set-method ,r))
         (6 (set-reg gpr ,d ,r) (mme-set-method ,r) (mme-out (mme-param)))
         (otherwise (set-reg gpr ,d ,r) (mme-set-method ,r) (mme-out (logand (ash ,r -12) #x3F))))
       nil)))

(defmacro bf-mask (sz) `(- (ash 1 ,sz) 1))

;;; ---- the ALU (operation 0) -------------------------------------------------------------------------------------

;; (defalu name code body): the ALU operation CODE, with A and B the registers' values; BODY gives the result
(defmacro defalu (name code doc &body body)
  `(definsn nvmme ,name ,(format nil "---------- ~5,'0B b:3 a:3 d:3 - rop:3 - 000" code)
     (:doc ,doc)
     (let ((av (reg gpr a)) (bv (reg gpr b)))
       (declare (type (unsigned-byte 32) av bv) (ignorable av bv))
       (mme-result rop d (progn ,@body)))))

(defalu add 0 "Add: the carry out"
  (let ((s (+ av bv)))
    (declare (type (unsigned-byte 33) s))
    (set-reg-field flags carry (ash s -32))
    (wrap 32 s)))
(defalu addc 1 "Add with carry: the carry in and out"
  (let ((s (+ av bv (reg-field flags carry))))
    (declare (type (unsigned-byte 34) s))
    (set-reg-field flags carry (if (> s #xFFFFFFFF) 1 0))
    (wrap 32 s)))
(defalu sub 2 "Subtract: the carry 1 when it does not borrow"
  (progn (set-reg-field flags carry (if (>= av bv) 1 0))
         (wrap 32 (- av bv))))
(defalu subb 3 "Subtract with borrow: one more taken when the carry is clear"
  (let* ((borrow (- 1 (reg-field flags carry)))
         (sub (+ (the (unsigned-byte 33) bv) borrow)))
    (declare (type (unsigned-byte 1) borrow) (type (unsigned-byte 33) sub))
    (set-reg-field flags carry (if (>= av sub) 1 0))
    (wrap 32 (- av bv borrow))))
(defalu xor 8 "Exclusive or" (logxor av bv))
(defalu or 9 "Or" (logior av bv))
(defalu and 10 "And" (logand av bv))
(defalu andn 11 "And not: A and the complement of B" (logand av (wrap 32 (lognot bv))))
(defalu nand 12 "Not and" (wrap 32 (lognot (logand av bv))))

;;; ---- add immediate (1), the bitfields (2 to 4), the register read (5) -------------------------------------------

(definsn nvmme addi "imm:18 a:3 d:3 - rop:3 - 001"
  (:doc "Add immediate: A plus the signed immediate")
  (mme-result rop d (wrap 32 (+ (reg gpr a) (sext 18 imm)))))

(definsn nvmme bfins "db:5 sz:5 sb:5 b:3 a:3 d:3 - rop:3 - 010"
  (:doc "Insert: SZ bits of B from bit SB into A at bit DB")
  (let ((mask (bf-mask sz)))
    (declare (type (unsigned-byte 32) mask))
    (mme-result rop d (logior (logand (reg gpr a) (wrap 32 (lognot (wrap 32 (ash mask db)))))
                              (wrap 32 (ash (logand (ash (reg gpr b) (- sb)) mask) db))))))

(definsn nvmme bfextr "db:5 sz:5 sb:5 b:3 a:3 d:3 - rop:3 - 011"
  (:doc "Extract SZ bits of B from the bit that A's low 5 bits give, shifted left by DB")
  (mme-result rop d (wrap 32 (ash (logand (ash (reg gpr b) (- (logand (reg gpr a) 31))) (bf-mask sz)) db))))

(definsn nvmme bfexti "db:5 sz:5 sb:5 b:3 a:3 d:3 - rop:3 - 100"
  (:doc "Extract SZ bits of B from bit SB, shifted left by A's low 5 bits")
  (mme-result rop d (wrap 32 (ash (logand (ash (reg gpr b) (- sb)) (bf-mask sz)) (logand (reg gpr a) 31)))))

(definsn nvmme read "imm:18 a:3 d:3 ----- 101"
  (:doc "Read the 3D engine's register at A plus the signed immediate")
  (set-reg gpr d (mme-read (wrap 32 (+ (reg gpr a) (sext 18 imm))))))

;;; ---- the branch (7) ---------------------------------------------------------------------------------------------

(definsn nvmme bra "imm:18 a:3 --- - - an:1 nz:1 - 111"
  (:doc "Branch to pc plus the signed immediate when A is zero (NZ 0) or not (NZ 1); with AN, no delay slot")
  (let ((zero (= (reg gpr a) 0)))
    (when (if (= nz 1) (not zero) zero)
      (setf (mme-took cpu) 1)
      (if (= an 1)
          (branch-now (pc-rel (sext 18 imm)))
          (branch-to (pc-rel (sext 18 imm)))))
    nil))

;;; ---- the ALU codes that do not exist, in an hle build (the header) ------------------------------------------------
;;; Last, so that the other instructions keep their numbers in both modes.

(declaim (type (unsigned-byte 64) *mme-alu-zero*))
(defparameter *mme-alu-zero* 0)         ; words of an ALU code that does not exist, given the result 0 (hle)

(defun mme-alu-none ()
  "an ALU code that does not exist, in an hle build: counted, said once -> its result, 0"
  (setq *mme-alu-zero* (+ *mme-alu-zero* 1))
  (when (= *mme-alu-zero* 1)
    (say 0 "mme: an ALU operation that does not exist gives the result 0, as in ScarletNX (hle)"))
  0)

;; (defalu-zero name field): the ALU codes FIELD (5 bits, - any) give the result 0, with their result operation
(defmacro defalu-zero (name field)
  `(definsn nvmme ,name ,(format nil "---------- ~A b:3 a:3 d:3 - rop:3 - 000" field)
     (:doc "An ALU code that does not exist (hle): the result 0, with its result operation")
     (mme-result rop d (mme-alu-none))))

(build-case
 (:mme-alu-zero
  (defalu-zero alu-none-4 "001--")       ; 4 to 7
  (defalu-zero alu-none-13 "01101")      ; 13
  (defalu-zero alu-none-14 "0111-")      ; 14, 15
  (defalu-zero alu-none-16 "1----")))    ; 16 to 31
