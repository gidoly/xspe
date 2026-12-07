;;;; state.lisp - the x86-64 machine state the semantics bodies read and write.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; x86-64 is never emulated: this state exists so that each form's semantics
;;;; is a function that can be run on sample values (the tests) and read by
;;;; ctil's selection. Sixteen general-purpose registers, sixteen vector
;;;; registers (the low 128 bits in XMM, the upper ones of a ymm in YMMH),
;;;; RFLAGS and MXCSR (flag registers with named fields), the x87 control,
;;;; status and tag words (FLDCW, FNSTCW, FNSTSW, FNINIT, FNCLEX), the fault a form
;;;; raised, and MVAL, the value of a memory-only operand (m64, m128): memory
;;;; itself is not modelled. The register files, the exceptions and the byte
;;;; order are declared with core's forms (docs/norm.md, topics 1-3 and 8);
;;;; the forms' bodies have the state type X86 in scope (WITH-ISA, defx86.lisp).

(in-package :isa.x86)

(defstruct (x86 (:conc-name x86-))
  (gprs (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  (xmm (make-array 16 :element-type '(unsigned-byte 128) :initial-element 0)
   :type (simple-array (unsigned-byte 128) (16)))
  (ymmh (make-array 16 :element-type '(unsigned-byte 128) :initial-element 0)
   :type (simple-array (unsigned-byte 128) (16)))
  (k (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (8)))
  (rflags 2 :type u64)                            ; bit 1 is reserved and reads 1 ([SDM] Vol. 1, 3.4.3)
  (mxcsr #x1F80 :type u32)                        ; SSE/AVX control and status (fp.lisp): at reset
  ;; the x87 FPU's control, status and tag words ([SDM] Vol. 1, 8.1.5, 8.1.3, 8.1.7), as FNINIT sets them
  ;; (FINIT/FNINIT's Operation); the register stack itself is not modelled yet
  (fcw #x37F :type u16)
  (fsw 0 :type u16)
  (ftw #xFFFF :type u16)
  (fault 0 :type u8)
  (mval 0 :type (unsigned-byte 256))              ; a memory-only operand (m64 ... m256)
  ;; the guest role (src/isa/x86/guest.lisp): the instruction's address, the next one's (a branch
  ;; writes it), the FS and GS segment bases (Vol. 3A, 3.4.4: the only non-zero bases of 64-bit mode)
  (rip 0 :type u64)
  (nrip 0 :type u64)
  (fsbase 0 :type u64)
  (gsbase 0 :type u64))

;; the register files ([SDM] Vol. 1, 3.4.1-3.4.3 and 10.2.3: RFLAGS's status
;; flags and MXCSR at their architectural positions, LSB-0)
(defregs x86
  (gpr :count 16 :width 64 :role :gpr :slot x86-gprs)
  (xmm :count 16 :width 128 :slot x86-xmm)
  (ymmh :count 16 :width 128 :slot x86-ymmh :doc "bits 255-128 of ymm n")
  (k :count 8 :width 64 :slot x86-k :doc "AVX-512 opmask registers k0-k7")
  (rflags :width 64 :role :flags :fields ((cf 0) (pf 2) (af 4) (zf 6) (sf 7) (df 10) (of 11)))
  (mxcsr :width 32 :fields ((ie 0) (de 1) (ze 2) (oe 3) (ue 4) (pe 5) (daz 6)
                            (im 7) (dm 8) (zm 9) (om 10) (um 11) (pm 12) (rc 13 2) (ftz 15)))
  (fcw :width 16 :fields ((im 0) (dm 1) (zm 2) (om 3) (um 4) (pm 5) (pc 8 2) (rc 10 2)))
  (fsw :width 16 :fields ((ie 0) (de 1) (ze 2) (oe 3) (ue 4) (pe 5) (sf 6) (es 7) (c0 8) (c1 9) (c2 10)
                          (top 11 3) (c3 14) (b 15)))
  (ftw :width 16))

;; the faults a form raises, by meaning ((raise kind) in a body: docs/norm.md,
;; topic 3), with the code X86-FAULT records: the vector + 1 of [SDM] Vol. 3A,
;; Table 6-1 *(unverified: Vol. 3A is not pinned)*: #DE 0, #DB 1, NMI 2, #BP 3, #OF 4, #BR 5, #UD 6, #NM 7, #DF 8,
;; the coprocessor segment overrun 9, #TS 10, #NP 11, #SS 12, #GP 13, #PF 14,
;; (15 reserved), #MF 16 (the x87's), #AC 17, #MC 18, #XM 19 (SSE's), #VE 20,
;; #CP 21 (the pinned Vol. 2's pages name #MF 16 and #XM 19; the same codes as
;; src/isa/i386/state.lisp). Nothing is written back after a raise: the body
;; leaves its block.
(defexceptions x86
  :place (x86-fault cpu)
  :exit (return-from x86-sem nil)
  :kinds ((:divide-error 1) (:debug 2) (:interrupt 3) (:breakpoint 4) (:overflow 5) (:bound 6)
          (:illegal 7) (:cop-unusable 8) (:double-fault 9) (:cop-overrun 10) (:invalid-tss 11)
          (:segment-not-present 12) (:stack-fault 13) (:protection 14) (:page-fault 15)
          (:x87-float 17) (:alignment 18) (:machine-check 19) (:float 20) (:virtualization 21)
          (:control-protection 22)))

;; memory is little-endian, 64-bit addresses ([SDM] Vol. 1, 1.3.1). A form's
;; register function reads no memory (MVAL stands for a memory-only operand);
;; its memory function (X86M/<name>, defx86.lisp) and the stack, string and
;; branch forms read and write it (MEM, SET-MEM; x86-load, x86-store for an
;; operand of 256 bits). isel's guest-memory model reads this order.
(defmem x86 :order :le :addr-width 64)

;; the control flow of the guest role ([SDM] Vol. 1, 3.5): RIP is the
;; instruction, NRIP the next one, which the step sets from the decoded
;; length (instructions are of variable length) and a branch writes; while an
;; instruction runs, RIP as the SDM reads it is NRIP (link-address)
(defcontrol x86 :pc (x86-rip cpu) :npc (x86-nrip cpu) :addr-width 64 :insn-bytes :variable)

;; an operand of W bits in memory at EA, and its store: 256 bits as two halves
(defmacro x86-load (w ea)
  (if (= w 256)
      `(dpb (mem 128 (+ ,ea 16)) (byte 128 128) (mem 128 ,ea))
      `(mem ,w ,ea)))
(defmacro x86-store (w ea v)
  (if (= w 256)
      `(progn (set-mem 128 ,ea (wrap 128 ,v)) (set-mem 128 (+ ,ea 16) (bit-field ,v 128 128)))
      `(set-mem ,w ,ea ,v)))

;; the time-stamp counter RDTSC reads ([SDM] Vol. 3B, 18.17): the machine's
;; (a machine defines it again); 0 here
(declaim (notinline x86-tsc))
(defun x86-tsc (cpu)
  (declare (type x86 cpu) (ignorable cpu))
  0)

;; the segment registers (ES CS SS DS FS GS: 0..5), as MOV r/m16, Sreg and MOV Sreg, r/m16 see them:
;; 64-bit mode's segments are flat, their bases 0 but FS's and GS's (Vol. 3A, 3.4.4), which the guest
;; role keeps apart (fsbase, gsbase); a selector reads 0 and a load changes nothing. A machine
;; defines them again when its software reads real selectors.
(declaim (notinline x86-sreg x86-set-sreg))
(defun x86-sreg (cpu n)
  (declare (type x86 cpu) (type u8 n) (ignorable cpu n))
  0)
(defun x86-set-sreg (cpu n v)
  (declare (type x86 cpu) (type u8 n) (ignorable cpu n v))
  nil)

;; deprecated: the fault names (de ud gp xm...) of (x86-raise de), as kinds
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *x86-faults*
    '((de :divide-error) (db :debug) (nmi :interrupt) (bp :breakpoint) (of :overflow) (br :bound)
      (ud :illegal) (nm :cop-unusable) (df :double-fault) (mf :x87-float) (ts :invalid-tss)
      (np :segment-not-present) (ss :stack-fault) (gp :protection) (pf :page-fault) (ac :alignment)
      (mc :machine-check) (xm :float) (ve :virtualization) (cp :control-protection)))
  (defun x86-fault-kind (name)
    (or (second (assoc (symbol-name name) *x86-faults* :key #'symbol-name :test #'string=))
        (error "unknown x86 fault ~S" name))))

;; general-purpose register N as W bits (8: its low byte; AH..BH are not modelled)
(defun x86-reg (cpu n w)
  (declare (type x86 cpu))
  (with-isa (x86) (wrap w (reg gpr n))))

;; a W-bit write of register N: a 32-bit write zero extends to 64 bits, an
;; 8- or 16-bit one keeps the rest ([SDM] Vol. 1, 3.4.1.1). defx86's
;; write-back spells it SET-REG-EXT with the operand's width.
(defun x86-set-reg (cpu n w v)
  (declare (type x86 cpu))
  (with-isa (x86)
    (case w
      (64 (set-reg-ext gpr n 64 v :zero))
      (32 (set-reg-ext gpr n 32 v :zero))
      (16 (set-reg-ext gpr n 16 v :keep))
      (t (set-reg-ext gpr n 8 v :keep)))))

;; vector register N as W (128 or 256) bits
(defun x86-vreg (cpu n w)
  (declare (type x86 cpu))
  (with-isa (x86)
    (if (= w 256)
        (dpb (reg ymmh n) (byte 128 128) (reg xmm n))
        (reg xmm n))))

;; a W-bit write of vector register N: a VEX form zeroes the bits above W,
;; a legacy SSE form keeps them
(defun x86-set-vreg (cpu n w v vex)
  (declare (type x86 cpu))
  (with-isa (x86)
    (set-reg xmm n (wrap 128 v))
    (cond ((= w 256) (set-reg ymmh n (bit-field v 128 128)))
          (vex (set-reg ymmh n 0))))
  nil)

;; the memory-only operand's value as W bits, and its write
(defmacro x86-mem (cpu w)
  `(ldb (byte ,w 0) (x86-mval ,cpu)))
(defmacro x86-set-mem (cpu w v)
  `(progn (setf (x86-mval ,cpu) (ldb (byte ,w 0) ,v)) nil))

;; RFLAGS's status flags one by one, outside a body (tests): deprecated
;; readers of the six slots there were, (reg-field rflags cf) in a body
(defun x86-flag (cpu name)
  "the status flag NAME (cf pf af zf sf of) of CPU"
  (declare (type x86 cpu))
  (ldb (byte 1 (ecase name (cf 0) (pf 2) (af 4) (zf 6) (sf 7) (of 11))) (x86-rflags cpu)))
(defun x86-set-flag (cpu name v)
  (declare (type x86 cpu))
  (setf (x86-rflags cpu)
        (dpb v (byte 1 (ecase name (cf 0) (pf 2) (af 4) (zf 6) (sf 7) (of 11))) (x86-rflags cpu))))
(defun x86-cf (cpu) (x86-flag cpu 'cf))
(defun x86-pf (cpu) (x86-flag cpu 'pf))
(defun x86-af (cpu) (x86-flag cpu 'af))
(defun x86-zf (cpu) (x86-flag cpu 'zf))
(defun x86-sf (cpu) (x86-flag cpu 'sf))
(defun x86-of (cpu) (x86-flag cpu 'of))
