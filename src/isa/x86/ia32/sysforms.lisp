;;;; sysforms.lisp - the forms of IA-32's system level: segments, far transfers, interrupts, the stack at its size.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded in a build with the i386-sys switch, after the generated forms
;;;; (gen/*.lisp) and before the tables (tables.lisp, guest.lisp's decoder),
;;;; so that a form here is one of the decoder's. Each form is written from
;;;; its page of [SDM] Vol. 2 (325383-093US), as x87forms.lisp's are, with
;;;; the system level's helpers (sys.lisp). Two kinds:
;;;;
;;;; - Forms whose page sdmgen does not read ("a system or segment operand
;;;;   is not modelled", "the 16-bit operand size is not read"; gen/unread.lisp
;;;;   names them): MOV to a segment register, PUSH and POP of one, LDS, LES,
;;;;   LSS, LFS, LGS, the far JMP, CALL and RET, IRET, INT n, INT3, INTO,
;;;;   INT1, HLT, CLI, STI, LGDT, LIDT, SGDT, SIDT, LLDT, LTR, SLDT, STR,
;;;;   LMSW, SMSW, CLTS, MOV to and from CR0-CR4 and DR0-DR7, INVLPG, INVD,
;;;;   CPUID, RDMSR, WRMSR, the 16-bit near branches, PUSHF, POPF, LOOP,
;;;;   ENTER, INS, OUTS.
;;;; - Forms sdmgen reads for a flat 32-bit program (gen/gp.lisp), described
;;;;   again: in their pages the stack is SS:ESP or SS:SP by the stack
;;;;   segment's B bit (StackAddrSize), the string instructions' operands
;;;;   DS:(E)SI (or a prefix's segment) and ES:(E)DI by the address size,
;;;;   LOOP's and JCXZ's count CX or ECX by the address size, a return's
;;;;   size the operand size, and LEA's result the offset, not the linear
;;;;   address. sdmgen reads each page as a flat program has it: the stack
;;;;   ESP with the base 0, ESI and EDI. These are the same pages with the
;;;;   sizes the instruction has (sys.lisp's I386-OSIZE and I386-ASIZE, the
;;;;   step's).
;;;;
;;;; A form whose operand size does not change it is written :opsize 32
;;;; (no 66H in its encoding): the decoder takes it with or without the
;;;; prefix (guest.lisp: an operand-size prefix on a form of no 16-bit
;;;; size). An r/m16 operand that the row names (LLDT r/m16) is such a one;
;;;; sdmgen gave these rows :opsize 16, which the decoder would only find
;;;; after 66H.

(in-package :isa.i386)

;;; ---- helpers ----------------------------------------------------------------------------

(defun i386-priv-p (cpu)
  "a privileged instruction may run: CPL 0 (real-address mode is CPL 0); else #GP(0) is raised"
  (declare (type i386 cpu))
  (if (= (i386-cpl cpu) 0) t (progn (i386-raise cpu +v-gp+ 0) nil)))

(defun i386-iopl-p (cpu)
  "CLI and STI may run: real-address mode, or CPL <= IOPL; else #GP(0) ([SDM] CLI, STI, with no VME or PVI)"
  (declare (type i386 cpu))
  (if (or (not (pe-p cpu)) (<= (i386-cpl cpu) (ldb (byte 2 12) (i386-eflags cpu))))
      t
      (progn (i386-raise cpu +v-gp+ 0) nil)))

(defun i386-mov-sreg (cpu n v)
  "MOV Sreg, r/m16: CS (1) and the numbers past GS are #UD; SS blocks interrupts for one instruction"
  (declare (type i386 cpu) (type u8 n) (type u32 v))
  (if (or (= n +cs+) (> n 5))
      (i386-raise cpu +v-ud+ 0)
      (when (and (= (i386-load-seg cpu n v) 1) (= n +ss+))
        (setf (i386-shadow cpu) 1)))
  nil)

(defun i386-pop-sreg (cpu n)
  "POP ES, SS, DS, FS, GS: the selector at the operand size, loaded, then the stack pointer moved"
  (declare (type i386 cpu) (type u8 n))
  (let* ((b (osize-bytes cpu)) (v (i386-peek cpu b 0)))
    (declare (type u8 b) (type u32 v))
    (when (and (= (i386-fault cpu) 0) (= (i386-load-seg cpu n (logand v #xFFFF)) 1))
      (i386-set-sp cpu (wrap 32 (+ (i386-sp cpu) b)))
      (when (= n +ss+) (setf (i386-shadow cpu) 1))))
  nil)

(defun i386-lxs (cpu n ea)
  "LDS, LES, LSS, LFS, LGS: the far pointer at EA (the offset at the operand size, then the selector)
   -> the offset, segment register N loaded"
  (declare (type i386 cpu) (type u8 n) (type u32 ea))
  (let* ((b (osize-bytes cpu)) (off (i386-lread cpu (* 8 b) ea)) (sel (i386-lread cpu 16 (wrap 32 (+ ea b)))))
    (declare (type u8 b) (type u32 off sel))
    (when (= (i386-fault cpu) 0)
      (i386-load-seg cpu n sel)
      (when (= n +ss+) (setf (i386-shadow cpu) 1)))
    off))

(defun i386-ldt-load (cpu which ea)
  "LGDT (WHICH 0) or LIDT (1): the limit (16 bits) and base at EA, the base's top byte 0 with a 16-bit
   operand size ([SDM] LGDT/LIDT)"
  (declare (type i386 cpu) (type u8 which) (type u32 ea))
  (when (i386-priv-p cpu)
    (let ((limit (i386-lread cpu 16 ea)) (base (i386-lread cpu 32 (wrap 32 (+ ea 2)))))
      (declare (type u32 limit base))
      (when (= (i386-osize cpu) 16) (setq base (logand base #xFFFFFF)))
      (when (= (i386-fault cpu) 0)
        (if (= which 0)
            (setf (i386-gdtb cpu) base (i386-gdtl cpu) limit)
            (setf (i386-idtb cpu) base (i386-idtl cpu) limit)))))
  nil)

(defun i386-dt-store (cpu which ea)
  "SGDT (WHICH 0) or SIDT (1): the limit and base at EA ([SDM] SGDT: with a 16-bit operand size the
   base's top byte is stored 0)"
  (declare (type i386 cpu) (type u8 which) (type u32 ea))
  (let ((limit (if (= which 0) (i386-gdtl cpu) (i386-idtl cpu)))
        (base (wrap 32 (if (= which 0) (i386-gdtb cpu) (i386-idtb cpu)))))
    (declare (type u32 limit base))
    (when (= (i386-osize cpu) 16) (setq base (logand base #xFFFFFF)))
    (i386-lwrite cpu 16 ea limit)
    (i386-lwrite cpu 32 (wrap 32 (+ ea 2)) base))
  nil)

(defun i386-lldt (cpu sel)
  "LLDT: an LDT descriptor (type 2) of the GDT, or a null selector (LDTR unusable) ([SDM] LLDT)"
  (declare (type i386 cpu) (type u32 sel))
  (when (i386-priv-p cpu)
    (cond ((not (pe-p cpu)) (i386-raise cpu +v-ud+ 0))
          ((= (logand sel #xFFFC) 0) (setf (i386-ldts cpu) (logand sel #xFFFF) (i386-ldtb cpu) 0 (i386-ldtl cpu) 0))
          ((logbitp 2 sel) (i386-raise cpu +v-gp+ (logand sel #xFFFC)))
          (t (let ((a (i386-desc-addr cpu sel)))
               (declare (type u64 a))
               (when (= (i386-fault cpu) 0)
                 (let* ((d (i386-desc-read cpu a)) (attr (desc-attr d)))
                   (declare (type u64 d) (type u32 attr))
                   (cond ((or (attr-s-p attr) (/= (attr-type attr) 2)) (i386-raise cpu +v-gp+ (logand sel #xFFFC)))
                         ((not (attr-present-p attr)) (i386-raise cpu +v-np+ (logand sel #xFFFC)))
                         (t (setf (i386-ldts cpu) (logand sel #xFFFF) (i386-ldtb cpu) (desc-base d)
                                  (i386-ldtl cpu) (desc-limit d))))))))))
  nil)

(defun i386-ltr (cpu sel)
  "LTR: an available TSS (type 1 or 9) of the GDT, marked busy ([SDM] LTR)"
  (declare (type i386 cpu) (type u32 sel))
  (when (i386-priv-p cpu)
    (cond ((not (pe-p cpu)) (i386-raise cpu +v-ud+ 0))
          ((or (= (logand sel #xFFFC) 0) (logbitp 2 sel)) (i386-raise cpu +v-gp+ (logand sel #xFFFC)))
          (t (let ((a (i386-desc-addr cpu sel)))
               (declare (type u64 a))
               (when (= (i386-fault cpu) 0)
                 (let* ((d (i386-desc-read cpu a)) (attr (desc-attr d)) (type (attr-type attr)))
                   (declare (type u64 d) (type u32 attr type))
                   (cond ((or (attr-s-p attr) (not (or (= type 1) (= type 9))))
                          (i386-raise cpu +v-gp+ (logand sel #xFFFC)))
                         ((not (attr-present-p attr)) (i386-raise cpu +v-np+ (logand sel #xFFFC)))
                         (t (setf (i386-sysacc cpu) 1)
                            (i386-lwrite cpu 8 (wrap 64 (+ a 5)) (logior (ldb (byte 8 40) d) 2))
                            (setf (i386-sysacc cpu) 0)
                            (setf (i386-trs cpu) (logand sel #xFFFF) (i386-trb cpu) (desc-base d)
                                  (i386-trl cpu) (desc-limit d) (i386-tra cpu) (logior attr 2))))))))))
  nil)

(defun i386-debug-reg (cpu n)
  "DRn as MOV r32, DRn reads it: DR4 and DR5 are DR6 and DR7 (CR4.DE clear; with DE set, #UD)"
  (declare (type i386 cpu) (type u8 n))
  (if (and (or (= n 4) (= n 5)) (logbitp 3 (i386-cr4 cpu)))
      (progn (i386-raise cpu +v-ud+ 0) 0)
      (aref (i386-dr cpu) (if (or (= n 4) (= n 5)) (+ n 2) n))))

(defun i386-set-debug-reg (cpu n v)
  (declare (type i386 cpu) (type u8 n) (type u32 v))
  (if (and (or (= n 4) (= n 5)) (logbitp 3 (i386-cr4 cpu)))
      (i386-raise cpu +v-ud+ 0)
      (setf (aref (i386-dr cpu) (if (or (= n 4) (= n 5)) (+ n 2) n)) v))
  nil)

;; the string instructions' operands ([SDM] MOVS ...: DS:(E)SI, or a segment prefix's, and ES:(E)DI)
(defun str-index (cpu r)
  (declare (type i386 cpu) (type u8 r))
  (if (= (i386-asize cpu) 16) (logand (gpr cpu r) #xFFFF) (gpr cpu r)))

(defun str-src (cpu)
  (declare (type i386 cpu))
  (wrap 32 (+ (aref (i386-sbase cpu) (i386-dseg cpu)) (str-index cpu 6))))

(defun str-dst (cpu)
  (declare (type i386 cpu))
  (wrap 32 (+ (aref (i386-sbase cpu) +es+) (str-index cpu 7))))

(defun str-adv (cpu r d)
  "index register R (ESI 6, EDI 7) moved by D bytes the way DF says, at the address size"
  (declare (type i386 cpu) (type u8 r d))
  (let* ((old (gpr cpu r)) (v (if (logbitp 10 (i386-eflags cpu)) (wrap 32 (- old d)) (wrap 32 (+ old d)))))
    (declare (type u32 old v))
    (setf (gpr cpu r) (if (= (i386-asize cpu) 16) (logior (logand old #xFFFF0000) (logand v #xFFFF)) v)))
  nil)

(defun i386-count-dec (cpu)
  "LOOP's count, CX or ECX by the address size, decremented -> the count after"
  (declare (type i386 cpu))
  (let ((c (wrap 32 (- (gpr cpu 1) 1))))
    (declare (type u32 c))
    (if (= (i386-asize cpu) 16)
        (progn (setf (gpr cpu 1) (logior (logand (gpr cpu 1) #xFFFF0000) (logand c #xFFFF))) (logand c #xFFFF))
        (progn (setf (gpr cpu 1) c) c))))

(defun i386-enter (cpu size level)
  "ENTER imm16, imm8 ([SDM] ENTER, its Operation for StackSize 32 and 16)"
  (declare (type i386 cpu) (type u32 size level))
  (let ((b (osize-bytes cpu)) (lv (logand level 31)))
    (declare (type u8 b) (type u32 lv))
    (i386-push cpu b (gpr cpu 5))
    (let ((frame (i386-sp cpu)))
      (declare (type u32 frame))
      (when (> lv 0)
        (dotimes (i (- lv 1))
              (let ((bp (wrap 32 (- (if (i386-stack32-p cpu) (gpr cpu 5) (logand (gpr cpu 5) #xFFFF)) b))))
                   (declare (type u32 bp))
                   (unless (i386-stack32-p cpu) (setq bp (logand bp #xFFFF)))
                   (setf (gpr cpu 5) (if (i386-stack32-p cpu) bp (logior (logand (gpr cpu 5) #xFFFF0000) bp)))
                   (i386-push cpu b (i386-lread cpu (* 8 b) (wrap 32 (+ (aref (i386-sbase cpu) +ss+) bp))))))
        (i386-push cpu b frame))
      (when (= (i386-fault cpu) 0)
        (setf (gpr cpu 5) (if (= b 2) (logior (logand (gpr cpu 5) #xFFFF0000) (logand frame #xFFFF)) frame))
        (i386-set-sp cpu (wrap 32 (- (i386-sp cpu) size))))))
  nil)

(defun i386-leave (cpu)
  "LEAVE: (E)SP from (E)BP at the stack's size, then (E)BP popped at the operand size"
  (declare (type i386 cpu))
  (let ((sp (gpr cpu 4)))
    (declare (type u32 sp))
    (i386-set-sp cpu (gpr cpu 5))
    (let ((v (i386-pop cpu (osize-bytes cpu))))
      (declare (type u32 v))
      (if (/= (i386-fault cpu) 0)
          (setf (gpr cpu 4) sp)
          (setf (gpr cpu 5) (if (= (i386-osize cpu) 16) (logior (logand (gpr cpu 5) #xFFFF0000) v) v)))))
  nil)

(defun i386-pusha (cpu b)
  "PUSHA (B 2), PUSHAD (4): EAX, ECX, EDX, EBX, the stack pointer before, EBP, ESI, EDI"
  (declare (type i386 cpu) (type u8 b))
  (let ((sp (gpr cpu 4)))
    (declare (type u32 sp))
    (dotimes (i 8)
      (i386-push cpu b (if (= i 4) sp (gpr cpu i))))
    (unless (= (i386-fault cpu) 0) (setf (gpr cpu 4) sp)))
  nil)

(defun i386-popa (cpu b)
  "POPA, POPAD: EDI, ESI, EBP, (the stack pointer's slot skipped), EBX, EDX, ECX, EAX"
  (declare (type i386 cpu) (type u8 b))
  ;; the eight slots read first, so that a fault leaves every register as it was; then read again and taken
  (dotimes (k 8) (i386-peek cpu b (* k b)))
  (when (= (i386-fault cpu) 0)
    (dotimes (k 8)
      (let ((r (- 7 k)) (v (i386-peek cpu b (* k b))))
        (declare (type u32 r v))
        (unless (= r 4)
          (setf (gpr cpu r) (if (= b 2) (logior (logand (gpr cpu r) #xFFFF0000) (logand v #xFFFF)) v)))))
    (i386-set-sp cpu (wrap 32 (+ (i386-sp cpu) (* 8 b)))))
  nil)

(defun i386-port-str-in (cpu w)
  "INS: W bits from port DX to ES:(E)DI"
  (declare (type i386 cpu) (type u8 w))
  (let ((v (if (i386-io-ok cpu w (logand (gpr cpu 2) #xFFFF)) (i386-port-in cpu w (logand (gpr cpu 2) #xFFFF)) 0)))
    (declare (type u32 v))
    (when (= (i386-fault cpu) 0) (i386-lwrite cpu w (str-dst cpu) v))
    (when (= (i386-fault cpu) 0) (str-adv cpu 7 (floor w 8))))
  nil)

(defun i386-port-str-out (cpu w)
  "OUTS: W bits from DS:(E)SI (or a prefix's segment) to port DX"
  (declare (type i386 cpu) (type u8 w))
  (let ((v (i386-lread cpu w (str-src cpu))))
    (declare (type u32 v))
    (when (and (= (i386-fault cpu) 0) (i386-io-ok cpu w (logand (gpr cpu 2) #xFFFF)))
      (i386-port-out cpu w (logand (gpr cpu 2) #xFFFF) v)
      (str-adv cpu 6 (floor w 8))))
  nil)

;;; ---- segment registers --------------------------------------------------------------------

(defx86 mov.sreg.r/m16 "8E /r"
  ((dest :reg sreg 16 :w) (src :rm gpr 16 :r :mem 16))
  (:asm "MOV Sreg, r/m16") (:page "MOV") (:opsize 32)
  (i386-mov-sreg cpu dest-n src)
  (sys-stop))

(defmacro define-sreg-stack (n push pop pushop popop)
  `(progn
     (defx86 ,push ,pushop () (:asm ,(format nil "PUSH ~A" (subseq (symbol-name push) 5))) (:page "PUSH") (:opsize 32)
       (i386-push cpu (osize-bytes cpu) (aref (i386-sel cpu) ,n))
       (sys-stop))
     ,@(when pop
         `((defx86 ,pop ,popop () (:asm ,(format nil "POP ~A" (subseq (symbol-name pop) 4))) (:page "POP") (:opsize 32)
             (i386-pop-sreg cpu ,n)
             (sys-stop))))))

(define-sreg-stack 0 push.es pop.es "06" "07")
(define-sreg-stack 1 push.cs nil "0E" nil)
(define-sreg-stack 2 push.ss pop.ss "16" "17")
(define-sreg-stack 3 push.ds pop.ds "1E" "1F")
(define-sreg-stack 4 push.fs pop.fs "0F A0" "0F A1")
(define-sreg-stack 5 push.gs pop.gs "0F A8" "0F A9")

(defmacro define-lxs (name16 name32 opcode n)
  `(progn
     (defx86 ,name16 ,(format nil "~A /r" opcode)
       ((dest :reg gpr 16 :w) (src :rm mem 32 :r :mem 32))
       (:asm ,(format nil "~A r16,m16:16" (subseq (symbol-name name16) 0 3))) (:page "LDS/LES/LFS/LGS/LSS") (:opsize 16)
       (let ((off (i386-lxs cpu ,n src-ea)))
         (sys-stop)
         (setq dest (wrap 16 off))))
     (defx86 ,name32 ,(format nil "~A /r" opcode)
       ((dest :reg gpr 32 :w) (src :rm mem 64 :r :mem 8))
       (:asm ,(format nil "~A r32,m16:32" (subseq (symbol-name name32) 0 3))) (:page "LDS/LES/LFS/LGS/LSS") (:opsize 32)
       (let ((off (i386-lxs cpu ,n src-ea)))
         (sys-stop)
         (setq dest off)))))

(define-lxs lds.r16.m16.16 lds.r32.m16.32 "C5" 3)
(define-lxs les.r16.m16.16 les.r32.m16.32 "C4" 0)
(define-lxs lss.r16.m16.16 lss.r32.m16.32 "0F B2" 2)
(define-lxs lfs.r16.m16.16 lfs.r32.m16.32 "0F B4" 4)
(define-lxs lgs.r16.m16.16 lgs.r32.m16.32 "0F B5" 5)

;;; ---- the stack ------------------------------------------------------------------------------

(defx86 push.r16 "50+rw" ((src :opreg gpr 16 :r)) (:asm "PUSH r16") (:page "PUSH") (:opsize 16)
  (i386-push cpu 2 src) (sys-stop))
(defx86 push.r32 "50+rd" ((src :opreg gpr 32 :r)) (:asm "PUSH r32") (:page "PUSH") (:opsize 32)
  (i386-push cpu 4 src) (sys-stop))
(defx86 push.r/m16 "FF /6" ((src :rm gpr 16 :r :mem 16)) (:asm "PUSH r/m16") (:page "PUSH") (:opsize 16)
  (i386-push cpu 2 src) (sys-stop))
(defx86 push.r/m32 "FF /6" ((src :rm gpr 32 :r :mem 32)) (:asm "PUSH r/m32") (:page "PUSH") (:opsize 32)
  (i386-push cpu 4 src) (sys-stop))
;; PUSH imm8: sign extended to the operand size
(defx86 push.imm8 "6A ib" ((src :imm imm 8 :r :sext 32)) (:asm "PUSH imm8") (:page "PUSH") (:opsize 32)
  (i386-push cpu (osize-bytes cpu) src) (sys-stop))
(defx86 push.imm16 "68 iw" ((src :imm imm 16 :r)) (:asm "PUSH imm16") (:page "PUSH") (:opsize 16)
  (i386-push cpu 2 src) (sys-stop))
(defx86 push.imm32 "68 id" ((src :imm imm 32 :r)) (:asm "PUSH imm32") (:page "PUSH") (:opsize 32)
  (i386-push cpu 4 src) (sys-stop))

(defx86 pop.r16 "58+ rw" ((dest :opreg gpr 16 :w)) (:asm "POP r16") (:page "POP") (:opsize 16)
  (let ((v (i386-pop cpu 2))) (sys-stop) (setq dest v)))
(defx86 pop.r32 "58+ rd" ((dest :opreg gpr 32 :w)) (:asm "POP r32") (:page "POP") (:opsize 32)
  (let ((v (i386-pop cpu 4))) (sys-stop) (setq dest v)))
(defx86 pop.r/m16 "8F /0" ((dest :rm gpr 16 :w :mem 16)) (:asm "POP r/m16") (:page "POP") (:opsize 16)
  (let ((v (i386-pop cpu 2))) (sys-stop) (setq dest v)))
(defx86 pop.r/m32 "8F /0" ((dest :rm gpr 32 :w :mem 32)) (:asm "POP r/m32") (:page "POP") (:opsize 32)
  (let ((v (i386-pop cpu 4))) (sys-stop) (setq dest v)))

(defx86 pusha "60" () (:asm "PUSHA") (:page "PUSHA/PUSHAD") (:opsize 16)
  (i386-pusha cpu 2) (sys-stop))
(defx86 pushad "60" () (:asm "PUSHAD") (:page "PUSHA/PUSHAD") (:opsize 32)
  (i386-pusha cpu 4) (sys-stop))
(defx86 popa "61" () (:asm "POPA") (:page "POPA/POPAD") (:opsize 16)
  (i386-popa cpu 2) (sys-stop))
(defx86 popad "61" () (:asm "POPAD") (:page "POPA/POPAD") (:opsize 32)
  (i386-popa cpu 4) (sys-stop))

;; PUSHF pushes FLAGS; PUSHFD EFLAGS with VM and RF cleared ([SDM] PUSHF: 'EFLAGS AND 00FCFFFFH')
;; in virtual-8086 mode below IOPL 3 the four are #GP(0) (I386-VM86-IOPL-P)
(defx86 pushf "9C" () (:asm "PUSHF") (:page "PUSHF/PUSHFD/PUSHFQ") (:opsize 16)
  (when (i386-vm86-iopl-p cpu) (i386-push cpu 2 (logand (i386-eflags cpu) #xFFFF))) (sys-stop))
(defx86 pushfd "9C" () (:asm "PUSHFD") (:page "PUSHF/PUSHFD/PUSHFQ") (:opsize 32)
  (when (i386-vm86-iopl-p cpu) (i386-push cpu 4 (logand (i386-eflags cpu) #x00FCFFFF))) (sys-stop))
(defx86 popf "9D" () (:asm "POPF") (:page "POPF/POPFD/POPFQ") (:opsize 16)
  (i386-vm86-iopl-p cpu) (sys-stop)
  (let ((v (i386-pop cpu 2))) (sys-stop) (i386-set-flags cpu v 2 (i386-cpl cpu))))
(defx86 popfd "9D" () (:asm "POPFD") (:page "POPF/POPFD/POPFQ") (:opsize 32)
  (i386-vm86-iopl-p cpu) (sys-stop)
  (let ((v (i386-pop cpu 4))) (sys-stop) (i386-set-flags cpu v 4 (i386-cpl cpu))))

(defx86 enter.imm16.imm8 "C8 iw ib" ((dest :imm imm 16 :r) (src :imm imm 8 :r)) (:asm "ENTER imm16, imm8")
  (:page "ENTER") (:opsize 32)
  (i386-enter cpu dest src) (sys-stop))
;; the row "C8 iw 01" (ENTER imm16, 1) is the same instruction with the level byte 01: as one encoding with
;; the byte an immediate (the generated form took it as a fixed byte after the opcode, where the
;; immediate's low byte is)
(defx86 enter.imm16.1 "C8 iw ib" ((dest :imm imm 16 :r) (src :imm imm 8 :r)) (:asm "ENTER imm16, 1") (:page "ENTER")
  (:opsize 32)
  (i386-enter cpu dest src) (sys-stop))
(defx86 leave "C9" () (:asm "LEAVE") (:page "LEAVE") (:opsize 32)
  (i386-leave cpu) (sys-stop))
(defx86 leave~2 "C9" () (:asm "LEAVE") (:page "LEAVE") (:opsize 32)
  (i386-leave cpu) (sys-stop))

;;; ---- near branches at the operand size ([SDM] CALL, JMP, RET, LOOP, Jcc) --------------------
;;; EIP is the next instruction's offset; a branch with a 16-bit operand size keeps 16 bits of its target
;;; (the step, guest.lisp)

(defx86 call.rel16 "E8 cw" ((src :imm rel 16 :r)) (:asm "CALL rel16") (:page "CALL") (:opsize 16)
  (let ((back eip)) (i386-push cpu 2 back) (sys-stop) (setq eip (wrap 32 (+ back (sext 16 src))))))
(defx86 call.rel32 "E8 cd" ((src :imm rel 32 :r)) (:asm "CALL rel32") (:page "CALL") (:opsize 32)
  (let ((back eip)) (i386-push cpu 4 back) (sys-stop) (setq eip (wrap 32 (+ back (sext 32 src))))))
(defx86 call.r/m16 "FF /2" ((src :rm gpr 16 :r :mem 16)) (:asm "CALL r/m16") (:page "CALL") (:opsize 16)
  (let ((back eip)) (i386-push cpu 2 back) (sys-stop) (setq eip src)))
(defx86 call.r/m32 "FF /2" ((src :rm gpr 32 :r :mem 32)) (:asm "CALL r/m32") (:page "CALL") (:opsize 32)
  (let ((back eip)) (i386-push cpu 4 back) (sys-stop) (setq eip src)))
(defx86 jmp.rel16 "E9 cw" ((src :imm rel 16 :r)) (:asm "JMP rel16") (:page "JMP") (:opsize 16)
  (setq eip (wrap 32 (+ eip (sext 16 src)))))
(defx86 jmp.r/m16 "FF /4" ((src :rm gpr 16 :r :mem 16)) (:asm "JMP r/m16") (:page "JMP") (:opsize 16)
  (setq eip src))
;; RET (C3, C2 iw): the return address popped at the operand size
(defx86 ret "C3" () (:asm "RET") (:page "RET") (:opsize 32)
  (let ((v (i386-pop cpu (osize-bytes cpu)))) (sys-stop) (setq eip v)))
(defx86 ret.imm16 "C2 iw" ((src :imm imm 16 :r)) (:asm "RET imm16") (:page "RET") (:opsize 32)
  (let ((v (i386-pop cpu (osize-bytes cpu))))
    (sys-stop)
    (i386-set-sp cpu (wrap 32 (+ (i386-sp cpu) src)))
    (setq eip v)))

(defx86 jcxz.rel8 "E3 cb" ((src :imm rel 8 :r)) (:asm "JCXZ rel8") (:page "Jcc") (:opsize 32)
  (when (= (str-index cpu 1) 0) (setq eip (wrap 32 (+ eip (sext 8 src))))))
(defx86 jecxz.rel8 "E3 cb" ((src :imm rel 8 :r)) (:asm "JECXZ rel8") (:page "Jcc") (:opsize 32)
  (when (= (str-index cpu 1) 0) (setq eip (wrap 32 (+ eip (sext 8 src))))))
(defx86 loop.rel8 "E2 cb" ((src :imm rel 8 :r)) (:asm "LOOP rel8") (:page "LOOP/LOOPcc") (:opsize 32)
  (when (/= (i386-count-dec cpu) 0) (setq eip (wrap 32 (+ eip (sext 8 src))))))
(defx86 loope.rel8 "E1 cb" ((src :imm rel 8 :r)) (:asm "LOOPE rel8") (:page "LOOP/LOOPcc") (:opsize 32)
  (when (and (/= (i386-count-dec cpu) 0) (= zf 1)) (setq eip (wrap 32 (+ eip (sext 8 src))))))
(defx86 loopne.rel8 "E0 cb" ((src :imm rel 8 :r)) (:asm "LOOPNE rel8") (:page "LOOP/LOOPcc") (:opsize 32)
  (when (and (/= (i386-count-dec cpu) 0) (= zf 0)) (setq eip (wrap 32 (+ eip (sext 8 src))))))

;; LEA: the effective address, the offset in its segment ([SDM] LEA), with the address size
(defx86 lea.r16.m "8D /r" ((dest :reg gpr 16 :w) (src :rm mem 64 :r :mem 8)) (:asm "LEA r16,m") (:page "LEA")
  (:opsize 16)
  (setq dest (wrap 16 (i386-eoff cpu))))
(defx86 lea.r32.m "8D /r" ((dest :reg gpr 32 :w) (src :rm mem 64 :r :mem 8)) (:asm "LEA r32,m") (:page "LEA")
  (:opsize 32)
  (setq dest (i386-eoff cpu)))

;; XLAT: AL from [DS:(E)BX + AL] (or a prefix's segment)
(defx86 xlatb "D7" () (:asm "XLATB") (:page "XLAT/XLATB") (:opsize 32)
  (let* ((off (if (= (i386-asize cpu) 16)
                  (logand (+ (logand (gpr cpu 3) #xFFFF) (logand (gpr cpu 0) #xFF)) #xFFFF)
                  (wrap 32 (+ (gpr cpu 3) (logand (gpr cpu 0) #xFF)))))
         (v (i386-lread cpu 8 (wrap 32 (+ (aref (i386-sbase cpu) (i386-dseg cpu)) off)))))
    (sys-stop)
    (setf (gpr cpu 0) (dpb v (byte 8 0) (gpr cpu 0)))))

;;; ---- far transfers ------------------------------------------------------------------------

(defx86 jmp.ptr16.16 "EA iw iw" ((dest :imm imm 16 :r) (src :imm imm 16 :r)) (:asm "JMP ptr16:16") (:page "JMP")
  (:opsize 16)
  (i386-jmp-far cpu src dest) (sys-stop))
(defx86 jmp.ptr16.32 "EA id iw" ((dest :imm imm 32 :r) (src :imm imm 16 :r)) (:asm "JMP ptr16:32") (:page "JMP")
  (:opsize 32)
  (i386-jmp-far cpu src dest) (sys-stop))
(defx86 jmp.m16.16 "FF /5" ((src :rm mem 32 :r :mem 32)) (:asm "JMP m16:16") (:page "JMP") (:opsize 16)
  (let ((off (i386-lread cpu 16 src-ea)) (sel (i386-lread cpu 16 (wrap 32 (+ src-ea 2)))))
    (sys-stop) (i386-jmp-far cpu sel off) (sys-stop)))
(defx86 jmp.m16.32 "FF /5" ((src :rm mem 64 :r :mem 8)) (:asm "JMP m16:32") (:page "JMP") (:opsize 32)
  (let ((off (i386-lread cpu 32 src-ea)) (sel (i386-lread cpu 16 (wrap 32 (+ src-ea 4)))))
    (sys-stop) (i386-jmp-far cpu sel off) (sys-stop)))
(defx86 call.ptr16.16 "9A iw iw" ((dest :imm imm 16 :r) (src :imm imm 16 :r)) (:asm "CALL ptr16:16") (:page "CALL")
  (:opsize 16)
  (i386-call-far cpu src dest) (sys-stop))
(defx86 call.ptr16.32 "9A id iw" ((dest :imm imm 32 :r) (src :imm imm 16 :r)) (:asm "CALL ptr16:32") (:page "CALL")
  (:opsize 32)
  (i386-call-far cpu src dest) (sys-stop))
(defx86 call.m16.16 "FF /3" ((src :rm mem 32 :r :mem 32)) (:asm "CALL m16:16") (:page "CALL") (:opsize 16)
  (let ((off (i386-lread cpu 16 src-ea)) (sel (i386-lread cpu 16 (wrap 32 (+ src-ea 2)))))
    (sys-stop) (i386-call-far cpu sel off) (sys-stop)))
(defx86 call.m16.32 "FF /3" ((src :rm mem 64 :r :mem 8)) (:asm "CALL m16:32") (:page "CALL") (:opsize 32)
  (let ((off (i386-lread cpu 32 src-ea)) (sel (i386-lread cpu 16 (wrap 32 (+ src-ea 4)))))
    (sys-stop) (i386-call-far cpu sel off) (sys-stop)))
(defx86 ret~2 "CB" () (:asm "RET") (:page "RET") (:opsize 32)
  (i386-ret-far cpu 0) (sys-stop))
(defx86 ret.imm16~2 "CA iw" ((src :imm imm 16 :r)) (:asm "RET imm16") (:page "RET") (:opsize 32)
  (i386-ret-far cpu src) (sys-stop))
(defx86 iret "CF" () (:asm "IRET") (:page "IRET/IRETD/IRETQ") (:opsize 16)
  (i386-iret cpu) (sys-stop))
(defx86 iretd "CF" () (:asm "IRETD") (:page "IRET/IRETD/IRETQ") (:opsize 32)
  (i386-iret cpu) (sys-stop))

;;; ---- interrupts ------------------------------------------------------------------------------
;;; INT n, INT3 and INTO are software interrupts (the gate's DPL checked); INT1 is not ([SDM] INT n's
;;; Operation: "IF software interrupt (* Generated by INT n, INT3, or INTO; does not apply to INT1 *)").
;;; The return address is the next instruction.

(defx86 int.imm8 "CD ib" ((src :imm imm 8 :r)) (:asm "INT imm8") (:page "INT n/INTO/INT3/INT1") (:opsize 32)
  (i386-deliver cpu src (i386-neip cpu) 1 0 0) (sys-stop))
(defx86 int3 "CC" () (:asm "INT3") (:page "INT n/INTO/INT3/INT1") (:opsize 32)
  (i386-deliver cpu 3 (i386-neip cpu) 1 0 0) (sys-stop))
(defx86 into "CE" () (:asm "INTO") (:page "INT n/INTO/INT3/INT1") (:opsize 32)
  (when (= of 1) (i386-deliver cpu 4 (i386-neip cpu) 1 0 0)) (sys-stop))
(defx86 int1 "F1" () (:asm "INT1") (:page "INT n/INTO/INT3/INT1") (:opsize 32)
  (i386-deliver cpu 1 (i386-neip cpu) 0 0 0) (sys-stop))

(defx86 hlt "F4" () (:asm "HLT") (:page "HLT") (:opsize 32)
  (when (i386-priv-p cpu) (setf (i386-halted cpu) 1)) (sys-stop))
(defx86 cli "FA" () (:asm "CLI") (:page "CLI") (:opsize 32)
  (when (i386-iopl-p cpu) (setf (i386-eflags cpu) (logand (i386-eflags cpu) (wrap 32 (lognot +fl-if+))))) (sys-stop))
;; STI: "the processor responds to the external, maskable interrupts after the next instruction is
;; executed" when IF was clear ([SDM] STI)
(defx86 sti "FB" () (:asm "STI") (:page "STI") (:opsize 32)
  (when (i386-iopl-p cpu)
    (unless (logbitp 9 (i386-eflags cpu)) (setf (i386-shadow cpu) 1))
    (setf (i386-eflags cpu) (logior (i386-eflags cpu) +fl-if+)))
  (sys-stop))

;;; ---- system registers -----------------------------------------------------------------------

(defx86 lgdt.m "0F 01 /2" ((src :rm mem 64 :r :mem 8)) (:asm "LGDT m16&32") (:page "LGDT/LIDT") (:opsize 32)
  (i386-ldt-load cpu 0 src-ea) (sys-stop))
(defx86 lidt.m "0F 01 /3" ((src :rm mem 64 :r :mem 8)) (:asm "LIDT m16&32") (:page "LGDT/LIDT") (:opsize 32)
  (i386-ldt-load cpu 1 src-ea) (sys-stop))
(defx86 sgdt.m "0F 01 /0" ((dest :rm mem 64 :w :mem 8)) (:asm "SGDT m") (:page "SGDT") (:opsize 32)
  (i386-dt-store cpu 0 dest-ea) (sys-stop))
(defx86 sidt.m "0F 01 /1" ((dest :rm mem 64 :w :mem 8)) (:asm "SIDT m") (:page "SIDT") (:opsize 32)
  (i386-dt-store cpu 1 dest-ea) (sys-stop))
(defx86 lldt.r/m16 "0F 00 /2" ((src :rm gpr 16 :r :mem 16)) (:asm "LLDT r/m16") (:page "LLDT") (:opsize 32)
  (i386-lldt cpu src) (sys-stop))
(defx86 ltr.r/m16 "0F 00 /3" ((src :rm gpr 16 :r :mem 16)) (:asm "LTR r/m16") (:page "LTR") (:opsize 32)
  (i386-ltr cpu src) (sys-stop))
;; SLDT, STR, SMSW to a register at the operand size (the upper bits 0), to memory 16 bits
(defx86 sldt.r/m16 "0F 00 /0" ((dest :rm gpr 16 :w :mem 16)) (:asm "SLDT r/m16") (:page "SLDT") (:opsize 16)
  (setq dest (i386-ldts cpu)))
(defx86 sldt.r32/m16 "0F 00 /0" ((dest :rm gpr 32 :w :mem 16)) (:asm "SLDT r32/m16") (:page "SLDT") (:opsize 32)
  (setq dest (i386-ldts cpu)))
(defx86 str.r/m16 "0F 00 /1" ((dest :rm gpr 16 :w :mem 16)) (:asm "STR r/m16") (:page "STR") (:opsize 16)
  (setq dest (i386-trs cpu)))
(defx86 str.r32/m16 "0F 00 /1" ((dest :rm gpr 32 :w :mem 16)) (:asm "STR r32/m16") (:page "STR") (:opsize 32)
  (setq dest (i386-trs cpu)))
(defx86 smsw.r/m16 "0F 01 /4" ((dest :rm gpr 16 :w :mem 16)) (:asm "SMSW r/m16") (:page "SMSW") (:opsize 16)
  (setq dest (wrap 16 (i386-cr0 cpu))))
(defx86 smsw.r32/m16 "0F 01 /4" ((dest :rm gpr 32 :w :mem 16)) (:asm "SMSW r32/m16") (:page "SMSW") (:opsize 32)
  (setq dest (i386-cr0 cpu)))
;; LMSW: CR0's PE, MP, EM, TS from the operand; it does not clear PE ([SDM] LMSW)
(defx86 lmsw.r/m16 "0F 01 /6" ((src :rm gpr 16 :r :mem 16)) (:asm "LMSW r/m16") (:page "LMSW") (:opsize 32)
  (when (i386-priv-p cpu)
    (i386-set-cr cpu 0 (logior (logand (i386-cr0 cpu) (wrap 32 (lognot #xE))) (logand src #xF)
                               (logand (i386-cr0 cpu) 1))))
  (sys-stop))
(defx86 clts "0F 06" () (:asm "CLTS") (:page "CLTS") (:opsize 32)
  (when (i386-priv-p cpu) (setf (i386-cr0 cpu) (logand (i386-cr0 cpu) (wrap 32 (lognot 8))))) (sys-stop))
;; MOV to and from CRn and DRn: the r/m is a register whatever the mod ([SDM] MOV-Move to/from Control
;; Registers: "the 2 bits in the mod field are ignored"; this decoder takes mod 11 only)
(defx86 mov.r32.cr "0F 20 /r" ((dest :rm gpr 32 :w) (src :reg gpr 32 :r)) (:asm "MOV r32, CR0-CR7")
  (:page "MOV-Move to/from Control Registers") (:opsize 32)
  (let ((v (if (i386-priv-p cpu) (i386-cr cpu src-n) 0))) (sys-stop) (setq dest (wrap 32 v))))
(defx86 mov.cr.r32 "0F 22 /r" ((dest :reg gpr 32 :w) (src :rm gpr 32 :r)) (:asm "MOV CR0-CR7, r32")
  (:page "MOV-Move to/from Control Registers") (:opsize 32)
  (when (i386-priv-p cpu) (i386-set-cr cpu dest-n src)) (sys-stop))
(defx86 mov.r32.dr "0F 21 /r" ((dest :rm gpr 32 :w) (src :reg gpr 32 :r)) (:asm "MOV r32, DR0-DR7")
  (:page "MOV-Move to/from Debug Registers") (:opsize 32)
  (let ((v (if (i386-priv-p cpu) (i386-debug-reg cpu src-n) 0))) (sys-stop) (setq dest v)))
(defx86 mov.dr.r32 "0F 23 /r" ((dest :reg gpr 32 :w) (src :rm gpr 32 :r)) (:asm "MOV DR0-DR7, r32")
  (:page "MOV-Move to/from Debug Registers") (:opsize 32)
  (when (i386-priv-p cpu) (i386-set-debug-reg cpu dest-n src)) (sys-stop))
(defx86 invlpg.m "0F 01 /7" ((src :rm mem 8 :r :mem 8)) (:asm "INVLPG m") (:page "INVLPG") (:opsize 32)
  (when (i386-priv-p cpu) (i386-tlb-flush-page cpu src-ea) (i386-cache-flush)) (sys-stop))
;; INVD: the caches are not described (no cache holds data apart from memory): it has nothing to do
(defx86 invd "0F 08" () (:asm "INVD") (:page "INVD") (:opsize 32)
  (i386-priv-p cpu) (sys-stop))

(defx86 cpuid "0F A2" () (:asm "CPUID") (:page "CPUID") (:opsize 32)
  (i386-cpuid cpu))
(defx86 rdmsr "0F 32" () (:asm "RDMSR") (:page "RDMSR") (:opsize 32)
  (let ((v (if (i386-priv-p cpu) (i386-rdmsr cpu ecx) 0)))
    (sys-stop)
    (setq eax (wrap 32 v) edx (wrap 32 (ash v -32)))))
(defx86 wrmsr "0F 30" () (:asm "WRMSR") (:page "WRMSR") (:opsize 32)
  (when (i386-priv-p cpu) (i386-wrmsr cpu ecx (logior (ash edx 32) eax)))
  (sys-stop))
;; RDTSC: #GP(0) at CPL > 0 with CR4.TSD set
(defx86 rdtsc "0F 31" () (:asm "RDTSC") (:page "RDTSC") (:opsize 32)
  (when (and (logbitp 2 (i386-cr4 cpu)) (/= (i386-cpl cpu) 0) (pe-p cpu)) (i386-raise cpu +v-gp+ 0))
  (sys-stop)
  (let ((v (i386-tsc cpu))) (setq eax (wrap 32 v) edx (wrap 32 (ash v -32)))))

;;; ---- the string instructions ----------------------------------------------------------------

(defmacro define-movs (name op w)
  `(defx86 ,name ,op () (:asm ,(symbol-name name)) (:page "MOVS/MOVSB/MOVSW/MOVSD/MOVSQ") (:opsize ,(if (= w 16) 16 32))
     (let ((v (i386-lread cpu ,w (str-src cpu))))
       (sys-stop)
       (i386-lwrite cpu ,w (str-dst cpu) v)
       (sys-stop)
       (str-adv cpu 6 ,(floor w 8)) (str-adv cpu 7 ,(floor w 8)))))
(define-movs movsb "A4" 8)
(define-movs movsw "A5" 16)
(define-movs movsd "A5" 32)

(defmacro define-stos (name op w)
  `(defx86 ,name ,op () (:asm ,(symbol-name name)) (:page "STOS/STOSB/STOSW/STOSD/STOSQ") (:opsize ,(if (= w 16) 16 32))
     (i386-lwrite cpu ,w (str-dst cpu) (wrap ,w (gpr cpu 0)))
     (sys-stop)
     (str-adv cpu 7 ,(floor w 8))))
(define-stos stosb "AA" 8)
(define-stos stosw "AB" 16)
(define-stos stosd "AB" 32)

(defmacro define-lods (name op w)
  `(defx86 ,name ,op () (:asm ,(symbol-name name)) (:page "LODS/LODSB/LODSW/LODSD/LODSQ") (:opsize ,(if (= w 16) 16 32))
     (let ((v (i386-lread cpu ,w (str-src cpu))))
       (sys-stop)
       (setf (gpr cpu 0) ,(if (= w 32) 'v `(dpb v (byte ,w 0) (gpr cpu 0))))
       (str-adv cpu 6 ,(floor w 8)))))
(define-lods lodsb "AC" 8)
(define-lods lodsw "AD" 16)
(define-lods lodsd "AD" 32)

;; CMPS: [src] - [dst]; SCAS: AL/AX/EAX - [dst] (the flags as SUB's)
(defmacro define-cmps (name op w scas)
  `(defx86 ,name ,op () (:asm ,(symbol-name name))
     (:page ,(if scas "SCAS/SCASB/SCASW/SCASD" "CMPS/CMPSB/CMPSW/CMPSD/CMPSQ")) (:opsize ,(if (= w 16) 16 32))
     (let* ((a ,(if scas `(wrap ,w (gpr cpu 0)) `(i386-lread cpu ,w (str-src cpu))))
            (b (i386-lread cpu ,w (str-dst cpu)))
            (temp (wrap ,w (- a b))))
       (sys-stop)
       ,@(unless scas `((str-adv cpu 6 ,(floor w 8))))
       (str-adv cpu 7 ,(floor w 8))
       (psetq cf (borrow-out ,w a b) af (borrow-out 4 a b) of (sub-overflow ,w a b))
       (setq pf (even-parity 8 (wrap 8 temp)) zf (b2i (= temp 0)) sf (bit-at temp ,(- w 1))))))
(define-cmps cmpsb "A6" 8 nil)
(define-cmps cmpsw "A7" 16 nil)
(define-cmps cmpsd "A7" 32 nil)
(define-cmps scasb "AE" 8 t)
(define-cmps scasw "AF" 16 t)
(define-cmps scasd "AF" 32 t)

(defx86 insb "6C" () (:asm "INSB") (:page "INS/INSB/INSW/INSD") (:opsize 32)
  (i386-port-str-in cpu 8) (sys-stop))
(defx86 insw "6D" () (:asm "INSW") (:page "INS/INSB/INSW/INSD") (:opsize 16)
  (i386-port-str-in cpu 16) (sys-stop))
(defx86 insd "6D" () (:asm "INSD") (:page "INS/INSB/INSW/INSD") (:opsize 32)
  (i386-port-str-in cpu 32) (sys-stop))
(defx86 outsb "6E" () (:asm "OUTSB") (:page "OUTS/OUTSB/OUTSW/OUTSD") (:opsize 32)
  (i386-port-str-out cpu 8) (sys-stop))
(defx86 outsw "6F" () (:asm "OUTSW") (:page "OUTS/OUTSB/OUTSW/OUTSD") (:opsize 16)
  (i386-port-str-out cpu 16) (sys-stop))
(defx86 outsd "6F" () (:asm "OUTSD") (:page "OUTS/OUTSB/OUTSW/OUTSD") (:opsize 32)
  (i386-port-str-out cpu 32) (sys-stop))

;; RSM ([SDM] Vol. 2B, RSM): the state an SMI saved, back (sys.lisp)
(defx86 rsm "0F AA" () (:asm "RSM") (:page "RSM") (:opsize 32)
  (i386-rsm cpu) (sys-stop))

;; CMPXCHG ([SDM] Vol. 2, CMPXCHG): sdmgen leaves the page unread for IA-32 (gen/gp.lisp has no form), so it
;; CMPXCHG r/m{8,16,32}, r{8,16,32} are defined in misc.lisp (user-mode i486+ forms).

;;; ---- protected-mode descriptor checks, RDPMC, SYSENTER/SYSEXIT, and privileged forms -------

(defun i386-lsl (cpu sel)
  "LSL: segment limit of SEL when CPL and RPL may see it (code, data, LDT, or TSS), else 2^32"
  (declare (type i386 cpu) (type u32 sel))
  (if (= (logand sel #xFFFC) 0)
      #x100000000
      (let* ((ldt (logbitp 2 sel)) (off (logand sel #xFFF8)) (limit (if ldt (i386-ldtl cpu) (i386-gdtl cpu)))
             (cpl (i386-cpl cpu)))
        (declare (type u32 off limit cpl))
        (if (> (+ off 7) limit)
            #x100000000
            (let* ((d (i386-desc-read cpu (wrap 64 (+ (if ldt (i386-ldtb cpu) (i386-gdtb cpu)) off))))
                   (attr (desc-attr d)) (dpl (attr-dpl attr)) (typ (attr-type attr)))
              (declare (type u64 d) (type u32 attr dpl typ))
              (if (and (or (attr-s-p attr) (= typ 1) (= typ 2) (= typ 3) (= typ 9) (= typ 11))
                       (or (and (attr-s-p attr) (attr-code-p attr) (logbitp 2 typ))
                           (and (>= dpl cpl) (>= dpl (logand sel 3)))))
                  (desc-limit d)
                  #x100000000))))))

(defun i386-lar (cpu sel)
  "LAR: the second doubleword of SEL's descriptor when CPL and RPL may see it (a code or data segment, or the
   system types 1, 2, 3, 4, 5, 9, Bh and Ch), else 2^32 ([SDM] Vol. 2A, LAR: a conforming code segment has
   no privilege check)"
  (declare (type i386 cpu) (type u32 sel))
  (if (= (logand sel #xFFFC) 0)
      #x100000000
      (let* ((ldt (logbitp 2 sel)) (off (logand sel #xFFF8)) (limit (if ldt (i386-ldtl cpu) (i386-gdtl cpu)))
             (cpl (i386-cpl cpu)))
        (declare (type u32 off limit cpl))
        (if (> (+ off 7) limit)
            #x100000000
            (let* ((d (i386-desc-read cpu (wrap 64 (+ (if ldt (i386-ldtb cpu) (i386-gdtb cpu)) off))))
                   (attr (desc-attr d)) (dpl (attr-dpl attr)) (typ (attr-type attr)))
              (declare (type u64 d) (type u32 attr dpl typ))
              (if (and (or (attr-s-p attr) (and (>= typ 1) (<= typ 5)) (= typ 9) (= typ 11) (= typ 12))
                       (or (and (attr-s-p attr) (attr-code-p attr) (logbitp 2 typ))
                           (and (>= dpl cpl) (>= dpl (logand sel 3)))))
                  (ldb (byte 32 32) d)
                  #x100000000))))))

(defun i386-ver-seg (cpu sel writep)
  "VERR (WRITEP 0) or VERW (1): 1 when SEL names a readable (writable) segment accessible at CPL/RPL, else 0"
  (declare (type i386 cpu) (type u32 sel) (type u8 writep))
  (if (= (logand sel #xFFFC) 0)
      0
      (let* ((ldt (logbitp 2 sel)) (off (logand sel #xFFF8)) (limit (if ldt (i386-ldtl cpu) (i386-gdtl cpu)))
             (cpl (i386-cpl cpu)))
        (declare (type u32 off limit cpl))
        (if (> (+ off 7) limit)
            0
            (let* ((d (i386-desc-read cpu (wrap 64 (+ (if ldt (i386-ldtb cpu) (i386-gdtb cpu)) off))))
                   (attr (desc-attr d)) (dpl (attr-dpl attr)) (typ (attr-type attr)))
              (declare (type u64 d) (type u32 attr dpl typ))
              (if (and (attr-s-p attr)
                       (if (= writep 0)
                           (and (or (not (attr-code-p attr)) (logbitp 1 typ))
                                (or (and (attr-code-p attr) (logbitp 2 typ))
                                    (and (>= dpl cpl) (>= dpl (logand sel 3)))))
                           (and (not (attr-code-p attr)) (logbitp 1 typ)
                                (>= dpl cpl) (>= dpl (logand sel 3)))))
                  1 0))))))

(defx86 arpl.r/m16.r16 "63 /r"
  ((dest :rm gpr 16 :rw :mem 16) (src :reg gpr 16 :r))
  (:asm "ARPL r/m16, r16") (:page "ARPL") (:opsize 16)
  (when (or (not (pe-p cpu)) (vm-p cpu)) (i386-raise cpu +v-ud+ 0))
  (sys-stop)
  (if (< (bit-field dest 0 2) (bit-field src 0 2))
      (setq zf 1 dest (dpb (bit-field src 0 2) (byte 2 0) dest))
      (setq zf 0)))

(defx86 lsl.r32.r32/m16 "0F 03 /r"
  ((dest :reg gpr 32 :rw) (src :rm gpr 32 :r :mem 16))
  (:asm "LSL r32, r32/m16") (:page "LSL") (:opsize 32)
  (when (or (not (pe-p cpu)) (vm-p cpu)) (i386-raise cpu +v-ud+ 0))
  (sys-stop)
  (let ((l (i386-lsl cpu (wrap 16 src))))
    (if (logbitp 32 l)
        (setq zf 0)
        (setq dest (wrap 32 l) zf 1))))

;; LSL's and LAR's 16-bit forms: the low 16 bits of the limit, the access rights masked FF00h; their 32-bit
;; forms mask the rights 00F0FF00h, the bits 19:16 that the SDM leaves undefined given 0 ([SDM] Vol. 2A, LAR)
(defx86 lsl.r16.r/m16 "0F 03 /r"
  ((dest :reg gpr 16 :rw) (src :rm gpr 16 :r :mem 16))
  (:asm "LSL r16, r16/m16") (:page "LSL") (:opsize 16)
  (when (or (not (pe-p cpu)) (vm-p cpu)) (i386-raise cpu +v-ud+ 0))
  (sys-stop)
  (let ((l (i386-lsl cpu (wrap 16 src))))
    (if (logbitp 32 l)
        (setq zf 0)
        (setq dest (wrap 16 l) zf 1))))

(defx86 lar.r16.r/m16 "0F 02 /r"
  ((dest :reg gpr 16 :rw) (src :rm gpr 16 :r :mem 16))
  (:asm "LAR r16, r16/m16") (:page "LAR") (:opsize 16)
  (when (or (not (pe-p cpu)) (vm-p cpu)) (i386-raise cpu +v-ud+ 0))
  (sys-stop)
  (let ((r (i386-lar cpu (wrap 16 src))))
    (if (logbitp 32 r)
        (setq zf 0)
        (setq dest (logand r #xFF00) zf 1))))

(defx86 lar.r32.r32/m16 "0F 02 /r"
  ((dest :reg gpr 32 :rw) (src :rm gpr 32 :r :mem 16))
  (:asm "LAR r32, r32/m16") (:page "LAR") (:opsize 32)
  (when (or (not (pe-p cpu)) (vm-p cpu)) (i386-raise cpu +v-ud+ 0))
  (sys-stop)
  (let ((r (i386-lar cpu (wrap 16 src))))
    (if (logbitp 32 r)
        (setq zf 0)
        (setq dest (logand r #x00F0FF00) zf 1))))

(defx86 m~4 "0F 00 /4"
  ((src :rm gpr 16 :r :mem 16))
  (:asm "VERR r/m16") (:page "VERR/VERW") (:opsize 32)
  (when (or (not (pe-p cpu)) (vm-p cpu)) (i386-raise cpu +v-ud+ 0))
  (sys-stop)
  (setq zf (i386-ver-seg cpu (wrap 16 src) 0)))

(defx86 m~5 "0F 00 /5"
  ((src :rm gpr 16 :r :mem 16))
  (:asm "VERW r/m16") (:page "VERR/VERW") (:opsize 32)
  (when (or (not (pe-p cpu)) (vm-p cpu)) (i386-raise cpu +v-ud+ 0))
  (sys-stop)
  (setq zf (i386-ver-seg cpu (wrap 16 src) 1)))

(defx86 rdpmc "0F 33" ()
  (:asm "RDPMC") (:page "RDPMC") (:opsize 32)
  (when (and (pe-p cpu) (/= (i386-cpl cpu) 0) (not (logbitp 8 (i386-cr4 cpu))))
    (i386-raise cpu +v-gp+ 0))
  (sys-stop)
  (let ((v (x86-pmc cpu ecx)))
    (psetq eax (wrap 32 v)
           edx (wrap 32 (ash v -32)))))

(defx86 sysenter "0F 34" ()
  (:asm "SYSENTER") (:page "SYSENTER") (:opsize 32)
  (let ((sel (logand (i386-sysenter-cs cpu) #xFFFC)))
    (when (or (not (pe-p cpu)) (= sel 0)) (i386-raise cpu +v-gp+ 0))
    (sys-stop)
    (setf (i386-eflags cpu) (logand (i386-eflags cpu) (wrap 32 (lognot (logior +fl-vm+ +fl-if+)))))
    (i386-seg-set cpu +cs+ sel 0 #xFFFFFFFF #xC09B)
    (i386-seg-set cpu +ss+ (wrap 16 (+ sel 8)) 0 #xFFFFFFFF #xC093)
    (psetq esp (i386-sysenter-esp cpu)
           eip (i386-sysenter-eip cpu))))

(defx86 sysexit "0F 35" ()
  (:asm "SYSEXIT") (:page "SYSEXIT") (:opsize 32)
  (let ((sel (logand (i386-sysenter-cs cpu) #xFFFC)))
    (when (or (not (pe-p cpu)) (/= (i386-cpl cpu) 0) (= sel 0)) (i386-raise cpu +v-gp+ 0))
    (sys-stop)
    (i386-seg-set cpu +cs+ (logior (wrap 16 (+ sel 16)) 3) 0 #xFFFFFFFF #xC0FB)
    (i386-seg-set cpu +ss+ (logior (wrap 16 (+ sel 24)) 3) 0 #xFFFFFFFF #xC0F3)
    (psetq esp ecx
           eip edx)))

(defx86 monitor "0F 01 C8" ()
  (:asm "MONITOR") (:page "MONITOR") (:opsize 32)
  (i386-priv-p cpu) (sys-stop))

(defx86 mwait "0F 01 C9" ()
  (:asm "MWAIT") (:page "MWAIT") (:opsize 32)
  (i386-priv-p cpu) (sys-stop))

(defx86 wbnoinvd "F3 0F 09" ()
  (:asm "WBNOINVD") (:page "WBNOINVD") (:opsize 32) (:cpuid :wbnoinvd)
  (i386-priv-p cpu) (sys-stop))

(defx86 wrmsrns "NP 0F 01 C6" ()
  (:asm "WRMSRNS") (:page "WRMSRNS") (:opsize 32) (:cpuid :wrmsrns)
  (when (i386-priv-p cpu)
    (i386-wrmsr cpu ecx (logior (wrap 32 eax) (ash (wrap 32 edx) 32))))
  (sys-stop))

(defx86 invpcid.r32.m128 "66 0F 38 82 /r"
  ((dest :reg gpr 32 :r) (src :rm mem 128 :r :mem 128))
  (:asm "INVPCID r32, m128") (:page "INVPCID") (:opsize 32) (:cpuid :invpcid)
  (when (i386-priv-p cpu)
    (if (> dest 3)
        (i386-raise cpu +v-gp+ 0)
        (i386-tlb-flush cpu)))
  (sys-stop))
