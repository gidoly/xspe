;;;; sem.lisp - Motorola MC6809 instruction, addressing mode and interrupt tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m6809)

(defparameter *fails* 0)
(defvar *cpu* (make-m6809))

(defun chk (name got want)
  (when (/= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~4,'0X want ~4,'0X~%" name got want)))

(defun load-bytes (addr bytes)
  (let ((a addr))
    (dolist (b bytes)
      (mem-write 8 a b)
      (setq a (logand (+ a 1) #xFFFF)))))

(defun set-vec (vec addr)
  (mem-write 8 vec (ash addr -8))
  (mem-write 8 (+ vec 1) (logand addr #xFF)))

(defun clear-ram ()
  (dotimes (i #x2000) (mem-write 8 i 0)))

(defun run-tests ()
  (clear-ram)
  ;; 1. ALU, MUL, DAA, SEX, ABX, TFR/EXG, 16-bit ADDD/SUBD/CMPD/CMPY/CMPU/CMPS
  (set-vec +vec-reset+ #x0400)
  (load-bytes #x0400
    (m6809-assemble
      '((lds :imm16 #x0300)
        (ldu :imm16 #x0280)
        (lda :imm8 #x15)
        (adda :imm8 #x27)        ; 15h + 27h = 3Ch, H=0, DAA -> 42h
        (daa :inh)
        (sta :ext #x0100)        ; [0100] = 42h
        (lda :imm8 #x12)
        (ldb :imm8 #x10)
        (mul :inh)               ; D = 18 * 16 = 288 = 0120h, C=0
        (std :ext #x0102)        ; [0102..0103] = 0120h
        (addd :imm16 #x00E0)     ; D = 0200h
        (subd :imm16 #x0001)     ; D = 01FFh
        (std :ext #x0104)        ; [0104..0105] = 01FFh
        (ldb :imm8 #x80)
        (sex :inh)               ; A = FFh, B = 80h -> D = FF80h
        (std :ext #x0106)
        (ldx :imm16 #x0100)
        (ldb :imm8 #x20)
        (abx :inh)               ; X = 0120h
        (ldy :imm16 #x1234)
        (exg :imm8 #x12)         ; EXG X,Y -> X=1234h, Y=0120h
        (stx :ext #x0108)
        (sty :ext #x010A)
        (tfr :imm8 #x20)         ; TFR Y,D -> D=0120h
        (std :ext #x010C)
        (cmpd :imm16 #x0120)
        (lbeq :rel16 ok1)
        (lda :imm8 #xFF)
        (sta :ext #x010E)
        ok1
        (lda :imm8 #x77)
        (sta :ext #x010E))
      #x0400))
  (m6809-reset *cpu*)
  (m6809-run *cpu* 30)
  (chk "daa"  (mem-read 8 #x0100) #x42)
  (chk "mul"  (m6809-rd16 #x0102) #x0120)
  (chk "addsubd" (m6809-rd16 #x0104) #x01FF)
  (chk "sex"  (m6809-rd16 #x0106) #xFF80)
  (chk "exg-x" (m6809-rd16 #x0108) #x1234)
  (chk "exg-y" (m6809-rd16 #x010A) #x0120)
  (chk "tfr-d" (m6809-rd16 #x010C) #x0120)
  (chk "lbeq"  (mem-read 8 #x010E) #x77)

  ;; 2. Indexed addressing (5-bit, ,X+, ,--Y, B,X, [n16] extended indirect, LEAX, Direct Page)
  (clear-ram)
  (mem-write 8 #x0500 #xAA)
  (mem-write 8 #x0501 #xBB)
  (mem-write 8 #x0504 #xCC)
  (mem-write 8 #x0600 #x05)
  (mem-write 8 #x0601 #x04) ; pointer at 0600h -> 0504h
  (set-vec +vec-reset+ #x0400)
  (load-bytes #x0400
    (m6809-assemble
      '((lda :imm8 #x07)
        (tfr :imm8 #x8B)         ; TFR A,DP -> DP = 07h
        (ldx :imm16 #x0500)
        (lda :idx #x80)          ; LDA ,X+ -> A=AA, X=0501
        (sta :dir #x10)          ; [0710] = AA
        (ldb :idx #x84)          ; LDB ,X  -> B=BB
        (stb :dir #x11)          ; [0711] = BB
        (leax :idx #x03)         ; LEAX 3,X -> X=0504
        (lda :idx #x84)          ; LDA ,X  -> A=CC
        (sta :dir #x12)          ; [0712] = CC
        (ldb :idx #x9F #x06 #x00) ; LDB [$0600] -> B=[0504]=CC
        (stb :dir #x13)          ; [0713] = CC
        ;; PSHS / PULS & BSR / RTS
        (lds :imm16 #x0300)
        (ldd :imm16 #x4567)
        (pshs :imm8 #x06)        ; push A,B
        (ldd :imm16 #x0000)
        (puls :imm8 #x06)        ; pull A,B -> D=4567
        (std :dir #x14)
        (bsr :rel8 sub1)
        (sta :dir #x16)
        (bra :rel8 done2)
        sub1
        (lda :imm8 #x99)
        (rts :inh)
        done2
        (nop :inh))
      #x0400))
  (m6809-reset *cpu*)
  (m6809-run *cpu* 22)
  (chk "idx-postinc" (mem-read 8 #x0710) #xAA)
  (chk "idx-zero"    (mem-read 8 #x0711) #xBB)
  (chk "leax-5bit"   (mem-read 8 #x0712) #xCC)
  (chk "idx-extind"  (mem-read 8 #x0713) #xCC)
  (chk "pshs-puls"   (m6809-rd16 #x0714) #x4567)
  (chk "bsr-rts"     (mem-read 8 #x0716) #x99)

  ;; 3. Interrupts: IRQ (full state), FIRQ (CC+PC only), NMI (armed after LDS), SWI/SWI2/SWI3, CWAI
  (clear-ram)
  (set-vec +vec-reset+ #x0400)
  (set-vec +vec-irq+   #x0500)
  (set-vec +vec-firq+  #x0520)
  (set-vec +vec-nmi+   #x0540)
  (set-vec +vec-swi+   #x0560)
  (set-vec +vec-swi2+  #x0570)
  (set-vec +vec-swi3+  #x0580)
  ;; Main at 0400h
  (load-bytes #x0400
    (m6809-assemble
      '((lds :imm16 #x0300)
        (andcc :imm8 #xAF)       ; unmask IRQ and FIRQ
        (swi :inh)
        (swi2 :inh)
        (swi3 :inh)
        (andcc :imm8 #xAF)       ; unmask again after SWI
        (nop :inh)
        (nop :inh)
        (cwai :imm8 #xAF)        ; wait for IRQ with entire state stacked
        (nop :inh))
      #x0400))
  ;; IRQ handler at 0500h: INC $0180; RTI
  (load-bytes #x0500 (m6809-assemble '((inc :ext #x0180) (rti :inh)) #x0500))
  ;; FIRQ handler at 0520h: INC $0181; RTI
  (load-bytes #x0520 (m6809-assemble '((inc :ext #x0181) (rti :inh)) #x0520))
  ;; NMI handler at 0540h: INC $0182; RTI
  (load-bytes #x0540 (m6809-assemble '((inc :ext #x0182) (rti :inh)) #x0540))
  ;; SWI/SWI2/SWI3 handlers
  (load-bytes #x0560 (m6809-assemble '((inc :ext #x0183) (rti :inh)) #x0560))
  (load-bytes #x0570 (m6809-assemble '((inc :ext #x0184) (rti :inh)) #x0570))
  (load-bytes #x0580 (m6809-assemble '((inc :ext #x0185) (rti :inh)) #x0580))

  (m6809-reset *cpu*)
  ;; Execute LDS, ANDCC, SWI+handler(2), SWI2+handler(2), SWI3+handler(2), ANDCC = 12 steps
  (m6809-run *cpu* 12)
  (chk "swi1" (mem-read 8 #x0183) 1)
  (chk "swi2" (mem-read 8 #x0184) 1)
  (chk "swi3" (mem-read 8 #x0185) 1)
  ;; Assert FIRQ (higher priority than IRQ)
  (setf (m6809-firq *cpu*) 1)
  (m6809-step *cpu*) ; takes FIRQ
  (setf (m6809-firq *cpu*) 0)
  (m6809-run *cpu* 2) ; INC + RTI
  (chk "firq" (mem-read 8 #x0181) 1)
  ;; Assert NMI (edge-triggered, armed by LDS)
  (setf (m6809-nmi *cpu*) 1)
  (m6809-step *cpu*) ; takes NMI
  (m6809-run *cpu* 2) ; INC + RTI
  (setf (m6809-nmi *cpu*) 0)
  (chk "nmi" (mem-read 8 #x0182) 1)
  ;; Run two NOPs + CWAI
  (m6809-run *cpu* 3)
  (chk "cwai-wait" (m6809-cwai *cpu*) 1)
  ;; Assert IRQ to wake CWAI
  (setf (m6809-irq *cpu*) 1)
  (m6809-step *cpu*) ; wakes CWAI into IRQ handler
  (setf (m6809-irq *cpu*) 0)
  (m6809-run *cpu* 2) ; INC + RTI
  (chk "irq-cwai" (mem-read 8 #x0180) 1)
  (chk "cwai-done" (m6809-cwai *cpu*) 0)
  (chk "no-exc" (m6809-exc *cpu*) 0)

  ;; 4. core:definsn decoder sanity (NOP=#x12, LDA#=#x86, illegal STA#=#x87, illegal #x01)
  (chk "dec-nop"  (if (>= (m6809-decode #x12) 0) 1 0) 1)
  (chk "dec-lda"  (if (>= (m6809-decode #x86) 0) 1 0) 1)
  (chk "dec-diff" (if (/= (m6809-decode #x12) (m6809-decode #x86)) 1 0) 1)
  (chk "dec-ill1" (if (= (m6809-decode #x87) -1) 1 0) 1)
  (chk "dec-ill2" (if (= (m6809-decode #x01) -1) 1 0) 1)

  (format t "m6809_sem: ~D failures~%" *fails*))

(run-tests)
