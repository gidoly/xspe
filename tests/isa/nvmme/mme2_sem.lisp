;; The Turing macro unit (src/isa/nvmme) on our own macros. The cases before "kit:" print each macro's words, its
;; parameters and what it does that Mesa's simulator also shows (the sends, the barriers, the data RAM's words that
;; are not 0): mme2_sim (XSPE_REGEN, with a Mesa checkout) runs the same words through Mesa's mme_tu104_sim_core
;; ([MESAMME], simref.c) and must print the same lines. The cases use the inputs of Mesa's hardware tests
;; (tests/mme_tu104_sim_hw_test.cpp) where one fits. After "kit:", each result is checked against a value worked
;; out by hand from the rules of src/isa/nvmme/mme2-insn.lisp, and the rules that Mesa's simulator does not give (the
;; HYPOTHESIS list of insn.lisp) are run.

(in-package :isa.nvmme)

;;; the unit's outside, as the test stands in for it: the code in an array, the parameters a list, the 3D engine's
;;; register M reads #x10000 + M, the data RAM an array; the sends and the barriers are printed and kept
(defvar *code* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *params* nil)
(defvar *sent* nil)
(defvar *dram* (make-array +mme2-dram-words+ :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *print* t)
(defun mme2-fetch (w) (aref *code* (logand w 255)))
(defun mme2-param () (if *params* (pop *params*) (progn (setq *mme2-past-params* (+ *mme2-past-params* 1)) 0)))
(defun mme2-send (m v)
  (when *print* (format t "send ~4,'0X ~8,'0X~%" m v))
  (setq *sent* (append *sent* (list (list m v)))))
(defun mme2-state (m) (+ #x10000 m))
(defun mme2-dread (i) (aref *dram* i))
(defun mme2-dwrite (i v) (setf (aref *dram* i) v))
(defun mme2-barrier ()
  (when *print* (format t "barrier~%"))
  (setq *sent* (append *sent* (list :barrier))))

;;; the assembler: asm.lisp
(defvar *cpu* (make-mme2))
(defvar *results* nil)
(defun run (name params insns)
  "the macro INSNS from word 0 over PARAMS: printed (before kit:), its sends kept under NAME"
  (dotimes (i 256) (setf (aref *code* i) 0))
  (dotimes (i +mme2-dram-words+) (setf (aref *dram* i) 0))
  (loop for x in insns for k from 0
        do (dotimes (j 3)
             (setf (aref *code* (+ (* 3 k) (word-of j))) (ldb (byte 32 (* 32 j)) x))))
  (when *print*
    (format t "case ~A~%code~{ ~8,'0X~}~%params~{ ~8,'0X~}~%" name
            (loop for i below (* 3 (length insns)) collect (aref *code* i)) params))
  (setq *params* params *sent* nil)
  (mme2-start *cpu* 0)
  (mme2-run *cpu*)
  (dotimes (i +mme2-dram-words+)
    (when (and *print* (/= (aref *dram* i) 0)) (format t "dram ~4,'0X ~8,'0X~%" i (aref *dram* i))))
  (push (cons name *sent*) *results*)
  *sent*)
(defun sent (name) (cdr (assoc name *results* :test #'string=)))
(defun check (what got want)
  (format t "~A ~A: ~S~@[ (want ~S)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))
(defun r (n) (aref (mme2-r *cpu*) n))

;;; ---- the cases that mme2_sim compares with Mesa's simulator (only what both show, no HYPOTHESIS) -------------------

;; Mesa's multi_param: two parameters in one instruction, both ALUs and both outputs
(run "multi-param" '(2581 3048)
     (list (ins :d0 'r0 :a0 'load1 :d1 'r1 :a1 'load0 :i0 #x1D0C :m0 'imm0 :e0 'load0 :i1 #x1D23 :m1 'imm1 :e1 'load1)
           (snd2 #xD00 'r0 #xD01 'r1 1) (nop)))
;; the predicate on the ALUs: TFUU on a register that is 0, then on one that is not
(run "pred-alu" '(0 5)
     (list (mov2 'r0 'load0 0 'r1 'load1 0) (mov2 'r2 'imm 9 'r3 'imm 9)
           (ins :pmode 'tfuu :pred 'r0 :d0 'r2 :a0 'imm :i0 1 :d1 'r3 :a1 'imm :i1 2)
           (ins :pmode 'tfuu :pred 'r1 :d0 'r2 :a0 'imm :i0 3 :d1 'r3 :a1 'imm :i1 4)
           (snd2 #xD00 'r2 #xD01 'r3 1) (nop)))
;; the predicate on the outputs: UUTF on 0, then on 1
(run "pred-out" nil
     (list (mov2 'r0 'imm 0 'r1 'imm 1)
           (ins :pmode 'uutf :pred 'r0 :i0 #xD10 :m0 'imm0 :e0 'imm0 :i1 #xD11 :m1 'imm1 :e1 'imm1)
           (ins :pmode 'uutf :pred 'r1 :i0 #xD12 :m0 'imm0 :e0 'imm0 :i1 #xD13 :m1 'imm1 :e1 'imm1 :end 1) (nop)))
;; Mesa's pred_param: a predicate on LOAD0 takes its parameter, whether or not the parts run
(run "pred-param" '(7 0 2581 3048)
     (list (mov 'r0 'load0 0) (mov 'r1 'imm 240)
           (ins :pmode 'tttt :pred 'load0 :d0 'r1 :a0 'load0)
           (mov 'r2 'load0 0)
           (ins :pmode 'tttt :pred 'load0 :d0 'r1 :a0 'load0)
           (snd2 #xD00 'r0 #xD01 'r1 1) (snd #xD02 'r2)))
;; the immediate outputs (Mesa's out_imm0 to out_imm32), and an increment of 2 kept from one instruction to the next
(run "out-imm" nil
     (list (ins :i0 #x2D20 :i1 #x8765 :m0 'imm0 :e0 'imm1 :e1 'immhigh0)
           (ins :i0 #x1234 :i1 #xABCD :e0 'immhigh1 :e1 'imm32 :end 1) (nop)))
;; the immediate sources: IMM32, IMM signed, IMMPAIR both ways (Mesa's reg_imm32)
(run "src-imm" nil
     (list (ins :d0 'r0 :a0 'imm32 :d1 'r1 :a1 'imm :i0 #x8001 :i1 #xFFFE)
           (ins :d0 'r2 :a0 'immpair :d1 'r3 :a1 'immpair :i0 #x7FFF :i1 #x8000)
           (snd2 #xD00 'r0 #xD01 'r1) (snd2 #xD02 'r2 #xD03 'r3 1) (nop)))
;; the carry: ADD then ADDC, SUB then SUBB, in one instruction each
(run "carry" '(#xFFFFFFFF 1 5 7)
     (list (mov2 'r0 'load0 0 'r1 'load1 0) (mov2 'r2 'load0 0 'r3 'load1 0)
           (ins :op0 'add :d0 'r4 :a0 'r0 :b0 'r1 :op1 'addc :d1 'r5 :a1 'r2 :b1 'r3)
           (ins :op0 'sub :d0 'r6 :a0 'r2 :b0 'r3 :op1 'subb :d1 'r7 :a1 'r3 :b1 'r2)
           (ins :op0 'sub :d0 'r8 :a0 'r3 :b0 'r2 :op1 'subb :d1 'r9 :a1 'r0 :b1 'r1)
           (snd2 #xD00 'r4 #xD01 'r5) (snd2 #xD02 'r6 #xD03 'r7) (snd2 #xD04 'r8 #xD05 'r9 1) (nop)))
;; the products and their high words (Mesa's mul_mulh, mulu_mulh)
(run "mul" '(#x80000000 3 #xFFFFFFFF #xFFFFFFFF)
     (list (mov2 'r0 'load0 0 'r1 'load1 0) (mov2 'r2 'load0 0 'r3 'load1 0)
           (ins :op0 'mul :d0 'r4 :a0 'r0 :b0 'r1 :op1 'mulh :d1 'r5)
           (ins :op0 'mulu :d0 'r6 :a0 'r2 :b0 'r3 :op1 'mulh :d1 'r7)
           (ins :op0 'mul :d0 'r8 :a0 'r2 :b0 'r3 :op1 'mulh :d1 'r9)
           (snd2 #xD00 'r4 #xD01 'r5) (snd2 #xD02 'r6 #xD03 'r7) (snd2 #xD04 'r8 #xD05 'r9 1) (nop)))
;; the bit operations on the values of Mesa's clz, SHIFT_TEST (51: a shift by 19) and BITOP_TEST
(run "bits" '(#x00406FE0 #x0C406FE0 5 51 #x00FFF0C0)
     (list (mov2 'r0 'load0 0 'r1 'load1 0) (mov2 'r2 'load0 0 'r3 'load1 0) (mov 'r10 'load0 0)
           (ins :op0 'clz :d0 'r4 :a0 'r0 :op1 'sll :d1 'r5 :a1 'r1 :b1 'r2)
           (ins :op0 'srl :d0 'r6 :a0 'r1 :b0 'r3 :op1 'nand :d1 'r11 :a1 'r1 :b1 'r1)
           (ins :op0 'sra :d0 'r7 :a0 'r11 :b0 'r2 :op1 'and :d1 'r8 :a1 'r1 :b1 'r10)
           (ins :op0 'nand :d0 'r9 :a0 'r1 :b0 'r10 :op1 'or :d1 'r12 :a1 'r1 :b1 'r10)
           (ins :op0 'xor :d0 'r13 :a0 'r1 :b0 'r10)
           (snd2 #xD00 'r4 #xD01 'r5) (snd2 #xD02 'r6 #xD03 'r7) (snd2 #xD04 'r8 #xD05 'r9)
           (snd2 #xD06 'r12 #xD07 'r13 1) (nop)))
;; MERGE with Mesa's merge test's fields (destination bit, size, source bit): (12 12 20) (12 8 20) (8 12 20)
;; (12 16 8) (24 12 8), the immediate (dst << 10) | (size << 5) | src
(run "merge" '(#x0C406FE0 #x76543210)
     (list (mov2 'r0 'load0 0 'r1 'load1 0)
           (ins :op0 'merge :d0 'r2 :a0 'r0 :b0 'r1 :i0 #x3194 :op1 'merge :d1 'r3 :a1 'r0 :b1 'r1 :i1 #x3114)
           (ins :op0 'merge :d0 'r4 :a0 'r0 :b0 'r1 :i0 #x2194 :op1 'merge :d1 'r5 :a1 'r0 :b1 'r1 :i1 #x3208)
           (ins :op0 'merge :d0 'r6 :a0 'r0 :b0 'r1 :i0 #x6188)
           (snd2 #xD00 'r2 #xD01 'r3) (snd2 #xD02 'r4 #xD03 'r5) (snd #xD04 'r6 1) (nop)))
;; the comparisons: -2 and 3 signed and unsigned, equal and not
(run "compare" '(#xFFFFFFFE 3)
     (list (mov2 'r0 'load0 0 'r1 'load1 0)
           (ins :op0 'slt :d0 'r2 :a0 'r0 :b0 'r1 :op1 'sltu :d1 'r3 :a1 'r0 :b1 'r1)
           (ins :op0 'sle :d0 'r4 :a0 'r0 :b0 'r0 :op1 'sleu :d1 'r5 :a1 'r1 :b1 'r0)
           (ins :op0 'seq :d0 'r6 :a0 'r0 :b0 'r1 :op1 'seq :d1 'r7 :a1 'r0 :b1 'r0)
           (snd2 #xD00 'r2 #xD01 'r3) (snd2 #xD02 'r4 #xD03 'r5) (snd2 #xD04 'r6 #xD05 'r7 1) (nop)))
;; STATE: the register at the sources' sum, 14 bits of it (Mesa's 16-bit byte address)
(run "state" nil
     (list (mov 'r0 'imm #xD00)
           (ins :op0 'state :d0 'r1 :a0 'r0 :b0 'imm :i0 5)
           (ins :op1 'state :d1 'r2 :a1 'imm32 :i0 0 :i1 #x4D06)
           (snd2 #xD00 'r1 #xD01 'r2 1) (nop)))
;; the data RAM: DWRITE at 3 and at its last word, DREAD back (Mesa's dread_dwrite)
(run "dram" '(#x15 #xABCD)
     (list (ins :op0 'dwrite :a0 'imm :i0 3 :b0 'load0 :op1 'dwrite :a1 'imm :i1 #xBFF :b1 'load1)
           (ins :op0 'dread :d0 'r0 :a0 'imm :i0 3 :op1 'dread :d1 'r1 :a1 'imm :i1 #xBFF)
           (snd2 #xD00 'r0 #xD01 'r1 1) (nop)))
;; LOOP over two instructions, Mesa's loop test's counts 0, 1 and 5: the body runs max(1, count) times
(defun loop-macro ()
  (list (mov2 'r0 'load0 0 'r1 'zero 0) (mov 'r2 'zero 0)
        (ins :op0 'loop :a0 'r0 :i0 3)
        (nop)
        (ins :d0 'r1 :a0 'r1 :b0 'r0)
        (ins :d0 'r2 :a0 'r2 :b0 'imm :i0 1)
        (snd2 #xD00 'r0 #xD01 'r1) (snd #xD02 'r2 1) (nop)))
(run "loop-0" '(0) (loop-macro))
(run "loop-1" '(1) (loop-macro))
(run "loop-5" '(5) (loop-macro))
;; JAL forward by 6 over ten increments (Mesa's jal): five run
(run "jal" nil
     (append (list (mov 'r0 'zero 0) (ins :op0 'jal :i0 #x8006))
             (loop repeat 10 collect (ins :d0 'r0 :a0 'r0 :b0 'imm :i0 1))
             (list (snd #xD00 'r0 1) (nop))))
;; the branches: BEQ taken forward, BLT taken backward three times, BEQ with bit 15 clear not taken on a true
;; test, BLTU not taken on a false test
(run "branch" nil
     (list (mov2 'r0 'zero 0 'r1 'zero 0) (mov 'r2 'imm 4)
           (ins :op0 'beq :i0 #x8002)
           (ins :d0 'r0 :a0 'r0 :b0 'imm :i0 100)
           (ins :d0 'r1 :a0 'r1 :b0 'imm :i0 1)
           (ins :op0 'blt :a0 'r1 :b0 'r2 :i0 (logior #x8000 (logand -1 #x1FFF)))
           (ins :op0 'beq :i0 2)
           (ins :d0 'r0 :a0 'r0 :b0 'imm :i0 1)
           (ins :op0 'bltu :a0 'r2 :b0 'r1 :i0 #x8002)
           (ins :d0 'r0 :a0 'r0 :b0 'imm :i0 2)
           (snd2 #xD00 'r0 #xD01 'r1 1) (nop)))
;; a branch to the offset -0x1000 ends the macro after its own outputs (Mesa's bxx_exit)
(run "exit" nil
     (list (mov 'r0 'imm 1) (snd #xD00 'r0)
           (ins :op0 'beq :i0 #x9000 :i1 #xD05 :m1 'imm1 :e1 'imm1)
           (snd #xD01 'r0) (nop)))
;; end-next on a JAL: the instruction it jumps to is the last
(run "end-jal" nil
     (list (ins :op0 'jal :i0 #x8003 :end 1)
           (ins :i0 #xD06 :m0 'imm0 :e0 'imm0)
           (ins :i0 #xD06 :m0 'imm0 :e0 'imm0)
           (ins :i0 #xD07 :m0 'imm0 :e0 'imm0)
           (ins :i0 #xD08 :m0 'imm0 :e0 'imm0)))
;; EXTENDED 0x1000 1, the barrier of MME_DMA_READ_FIFOED
(run "barrier" nil
     (list (mov2 'r0 'imm #x1000 'r1 'imm 1) (ins :op0 'extended :a0 'r0 :b0 'r1 :end 1) (nop)))
;; the method moves past 0xFFF: 14 bits, as Mesa's 16-bit byte address
(run "method" nil
     (list (ins :i0 #x1FFF :i1 #x11 :m0 'imm0 :e0 'imm1 :e1 'imm1 :end 1) (nop)))
(format t "kit:~%")

;;; ---- each case's result, worked out by hand --------------------------------------------------------------------

(defun sends (&rest pairs) (loop for (m v) on pairs by #'cddr collect (list m v)))
(check "multi-param" (sent "multi-param") (sends #xD0C 2581 #xD23 3048 #xD00 3048 #xD01 2581))
;; T runs a part on 0, F on not 0 (Mesa's load_pred). TFUU on 0: ALU 0 (T) only, r2 = 1; on 5: ALU 1 (F) only, r3 = 4
(check "pred-alu" (sent "pred-alu") (sends #xD00 1 #xD01 4))
;; UUTF on 0: output 0 (T) only; on 1: output 1 (F) only
(check "pred-out" (sent "pred-out") (sends #xD10 #xD10 #xD13 #xD13))
;; the parameter 0 lets TTTT move it into r1; 2581 goes to r2; 3048 is not 0, so r1 keeps 0
(check "pred-param" (sent "pred-param") (sends #xD00 7 #xD01 0 #xD02 2581))
;; 0x2D20: method 0xD20, increment 2; IMMHIGH0 0x2, IMMHIGH1 0xA, IMM32 0x1234ABCD
(check "out-imm" (sent "out-imm") (sends #xD20 #x8765 #xD22 2 #xD24 #xA #xD26 #x1234ABCD))
(check "src-imm" (sent "src-imm") (sends #xD00 #x8001FFFE #xD01 #xFFFFFFFE #xD02 #xFFFF8000 #xD03 #x7FFF))
;; 0xFFFFFFFF + 1 = 0, carry 1; 5 + 7 + 1 = 13; 5 - 7 borrows (carry 1); 7 - 5 - 1 = 1; 7 - 5 = 2, carry 0;
;; 0xFFFFFFFF - 1 - 0
(check "carry" (sent "carry") (sends #xD00 0 #xD01 13 #xD02 #xFFFFFFFE #xD03 1 #xD04 2 #xD05 #xFFFFFFFE))
;; -2^31 * 3 = 0xFFFFFFFE_80000000; 0xFFFFFFFF^2 = 0xFFFFFFFE_00000001 unsigned; -1 * -1 = 1
(check "mul" (sent "mul") (sends #xD00 #x80000000 #xD01 #xFFFFFFFE #xD02 1 #xD03 #xFFFFFFFE #xD04 1 #xD05 0))
;; clz 0x00406FE0 = 9; 0x0C406FE0 << 5, >> 19 (51 & 31), ~0x0C406FE0 >> 5 arithmetic; and, nand, or, xor with
;; 0x00FFF0C0
(check "bits" (sent "bits") (sends #xD00 9 #xD01 #x880DFC00 #xD02 #x188 #xD03 #xFF9DFC80 #xD04 #x004060C0
                                   #xD05 #xFFBF9F3F #xD06 #x0CFFFFE0 #xD07 #x0CBF9F20))
(check "merge" (sent "merge") (sends #xD00 #x0C765FE0 #xD01 #x0C465FE0 #xD02 #x0C4765E0 #xD03 #x05432FE0
                                     #xD04 #x32406FE0))
(check "compare" (sent "compare") (sends #xD00 #xFFFFFFFF #xD01 0 #xD02 #xFFFFFFFF #xD03 #xFFFFFFFF #xD04 0
                                         #xD05 #xFFFFFFFF))
;; 0xD00 + 5; 0x4D06 in 14 bits is 0xD06
(check "state" (sent "state") (sends #xD00 #x10D05 #xD01 #x10D06))
(check "dram" (sent "dram") (sends #xD00 #x15 #xD01 #xABCD))
(check "loop" (list (sent "loop-0") (sent "loop-1") (sent "loop-5"))
       (list (sends #xD00 0 #xD01 0 #xD02 1) (sends #xD00 1 #xD01 1 #xD02 1) (sends #xD00 5 #xD01 25 #xD02 1)))
(check "jal" (sent "jal") (sends #xD00 5))
;; 100 is skipped; r1 counts to 4; 1 and 2 are added
(check "branch" (sent "branch") (sends #xD00 3 #xD01 4))
(check "exit" (sent "exit") (sends #xD00 1 #xD05 #xD05))
(check "end-jal" (sent "end-jal") (sends #xD07 #xD07))
(check "barrier" (sent "barrier") '(:barrier))
(check "method" (sent "method") (sends #xFFF #x11 #x1000 #x11))

;;; ---- the encoding against Mesa's bit places, worked out by hand ------------------------------------------------

;; every word decodes, to the one instruction
(check "decode" (list (mme2-decode 0) (mme2-decode (1- (ash 1 96)))) '(0 0))
;; end-next is bit 0, in the third word in memory; imm0 is bits 30-45, across the first two of b[]; out1-emit is
;; bits 92-95, the first word's top (mme_tu104_encode: "out[i * 3 + 2] = b[0]")
(check "bit places"
       (list (ins :end 1 :d0 'r0 :a0 'r0 :b0 'r0 :d1 'r0 :a1 'r0 :b1 'r0 :pred 'r0)
             (ins :i0 #xFFFF :d0 'r0 :a0 'r0 :b0 'r0 :d1 'r0 :a1 'r0 :b1 'r0 :pred 'r0)
             (ins :e1 'imm32 :d0 'r0 :a0 'r0 :b0 'r0 :d1 'r0 :a1 'r0 :b1 'r0 :pred 'r0))
       (list 1 (ash #xFFFF 30) (ash 10 92)))
(check "word order" (list (mme2-word-order 0) (mme2-word-order 1) (mme2-word-order 2)) '(2 1 0))

;;; ---- the rules of insn.lisp's HYPOTHESIS list ---------------------------------------------------------------------

(setq *print* nil)
(mme2-counts-reset)
;; registers start at 0: r5 is sent before any write
(check "registers start at 0" (run "zero" nil (list (snd #xD00 'r5 1) (nop))) (sends #xD00 0))
;; register code 30 reads 0; a destination of 25 (IMM) writes nothing; an output's method source RESERVED (7)
;; leaves the method, so its data goes to the method before (0xD01): three counted
(check "codes with no meaning"
       (list (run "codes" nil
                  (list (mov2 'r0 'imm 7 'r1 'imm 9)
                        (logior (ins :d0 'r0) (ash 30 20))
                        (ins :d0 'imm :a0 'imm :i0 1)
                        (snd2 #xD00 'r0 #xD01 'r1)
                        (ins :i0 #xD02 :m0 'reserved :e0 'imm0 :end 1)
                        (nop)))
             *mme2-illegal*)
       (list (sends #xD00 0 #xD01 9 #xD01 #xD02) 3))
;; MERGE with a destination bit of 40 leaves the first source
(check "merge past bit 31"
       (run "merge40" '(#x0C406FE0 #x76543210)
            (list (mov2 'r0 'load0 0 'r1 'load1 0) (ins :op0 'merge :d0 'r2 :a0 'r0 :b0 'r1 :i0 #xA080)
                  (snd #xD00 'r2 1) (nop)))
       (sends #xD00 #x0C406FE0))
;; a data RAM index past 0xBFF reads 0 and writes nothing; EXTENDED that is not the barrier does nothing
(mme2-counts-reset)
(check "past the data RAM, EXTENDED"
       (list (run "past" '(#xC00 #x77)
                  (list (mov2 'r0 'load0 0 'r1 'load1 0)
                        (ins :op0 'dwrite :a0 'r0 :b0 'r1 :op1 'dread :d1 'r2 :a1 'r0)
                        (ins :op0 'extended :a0 'r1 :b0 'r1)
                        (snd #xD00 'r2 1) (nop)))
             *mme2-past-dram* *mme2-extended*)
       (list (sends #xD00 0) 2 1))
;; a LOOP inside a loop starts the new loop: the inner LOOP 2 runs its one instruction twice, then the outer
;; loop's end is never reached again
(check "a loop in a loop"
       (run "loop2" nil
            (list (mov2 'r0 'imm 3 'r1 'zero 0)
                  (ins :op0 'loop :a0 'r0 :i0 4)
                  (ins :op0 'loop :a0 'imm :i0 2 :op1 'add :d1 'r1 :a1 'r1 :b1 'imm :i1 #x10)
                  (ins :d0 'r1 :a0 'r1 :b0 'imm :i0 1)
                  (ins :d0 'r1 :a0 'r1 :b0 'imm :i0 #x100)
                  (snd #xD00 'r1 1) (nop)))
       (sends #xD00 #x112))
;; a parameter past the call's last reads 0 (the engine's rule; counted here)
(mme2-counts-reset)
(check "a parameter past the last"
       (list (run "past-param" '(4) (list (mov2 'r0 'load0 0 'r1 'load1 0) (snd2 #xD00 'r0 #xD01 'r1 1) (nop)))
             *mme2-past-params*)
       (list (sends #xD00 4 #xD01 0) 1))
;; end-next on a taken conditional branch does not stop the loop; on fall-through it ends after the next instruction
(check "branch end-next"
       (run "branch-end-next" '(3)
            (list (mov 'r0 'load0 0)
                  (ins :op0 'sub :d0 'r0 :a0 'r0 :b0 'imm :i0 1 :i1 #xD00 :m1 'imm1 :e1 'alu0)
                  (ins :op0 'beq :a0 'r0 :b0 'zero :i0 (logand -1 #x1FFF) :end 1)
                  (ins :i0 #xD01 :m0 'imm0 :e0 'imm0 :end 1)
                  (ins :i0 #xD02 :m0 'imm0 :e0 'imm0)))
       (sends #xD00 2 #xD00 1 #xD00 0 #xD01 #xD01))
;; ALU 0 and ALU 1 read their GPR operands in parallel (ALU 1 sees pre-instruction R5, not ALU 0's write to R5),
;; while ALU 0 still forwards CARRY to ALU 1 (ADDC)
(check "parallel ALU GPR read + carry"
       (run "alu-parallel" '(#x42 #xFFFFFFFF 1 #x500)
            (list (mov2 'r5 'imm #x100 'r8 'load0 0)
                  (mov2 'r0 'load0 0 'r1 'load1 0)
                  ;; ALU 0 writes R5 = #x500; ALU 1 uses R5 (#x100 before ALU 0 writes it) as DWRITE address
                  (ins :op0 'add :d0 'r5 :a0 'load0 :b0 'zero
                       :op1 'dwrite :a1 'r5 :b1 'r8)
                  ;; ALU 0 sets CARRY = 1 (0xFFFFFFFF + 1); ALU 1 reads CARRY via ADDC
                  (ins :op0 'add :d0 'r2 :a0 'r0 :b0 'r1
                       :op1 'addc :d1 'r3 :a1 'zero :b1 'zero)
                  (ins :op0 'dread :d0 'r4 :a0 'imm :i0 #x100)
                  (ins :op0 'dread :d0 'r6 :a0 'imm :i0 #x500)
                  (snd2 #xD00 'r4 #xD01 'r5)
                  (snd2 #xD02 'r3 #xD03 'r6 1)
                  (nop)))
       (sends #xD00 #x42 #xD01 #x500 #xD02 1 #xD03 0))
;; predicate with IMM and IMMPAIR reads slot 0 immediates (imm0 / imm1), HYPOTHESIS
(check "pred imm and immpair"
       (run "pred-imm" nil
            (list (mov2 'r0 'imm 10 'r1 'imm 20)
                  (ins :pmode 'tfuu :pred 'imm :d0 'r0 :a0 'imm :i0 1 :d1 'r1 :a1 'imm :i1 2)
                  (ins :pmode 'tfuu :pred 'immpair :d0 'r0 :a0 'imm :i0 3 :d1 'r1 :a1 'imm :i1 0)
                  (snd2 #xD00 'r0 #xD01 'r1 1) (nop)))
       (sends #xD00 3 #xD01 2))
;; 32-bit ALU edges: 32-bit MULU carry into ADDC, SUBB borrow wrap, CLZ(0)=32, shifts >= 32, MERGE at bit 31
(check "alu 32-bit edges"
       (run "alu-edge" '(#xFFFFFFFF #x80000000 32)
            (list (mov2 'r0 'load0 0 'r1 'load1 0) (mov 'r2 'load0 0)
                  (ins :op0 'mulu :d0 'r3 :a0 'r0 :b0 'r0 :i0 2
                       :op1 'addc :d1 'r4 :a1 'immpair :b1 'imm :i1 3)
                  (ins :op0 'sub :d0 'r5 :a0 'zero :b0 'imm :i0 1 :op1 'subb :d1 'r6 :a1 'zero :b1 'r0)
                  (ins :op0 'clz :d0 'r7 :a0 'zero :op1 'sra :d1 'r8 :a1 'r1 :b1 'imm :i1 31)
                  (ins :op0 'sll :d0 'r9 :a0 'imm :i0 7 :b0 'r2 :op1 'srl :d1 'r10 :a1 'imm :i1 9 :b1 'r2)
                  (ins :op0 'merge :d0 'r11 :a0 'zero :b0 'r0 :i0 (logior (ash 31 10) (ash 31 5)))
                  (snd2 #xD00 'r4 #xD01 'r6) (snd2 #xD02 'r7 #xD03 'r8)
                  (snd2 #xD04 'r9 #xD05 'r10) (snd #xD06 'r11 1) (nop)))
       (sends #xD00 3 #xD01 0 #xD02 32 #xD03 #xFFFFFFFF #xD04 7 #xD05 9 #xD06 #x80000000))
;; LOOP with imm=1 (zero body instructions) exits loop after 1 step without spinning
(check "loop imm 1"
       (run "loop-imm1" nil
            (list (mov 'r0 'imm 5)
                  (ins :op0 'loop :a0 'r0 :i0 1)
                  (snd #xD00 'r0 1) (nop)))
       (sends #xD00 5))
;; pause and resume between bundles
(check "pause and resume"
       (let ((saved (symbol-function 'mme2-send)))
         (unwind-protect
              (progn
                (setf (symbol-function 'mme2-send)
                      (lambda (m v)
                        (setq *sent* (append *sent* (list (list m v))))
                        (when (= m #xD10) (mme2-pause *cpu*))))
                (dotimes (i 256) (setf (aref *code* i) 0))
                (loop for x in (list (ins :d0 'r0 :a0 'imm :i0 7 :i1 #x2D10 :m0 'imm1 :e0 'alu0)
                                     (ins :d0 'r1 :a0 'r0 :b0 'imm :i0 5 :e0 'alu0 :end 1)
                                     (nop))
                      for k from 0
                      do (dotimes (j 3)
                           (setf (aref *code* (+ (* 3 k) (word-of j))) (ldb (byte 32 (* 32 j)) x))))
                (setq *params* nil *sent* nil)
                (mme2-start *cpu* 0)
                (mme2-run *cpu*)
                (let ((mid (list (mme2-running *cpu*) (mme2-paused *cpu*) (r 0) (r 1) (mme2-method *cpu*)
                                 (mme2-incr *cpu*) *mme2-steps*)))
                  (mme2-resume *cpu*)
                  (list mid (mme2-running *cpu*) (mme2-paused *cpu*) (r 1) *sent* *mme2-steps*)))
           (setf (symbol-function 'mme2-send) saved)))
       (list '(1 1 7 0 #xD12 2 1) 0 0 12 (sends #xD10 7 #xD12 12) 3))

;; Unified nvmme model helpers & entry points on model mme2
(check "nvmme model metadata (mme2)"
       (list (nvmme-model) (nvmme-model-case (:mme :mme) (:mme2 :mme2))
             (nvmme-model-has :dram) (nvmme-model-has :dual-alu) (nvmme-model-value :word-bits))
       '(mme2 :mme2 t t 96))
(let ((u (make-nvmme))
      (insns (list (snd #xD00 'load0 1) (nop))))
  (dotimes (i 256) (setf (aref *code* i) 0))
  (loop for x in insns for k from 0
        do (dotimes (j 3) (setf (aref *code* (+ (* 3 k) (word-of j))) (ldb (byte 32 (* 32 j)) x))))
  (setq *params* '(99) *sent* nil *print* nil)
  (nvmme-start u 0)
  (nvmme-run u)
  (check "nvmme unified entry (mme2)" (list (nvmme-decode 0) *sent*) '(0 ((#xD00 99)))))
