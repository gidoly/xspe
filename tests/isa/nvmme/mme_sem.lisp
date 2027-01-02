;; The macro unit's instructions (src/isa/nvmme) on edge values, each expected value worked out by hand from the
;; instruction table of src/isa/nvmme/mme-insn.lisp (Eden's Opcode fields and ScarletNX's mme.c, [SCARLETNX]). The
;; engines test (maxwell_engines) runs whole macros against ScarletNX's own interpreter.

(in-package :isa.nvmme)

;;; the unit's outside, as the test stands in for it: the code in an array, the parameters a list, the sends kept
(defvar *code* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *params* nil)
(defvar *sent* nil)
(defun mme-fetch (pc) (aref *code* (logand pc 63)))
(defun mme-param () (if *params* (pop *params*) 0))
(defun mme-send (m v) (setq *sent* (append *sent* (list (list m v)))))
(defun mme-read (m) (wrap 32 (+ m #x1000)))       ; register M reads M + 0x1000

(defun f18 (imm) (logand imm #x3FFFF))
(defun alu (rop d a b op x) (logior (ash rop 4) (ash x 7) (ash d 8) (ash a 11) (ash b 14) (ash op 17)))
(defun addi (rop d a imm x) (logior 1 (ash rop 4) (ash x 7) (ash d 8) (ash a 11) (ash (f18 imm) 14)))
(defun bf (op rop d a b sb sz db) (logior op (ash rop 4) (ash d 8) (ash a 11) (ash b 14) (ash sb 17) (ash sz 22) (ash db 27)))
(defun rd (d a imm) (logior 5 (ash d 8) (ash a 11) (ash (f18 imm) 14)))
(defun br (a nz annul imm x) (logior 7 (ash nz 4) (ash annul 5) (ash x 7) (ash a 11) (ash (f18 imm) 14)))

(defvar *cpu* (make-mme))
(defun run (first params &rest words)
  "WORDS from 0, r1 = FIRST, then PARAMS -> the sends, as (method value) lists"
  (dotimes (i 64) (setf (aref *code* i) 0))
  (loop for x in words for i from 0 do (setf (aref *code* i) x))
  (setq *params* params *sent* nil)
  (mme-start *cpu* 0 first)
  (mme-run *cpu*)
  *sent*)
(defun check (what got want)
  (format t "~A ~A: ~S~@[ (want ~S)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))
(defun r (n) (aref (mme-r *cpu*) n))

;; decode: each operation and ALU code that is an instruction; operation 6 is none. ALU 4 to 7 and 13 and up are
;; none in an mle build (mme_sem); an hle build (mme_sem_hle: hlebuild.lisp, the mme-alu-zero switch) has them
;; last, after the branch
(check "decode" (list (mme-decode (alu 0 0 0 0 0 0)) (mme-decode (alu 0 0 0 0 12 0)) (mme-decode (alu 0 0 0 0 4 0))
                      (mme-decode (alu 0 0 0 0 13 0)) (mme-decode (addi 0 0 0 0 0)) (mme-decode 6)
                      (mme-decode (br 0 0 0 0 0)) (mme-decode (logior (br 0 0 0 0 0) (ash 1 3)))
                      (mme-decode (alu 0 0 0 0 15 0)) (mme-decode (alu 0 0 0 0 31 0)))
       (if (build-has :mme-alu-zero) '(0 8 15 16 9 -1 14 14 17 18) '(0 8 -1 -1 9 -1 14 14 -1 -1)))

;; the method address: a send at 0xFFF with increment 2 goes on at 0x001 (12 bits); rop 7 sends the increment
(check "the method address wraps in 12 bits"
       (run 0 nil (addi 2 0 0 #x2FFF 0) (addi 4 0 0 7 0) (addi 4 0 0 8 1) (addi 7 0 0 #x3F005 0))
       '((#xFFF 7) (1 8) (5 #x3F)))

;; add immediate: the least and the greatest immediate; r0 is never written, and reads 0
(check "add immediate's range, r0"
       (progn (run 5 nil (addi 1 2 1 #x-20000 0) (addi 1 3 0 #x1FFFF 0) (addi 1 0 1 9 1) (alu 1 4 0 0 0 0))
              (list (r 2) (r 3) (r 0) (r 4)))
       (list (wrap 32 (- 5 #x20000)) #x1FFFF 0 0))

;; the carry: 0xFFFFFFFF + 1 carries; addc adds it; 0 - 1 borrows, subb takes one more; 5 - 5 does not borrow
(check "the carry chain"
       (progn (run #xFFFFFFFF '(1)
                   (alu 0 2 0 0 0 0)                    ; r2 = 1
                   (alu 1 3 1 2 0 0)                    ; r3 = 0, carry 1
                   (alu 1 4 0 0 1 0)                    ; r4 = 0 + 0 + 1 = 1, carry 0
                   (alu 1 5 0 2 2 0)                    ; r5 = 0 - 1 = 0xFFFFFFFF, carry 0 (a borrow)
                   (alu 1 6 0 0 3 0)                    ; r6 = 0 - 0 - 1 = 0xFFFFFFFF, carry 0
                   (alu 1 7 2 2 2 1)                    ; r7 = 1 - 1 = 0, carry 1; the exit
                   (addi 1 0 0 0 0))                    ; its delay slot: add immediate keeps the carry
              (list (r 3) (r 4) (r 5) (r 6) (r 7) (mme-flags *cpu*)))
       '(0 1 #xFFFFFFFF #xFFFFFFFF 0 1))

;; the bitfields: a size of 0 moves nothing; a size of 31 at bit 1 leaves bit 0; a field shifted past bit 31 is cut
(check "the bitfields' edges"
       (progn (run #x12345678 '(#xFFFFFFFF)
                   (alu 0 2 0 0 0 0)                    ; r2 = 0xFFFFFFFF
                   (bf 2 1 3 1 2 0 0 0)                 ; size 0: r3 = r1
                   (bf 2 1 4 1 2 0 31 1)                ; 31 ones at bit 1: r4 = 0xFFFFFFFE | (r1 & 1) = 0xFFFFFFFE
                   (bf 4 1 5 0 2 0 8 0)                 ; 8 bits at bit 0, shifted by r0 & 31 = 0: 0xFF
                   (addi 1 6 0 28 0)                    ; r6 = 28
                   (bf 4 1 7 6 2 0 8 0)                 ; 0xFF << 28 cut to 32 bits: 0xF0000000
                   (bf 3 1 5 6 1 0 4 31)                ; (r1 >> 28) & 0xF = 1, << 31: 0x80000000
                   (addi 1 0 0 0 1) (addi 1 0 0 0 0))
              (list (r 3) (r 4) (r 7) (r 5)))
       '(#x12345678 #xFFFFFFFE #xF0000000 #x80000000))

;; a register read at A + imm, in 32 bits
(check "a register read" (progn (run 3 nil (rd 2 1 -1) (addi 1 0 0 0 1) (addi 1 0 0 0 0)) (r 2)) #x1002)

;; a branch on a register that is not zero, not taken on r0; the parameters past the last read 0
(check "branch on not zero; the parameters past the last"
       (run 0 '(4)
            (addi 2 0 0 #x100 0)
            (br 0 1 0 5 0)                              ; r0 is zero: not taken
            (alu 3 2 1 0 0 0)                           ; r2 = 4, send r1 = 0
            (alu 3 3 2 0 0 0)                           ; r3 = 0 (past the last), send r2 = 4
            (alu 4 0 3 0 0 1)                           ; send r3
            (addi 1 0 0 0 0))
       '((#x100 0) (#x100 4) (#x100 0)))

;; a word that is no instruction is counted and skipped; the macro goes on
(setq *mme-illegal* 0)
(check "no instruction, then a send"
       (list (run 0 nil (logior 6 (ash 1 8)) (addi 2 0 0 #x200 0) (addi 4 0 0 1 1) (addi 1 0 0 0 0)) *mme-illegal*)
       '(((#x200 1)) 1))

;; an ALU code that does not exist: skipped and counted in an mle build; the result 0 with its result operation in
;; an hle build (ScarletNX's mme.c), counted apart
(setq *mme-illegal* 0)
(check "ALU codes 13 and 21"
       (list (run 0 nil (addi 1 2 0 7 0)                   ; r2 = 7
                  (addi 2 0 0 #x300 0)                      ; the method address 0x300
                  (alu 4 3 2 2 13 0)                        ; r3 = the result, sent
                  (alu 1 2 2 2 21 1)                        ; r2 = the result; the exit
                  (addi 1 0 0 0 0))
             (r 2) (r 3) *mme-illegal* *mme-alu-zero*)
       (if (build-has :mme-alu-zero) '(((#x300 0)) 0 0 0 2) '(nil 7 0 2 0)))

;; subb borrow overflow (bv = 0xFFFFFFFF, borrow = 1) and addc 34-bit overflow
(check "subb and addc 32-bit edge"
       (progn (run #xFFFFFFFF '(#xFFFFFFFF)
                   (alu 0 2 0 0 0 0)                        ; r2 = 0xFFFFFFFF
                   (alu 1 3 0 2 2 0)                        ; r3 = 0 - 0xFFFFFFFF = 1, carry 0 (borrow)
                   (alu 1 4 0 2 3 0)                        ; r4 = 0 - 0xFFFFFFFF - 1 = 0, carry 0 (borrow)
                   (alu 1 5 1 2 3 0)                        ; r5 = 0xFFFFFFFF - 0xFFFFFFFF - 1 = 0xFFFFFFFF, carry 0
                   (alu 1 6 1 2 0 0)                        ; r6 = 0xFFFFFFFF + 0xFFFFFFFF = 0xFFFFFFFE, carry 1
                   (alu 1 7 1 2 1 1)                        ; r7 = 0xFFFFFFFF + 0xFFFFFFFF + 1 = 0xFFFFFFFF, carry 1
                   (addi 1 0 0 0 0))
              (list (r 3) (r 4) (r 5) (r 6) (r 7) (mme-flags *cpu*)))
       '(1 0 #xFFFFFFFF #xFFFFFFFE #xFFFFFFFF 1))

;; exit + branch rules: taken branch ignores exit bit, exit's delay slot can itself take a branch with a slot
(check "exit and branch slot rules"
       (run 0 nil
            (addi 2 0 0 #x100 0)                            ; 0: maddr = 0x100
            (br 0 0 1 3 1)                                  ; 1: taken annulled branch to 4 with exit=1 (ignored!)
            (addi 4 0 0 99 0)                               ; 2: skipped
            (addi 4 0 0 88 0)                               ; 3: skipped
            (br 0 0 0 2 0)                                  ; 4: taken branch with delay slot -> 6
            (addi 4 0 0 10 1)                               ; 5: in delay slot with exit=1 (ignored!)
            (addi 4 0 0 20 1)                               ; 6: exit=1 -> runs 7 as exit delay slot
            (br 0 0 0 2 0)                                  ; 7: exit's delay slot is taken branch -> 9, runs 8 first!
            (addi 4 0 0 30 0)                               ; 8: branch's delay slot runs before exit stops!
            (addi 4 0 0 77 0))                              ; 9: not reached
       '((#x100 10) (#x100 20) (#x100 30)))

;; pause and resume between steps (between exit and its delay slot)
(check "pause and resume"
       (let ((saved (symbol-function 'mme-send)))
         (unwind-protect
              (progn
                (setf (symbol-function 'mme-send)
                      (lambda (m v)
                        (setq *sent* (append *sent* (list (list m v))))
                        (when (= m #x400) (mme-pause *cpu*))))
                (dotimes (i 64) (setf (aref *code* i) 0))
                (setf (aref *code* 0) (addi 2 0 0 #x1400 0)  ; method = 0x400, incr = 1
                      (aref *code* 1) (addi 4 2 0 11 1)     ; sends 0x400=11 -> pauses before delay slot!
                      (aref *code* 2) (addi 4 3 2 1 0))     ; exit's delay slot runs -> sends 0x401=12
                (setq *params* nil *sent* nil)
                (mme-start *cpu* 0 0)
                (mme-run *cpu*)
                (let ((mid (list (mme-running *cpu*) (mme-paused *cpu*) (r 2) (r 3) *mme-steps*)))
                  (mme-resume *cpu*)
                  (list mid (mme-running *cpu*) (mme-paused *cpu*) (r 3) *sent* *mme-steps*)))
           (setf (symbol-function 'mme-send) saved)))
       '((1 1 11 0 2) 0 0 12 ((#x400 11) (#x401 12)) 3))

;;; the decode cache (mme-exec.lisp): a call decodes each executed word once; a second call reuses the indices,
;;; a word changed or invalidated between calls is decoded again, and a taken branch with its delay slot keeps order
(setq *cpu* (make-mme))
(check "decode cache: a 3-word macro decodes once"
       (progn (run 0 nil (addi 2 0 0 #x100 0) (addi 4 2 0 11 1) (addi 1 0 0 0 0))
              (list *sent* (mme-dc-misses *cpu*)))
       '(((256 11)) 3))
(check "decode cache: the same call reuses every index"
       (progn (run 0 nil (addi 2 0 0 #x100 0) (addi 4 2 0 11 1) (addi 1 0 0 0 0))
              (list *sent* (mme-dc-misses *cpu*)))
       '(((256 11)) 3))
(check "decode cache: a changed word decodes again and runs its new value"
       (progn (run 0 nil (addi 2 0 0 #x100 0) (addi 4 2 0 22 1) (addi 1 0 0 0 0))
              (list *sent* (mme-dc-misses *cpu*)))
       '(((256 22)) 4))
(check "decode cache: slot invalidation drops one entry"
       (progn (mme-dc-invalidate-slot *cpu* 1)
              (run 0 nil (addi 2 0 0 #x100 0) (addi 4 2 0 22 1) (addi 1 0 0 0 0))
              (list *sent* (mme-dc-misses *cpu*)))
       '(((256 22)) 5))
(check "decode cache: full invalidation drops all entries"
       (progn (mme-dc-invalidate *cpu*)
              (run 0 nil (addi 2 0 0 #x100 0) (addi 4 2 0 22 1) (addi 1 0 0 0 0))
              (list *sent* (mme-dc-misses *cpu*)))
       '(((256 22)) 8))
(setq *cpu* (make-mme))
(check "decode cache: a taken branch and its delay slot, decoded once"
       (progn (run 0 nil
                   (addi 2 0 0 #x200 0)
                   (br 0 0 0 3 0)
                   (addi 4 3 0 10 0)
                   (addi 4 0 0 99 1)
                   (addi 4 0 0 20 1)
                   (addi 1 0 0 0 0))
              (list *sent* (mme-dc-misses *cpu*)))
       '(((512 10) (512 20)) 5))
(check "decode cache: the branch call reuses its indices"
       (progn (run 0 nil
                   (addi 2 0 0 #x200 0)
                   (br 0 0 0 3 0)
                   (addi 4 3 0 10 0)
                   (addi 4 0 0 99 1)
                   (addi 4 0 0 20 1)
                   (addi 1 0 0 0 0))
              (list *sent* (mme-dc-misses *cpu*)))
       '(((512 10) (512 20)) 5))

;; Unified nvmme model helpers & entry points on model mme
(check "nvmme model metadata (mme)"
       (list (nvmme-model) (nvmme-model-case (:mme :mme) (:mme2 :mme2))
             (nvmme-model-has :dram) (nvmme-model-value :word-bits))
       '(mme :mme nil 32))
(let ((u (make-nvmme)))
  (dotimes (i 64) (setf (aref *code* i) 0))
  (setf (aref *code* 0) (addi 2 0 0 #x123 0)
        (aref *code* 1) (addi 4 0 1 7 1)
        (aref *code* 2) (addi 0 0 0 0 0))
  (setq *params* nil *sent* nil)
  (nvmme-start u 0 42)
  (nvmme-run u)
  (check "nvmme unified entry (mme)" (list (nvmme-decode (addi 0 0 0 0 0)) *sent*) '(9 ((#x123 49)))))
