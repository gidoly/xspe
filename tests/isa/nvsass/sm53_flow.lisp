;; SM53 control flow (src/isa/sm53/flow.lisp) on the warp step with reconvergence (exec.lisp): our own programs,
;; laid out by the assembler (asm.lisp), each run on four lanes whose R0 is the lane's number. Each case prints
;; the warp's steps, its exception and each lane's results. The values are the programs' meaning, worked out by
;; hand in the comments: a step count shows where the lanes ran together (a divergent branch runs one side, then
;; the other, then the rest once). sm53_flow evaluates this file (run.lisp calls main), lower_sm53flow runs it
;; as C: both print the same.
(in-package :isa.nvsass)

;; a program at CODE: the words, sized in a declaration (ITEMS a list, or a variable that holds one)
(defmacro defprog (name code items &key (region 0))
  (let* ((items (if (symbolp items) (symbol-value items) items))
         (n (length (sm53-program items :code code :region region))))
    `(progn (defparameter ,name (sm53-program ',items :code ,code :region ,region))
            (declaim (type (simple-array (unsigned-byte 64) (,n)) ,name)))))

;; the bytes from label A to label B of ITEMS (a variable) laid out at CODE
(defmacro label-distance (items code a b)
  (multiple-value-bind (words labels) (sm53-program (symbol-value items) :code code)
    (declare (ignore words))
    (- (cdr (assoc b labels)) (cdr (assoc a labels)))))

;; 1. SSY and SYNC around an if and an else: lanes 0 and 1 (R0 < 2) take the branch to THEN, lanes 2 and 3 run
;; ELSE first (its pc is lower), then lanes 0 and 1 run THEN, and all four run JOIN together. Steps: MOV32I,
;; ISETP, SSY, BRA, 2 of ELSE, 2 of THEN, IADD and EXIT once: 10. R2 #x10 or #x20, R3 R2 + R0, the stack empty.
(defprog *p-if* #x10000
  ((mov32i :rd 1 :imm32 2)
   (isetp-r :ra 0 :rb 1 :cmp 1 :signed 1 :pred-s 7 :pred-d 0 :pred-dn 7)
   (ssy :target (:to join))
   (bra :pred 0 :target (:to then))
   (mov32i :rd 2 :imm32 #x20)
   (sync)
   then
   (mov32i :rd 2 :imm32 #x10)
   (sync)
   join
   (iadd-r :rd 3 :ra 2 :rb 0)
   (exit)))

;; 2. PBK and BRK: a loop that counts R1 up to R0. Lane k breaks out after k + 1 tests and waits at AFTER while
;; the others go round. Steps: MOV32I, PBK, then four for each turn (ISETP, BRK, IADD32I, BRA) for R1 = 0, 1, 2,
;; then ISETP and BRK for R1 = 3, then EXIT: 2 + 12 + 2 + 1 = 17. R1 = R0.
(defprog *p-brk* #x11000
  ((mov32i :rd 1 :imm32 0)
   (pbk :target (:to after))
   top
   (isetp-r :ra 1 :rb 0 :cmp 6 :signed 1 :pred-s 7 :pred-d 0 :pred-dn 7)
   (brk :pred 0)
   (iadd32i :rd 1 :ra 1 :imm32 1)
   (bra :target (:to top))
   after
   (exit)))

;; 3. PCNT and CONT: the sum of i for i from 0 to 3 but i = R0, which CONTinues before the sum. Each turn: PCNT,
;; ISETP, @P0 CONT (lane i goes to NEXT), IADD, CONT (5 steps), then IADD32I, ISETP, BRK, BRA at NEXT (4 steps),
;; but the last turn's BRA, which no lane reaches. Steps: 3 + 4 x 9 - 1 + EXIT = 39. R2 = 6 - R0, R1 = 4.
(defprog *p-cont* #x12000
  ((mov32i :rd 1 :imm32 0)
   (mov32i :rd 2 :imm32 0)
   (pbk :target (:to done))
   top
   (pcnt :target (:to next))
   (isetp-r :ra 1 :rb 0 :cmp 2 :pred-s 7 :pred-d 0 :pred-dn 7)
   (cont :pred 0)
   (iadd-r :rd 2 :ra 2 :rb 1)
   (cont)
   next
   (iadd32i :rd 1 :ra 1 :imm32 1)
   (isetp-i :ra 1 :imm 4 :cmp 6 :signed 1 :pred-s 7 :pred-d 0 :pred-dn 7)
   (brk :pred 0)
   (bra :target (:to top))
   done
   (exit)))

;; 4. CAL and RET; PRET and RET: CAL pushes the instruction after it, where FN's RET goes; PRET pushes BACK,
;; and FN2's RET goes there. R5 7, R4 8, R7 9,
;; R6 #x108. Steps: CAL, MOV32I, RET, IADD32I, PRET, BRA, MOV32I, RET, IADD32I, EXIT: 10.
(defprog *p-call* #x13000
  ((cal :target (:to fn))
   (iadd32i :rd 4 :ra 5 :imm32 1)
   (pret :target (:to back))
   (bra :target (:to fn2))
   back
   (iadd32i :rd 6 :ra 4 :imm32 #x100)
   (exit)
   fn
   (mov32i :rd 5 :imm32 7)
   (ret)
   fn2
   (mov32i :rd 7 :imm32 9)
   (ret)))

;; 5. EXIT in a branch and KIL: lane 0 (R0 < 1) exits at the first EXIT, lane 2 (R0 = 2) is killed, lanes 1
;; and 3 write R8 5. Steps: MOV32I, ISETP, EXIT, ISETP, KIL, MOV32I, EXIT: 7.
(defprog *p-exit* #x14000
  ((mov32i :rd 1 :imm32 1)
   (isetp-r :ra 0 :rb 1 :cmp 1 :signed 1 :pred-s 7 :pred-d 0 :pred-dn 7)
   (exit :pred 0)
   (isetp-i :ra 0 :imm 2 :cmp 2 :pred-s 7 :pred-d 1 :pred-dn 7)
   (kil :pred 1)
   (mov32i :rd 8 :imm32 5)
   (exit)))

;; 6. JMP to an absolute target (from the region #x14F00), BRX by a register, a condition code test, and an SSY
;; whose bits 16-19 read P0 (false here): it has no guard, so it pushes, and the SYNC finds its token. JMP skips
;; the first MOV32I (R9 stays 0). BRX's register R10 is 0 in lanes 0 and 1 (to T1, R11 1) and T2 - T1 in lanes 2
;; and 3 (to T2, R11 2). IADD.CC of R0 + RZ sets Z in lane 0 only, and BRA.EQU (test 10, Z) takes lane 0 to ZERO
;; (R12 #x55). Steps: MOV32I, SSY, JMP, BRX, MOV32I and BRA of T1, MOV32I of T2, IADD, BRA, MOV32I of lanes 1-3,
;; SYNC of lanes 1-3, MOV32I and SYNC of ZERO, EXIT: 14.
(eval-when (:compile-toplevel :load-toplevel :execute)
 (defparameter *jump-items*
 '((mov32i :rd 13 :imm32 0)
   (ssy :pred 0 :target (:to fin))
   (jmp :addr (:to over))
   (mov32i :rd 9 :imm32 1)
   over
   (brx :ra 10 :target (:to t1))
   t1
   (mov32i :rd 11 :imm32 1)
   (bra :target (:to ztest))
   t2
   (mov32i :rd 11 :imm32 2)
   ztest
   (iadd-r :rd 14 :ra 0 :rb 255 :cc 1)
   (bra :cc-test 10 :target (:to zero))
   (mov32i :rd 12 :imm32 #x33)
   (sync)
   zero
   (mov32i :rd 12 :imm32 #x55)
   (sync)
   fin
   (exit))))
(defprog *p-jump* #x15000 *jump-items* :region #x14F00)
;; BRX's register in lanes 2 and 3: the bytes from T1 to T2
(defconstant +brx10+ (label-distance *jump-items* #x15000 t1 t2))

;; 7. faults: a SYNC with no SYNC token raises :crs (2) at the SYNC; a BRA whose target is in a constant
;; buffer (bit 5) is not described (3). Each stops the warp at its first step.
(defprog *p-crs* #x16000 ((sync) (exit)))
(defprog *p-cbuf* #x17000 ((bra :cbuf-form 1) (exit)))

;; 7. PEXIT and EXIT: PEXIT pushes an EXIT token; conditional and unconditional EXIT pop it and jump
;; to AFTER, where all lanes reconverge before the outer EXIT (with no token left) ends the warp.
(defprog *p-pexit* #x18000
  ((mov32i :rd 1 :imm32 2)
   (isetp-r :ra 0 :rb 1 :cmp 1 :signed 1 :pred-s 7 :pred-d 0 :pred-dn 7)
   (pexit :target (:to after))
   (exit :pred 0)
   (mov32i :rd 2 :imm32 #x22)
   (exit)
   after
   (iadd32i :rd 3 :ra 2 :imm32 #x100)
   (exit)))

;; 8. CAL, JCAL, JMP and JMX with cbuf-form 1: target offset or address loaded from constant buffer bank 1.
(defprog *p-cbuf-flow* #x19000
  ((cal :cbuf-form 1 :target #x10000)
   (jcal :cbuf-form 1 :addr #x10004)
   (jmp :cbuf-form 1 :addr #x10008)
   (mov32i :rd 15 :imm32 #xBAD)
   (jmx :cbuf-form 1 :ra 255 :addr #x1000C)
   (mov32i :rd 16 :imm32 #x11)
   (ret)
   (mov32i :rd 17 :imm32 #x22)
   (ret)
   (exit))
  :region #x18F00)

;; 9. SAM and RAM: launched with mask #x5 (lanes 0 and 2 active, lanes 1 and 3 off). Pre-SAM R1=#x11 runs on
;; lanes 0, 2 only; SAM activates all lanes so R2=R0+#x20 runs on lanes 0..3; RAM restores mask #x5 so post-RAM
;; R3=#x33 and EXIT run on lanes 0, 2 only. Steps: MOV32I, SAM, IADD32I, RAM, MOV32I, EXIT = 6.
(defprog *p-sam* #x1A000
  ((mov32i :rd 1 :imm32 #x11)
   (sam)
   (iadd32i :rd 2 :ra 0 :imm32 #x20)
   (ram)
   (mov32i :rd 3 :imm32 #x33)
   (exit)))

;; 10. RAM without matching SAM raises :crs (2) at the RAM.
(defprog *p-ram-underflow* #x1B000 ((ram) (exit)))

(defvar *warp* (make-sm53-warp))
(declaim (type sm53-warp *warp*))

(defun show-reg (lane r)
  (declare (type (unsigned-byte 8) lane r))
  (host-write-string " r")
  (host-write-dec r)
  (host-write-string "=")
  (host-write-hex (aref (sm53-r (aref (sm53-warp-lanes *warp*) lane)) r) 0))

;; load PROG at CODE, R0 = the lane and R10 = +BRX10+ in lanes 2 and 3, run it on lanes 0-3, print the steps,
;; the exception, the pc of the last step and the registers REGS of each lane, its stack depth, done and killed
(defmacro run-case-mask (name prog code region mask &rest regs)
  `(let ((w *warp*))
     (dotimes (i (length ,prog))
       (with-isa (sm53) (set-mem 64 (+ ,code (* 8 i)) (aref ,prog i))))
     (dotimes (lane 4)
       (let ((cpu (aref (sm53-warp-lanes w) lane)))
         (dotimes (r 255) (setf (aref (sm53-r cpu) r) 0))
         (setf (sm53-pr cpu) #x80 (sm53-cc cpu) 0 (aref (sm53-r cpu) 0) lane
               (aref (sm53-r cpu) 10) (if (>= lane 2) +brx10+ 0))))
     (sm53-warp-start w ,mask ,code ,region)
     (let ((steps (sm53-warp-run w 1000)))
       (host-write-string ,name)
       (host-write-string ": steps ")
       (host-write-dec steps)
       (host-write-string " exc ")
       (host-write-dec (sm53-warp-exc w))
       (host-write-string " pc ")
       (host-write-hex (sm53-warp-pc w) 0)
       (when (/= ,mask #xF)
         (host-write-string " mask ")
         (host-write-hex (sm53-warp-mask w) 0))
       (host-newline))
     (dotimes (lane 4)
       (let ((cpu (aref (sm53-warp-lanes w) lane)))
         (host-write-string "  lane ")
         (host-write-dec lane)
         ,@(mapcar (lambda (r) `(show-reg lane ,r)) regs)
         (host-write-string " depth ")
         (host-write-dec (sm53-crs-depth cpu))
         (host-write-string " done ")
         (host-write-dec (sm53-done cpu))
         (host-write-string " killed ")
         (host-write-dec (sm53-killed cpu))
         (host-newline)))))

(defmacro run-case (name prog code region &rest regs)
  `(run-case-mask ,name ,prog ,code ,region #xF ,@regs))

(define-entry main "main" ()
  (run-case "if" *p-if* #x10000 0 2 3)
  (run-case "brk" *p-brk* #x11000 0 1)
  (run-case "cont" *p-cont* #x12000 0 1 2)
  (run-case "call" *p-call* #x13000 0 4 5 6 7)
  (run-case "exit" *p-exit* #x14000 0 8)
  (run-case "jump" *p-jump* #x15000 #x14F00 9 11 12 13)
  (run-case "crs" *p-crs* #x16000 0 1)
  (run-case "cbuf" *p-cbuf* #x17000 0 1)
  (run-case "pexit" *p-pexit* #x18000 0 2 3)
  (setf (aref *sm53-cb* (+ (* 1 16384) 0)) #x28
        (aref *sm53-cb* (+ (* 1 16384) 1)) #x150
        (aref *sm53-cb* (+ (* 1 16384) 2)) #x130
        (aref *sm53-cb* (+ (* 1 16384) 3)) #x168)
  (run-case "cbuf-flow" *p-cbuf-flow* #x19000 #x18F00 15 16 17)
  (run-case-mask "sam-ram" *p-sam* #x1A000 0 #x5 1 2 3)
  (run-case "ram-underflow" *p-ram-underflow* #x1B000 0 1))

#-ctil (main)
