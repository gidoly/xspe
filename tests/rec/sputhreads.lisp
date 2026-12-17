;; the SPU's recompiled blocks on several host threads (spu.lisp, lcode.lisp,
;; block.lisp), lowered to C with threads.c: four SPUs, each run by
;; spu-rec-run on a host thread of its own, hold one program at one address,
;; whose loop stores into its own code page every turn (a new epoch for its
;; instance, the block left after the store, found again by content). Each
;; must end as the interpreter ends from the same state, and the table's
;; counts must be those of the four runs one after another. The reference
;; host-test-threads (and ECL) runs them in turn.
(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sublis-spu (x)
    "X with its symbols the SPU's: the assembler's mnemonics and labels"
    (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
          ((consp x) (cons (sublis-spu (car x)) (sublis-spu (cdr x))))
          (t x))))

(defmacro defprogram (name origin &rest program)
  "NAME: the words of the SPU PROGRAM assembled at ORIGIN"
  (let ((w (isa.spu:spu-assemble (sublis-spu program) :origin origin)))
    `(progn (declaim (type (simple-array u32 (,(length w))) ,name))
            (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

;; r5 turns: r3 counts, r4 sums, a store of r4 into the code's subpage (0x4C30,
;; past the program, within the same 64-byte subpage) each turn
(defprogram *tprog* #x4C00
  (il 3 0) (il 4 0) (ila 9 #x4C30)
  top (ai 3 3 1) (a 4 4 3) (stqd 4 0 9) (ai 5 5 -1) (brnz 5 top)
  (stop #x20))
(defconstant +torg+ #x4C00)

(declaim (type (simple-array isa.spu:spu (4)) *trec*) (type isa.spu:spu *tref*))
(defparameter *trec* (let ((v (make-array 4))) (dotimes (i 4 v) (setf (aref v i) (isa.spu:make-spu)))))
(defparameter *tref* (isa.spu:make-spu))
(declaim (type (simple-array u64 (4)) *tran*))
(defparameter *tran* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))

(defun tturns (i) (declare (type u32 i)) (* 500 (+ i 1)))

(defun tload (cpu i)
  "the program into CPU's local store, r5 thread I's turns, started"
  (declare (type isa.spu:spu cpu) (type u32 i))
  (dotimes (k (length *tprog*))
    (isa.spu:spu-ls-store cpu (+ +torg+ (* 4 k)) 4 (aref *tprog* k)))
  (setf (aref (isa.spu:spu-gpr cpu) 5) (* (tturns i) #x00000001000000010000000100000001))
  (isa.spu:spu-start cpu +torg+))

;; thread I: its SPU, instance I, run to its stop
(define-entry rec-thread-body "rec_thread_body" (i)
  (declare (type u32 i))
  (setf (aref *tran* i) (spu-rec-run (aref *trec* i) i 100000000))
  nil)

(defhost host-test-threads ((n u32)) nil
  (dotimes (i n) (rec-thread-body i))
  nil)

(define-entry main "main" ()
  (dotimes (i 4)
    (tload (aref *trec* i) i)
    (lcode-wrote i 0 #x40000))
  (host-test-threads 4)
  (dotimes (i 4)
    (spu-mirror-copy *tref* *zero-spu*)
    (tload *tref* i)
    (let ((ran (isa.spu:spu-run *tref* 100000000)))
      (host-write-string "SPU ") (host-write-udec i)
      (host-write-string ": ran ") (host-write-udec (aref *tran* i))
      (host-write-string ", r4 ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *trec* i)) 4)) 8)
      (host-write-string (if (and (= ran (aref *tran* i)) (spu-mirror-same (aref *trec* i) *tref*))
                             ", as the interpreter" ", NOT as the interpreter"))
      (host-newline)))
  (host-write-string "blocks ") (host-write-udec *lcode-blocks*)
  (host-write-string ", found by content ") (host-write-udec (lcode-found))
  (host-write-string ", new epochs ") (host-write-udec (lcode-bumps))
  (host-write-string ", run ") (host-write-udec (lcode-entered))
  (host-write-string ", instructions in them ") (host-write-udec (lcode-ran))
  (host-newline))

(declaim (type isa.spu:spu *zero-spu*))
(defparameter *zero-spu* (isa.spu:make-spu) "a cleared SPU")

#-ctil (main)
