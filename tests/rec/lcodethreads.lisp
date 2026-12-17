;; the table of blocks of code in a guest's own memory (src/rec/lcode.lisp) on
;; several host threads, lowered to C with threads.c: four SPU local stores
;; hold one job at one address, each on a host thread that, round after round,
;; finds the job's block (making it, a RET, under the translation lock when
;; there is none) and stores into its own code, armed for its instance, as the
;; SPU would (a new epoch, the mark to leave). The block is made once; every
;; find but the first finds it by content; each instance's epoch moves by its
;; own stores only. The reference host-test-threads (and ECL) runs the four in
;; turn, and must print the same.
(in-package :rec)

(defun lv2-syscall (cpu)
  (declare (type ppu cpu) (ignore cpu))
  nil)
(defun hle-trap (cpu index)
  (declare (type ppu cpu) (ignore cpu index))
  nil)

;; the build's table of SPU local code (spu.lisp: define-local-code
;; isa.spu::spu, its words read by spu-rec-fetch)

(declaim (type (simple-array isa.spu:spu (4)) *tcpus*))
(defparameter *tcpus* (let ((v (make-array 4))) (dotimes (i 4 v) (setf (aref v i) (isa.spu:make-spu)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sublis-spu (x)
    "X with its symbols the SPU's: the assembler's mnemonics and labels"
    (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
          ((consp x) (cons (sublis-spu (car x)) (sublis-spu (cdr x))))
          (t x))))

(defmacro defwords (name origin &rest program)
  "NAME: the words of the SPU PROGRAM assembled at ORIGIN"
  (let ((w (isa.spu:spu-assemble (sublis-spu program) :origin origin)))
    `(progn (declaim (type (simple-array u32 (,(length w))) ,name))
            (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

(defwords *tjob* #x4C00 top (ai 3 3 1) (a 4 4 3) (brnz 5 top))
(defconstant +torg+ #x4C00)
(defconstant +rounds+ 2000)

;; each thread's own element
(declaim (type (simple-array u64 (4)) *tleaves*))
(defparameter *tleaves* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))

(defun tblock (inst)
  "the job's block for INST, made under the translation lock when the table
   has none (a second look first) -> its slot"
  (declare (type u32 inst))
  (let* ((ls (isa.spu:spu-ls (aref *tcpus* inst))) (s (lcode-find inst ls +torg+)))
    (declare (type u32 s))
    (when (= s +lcode-none+)
      (rec-lock)
      (setq s (lcode-find inst ls +torg+))
      (when (= s +lcode-none+)
        (setf (aref *rec-code* 0) #xC3)
        (setq *rec-pos* 1)
        (setq s (lcode-commit inst ls +torg+ 3 0 3)))
      (host-rec-unlock))
    s))

;; thread I: its rounds, armed for instance I
(define-entry rec-thread-body "rec_thread_body" (i)
  (declare (type u32 i))
  (host-lcode-arm i)
  (dotimes (r +rounds+)
    (tblock i)
    (lcode-written (+ +torg+ 4) 4)
    (unless (= (host-lcode-leave) 0)
      (setf (aref *tleaves* i) (+ (aref *tleaves* i) 1))
      (host-lcode-leave-set 0)))
  (host-lcode-arm +lcode-none+)
  nil)

(defhost host-test-threads ((n u32)) nil
  (dotimes (i n) (rec-thread-body i))
  nil)

(define-entry main "main" ()
  (dotimes (k 4)
    (dotimes (i (length *tjob*))
      (isa.spu:spu-ls-store (aref *tcpus* k) (+ +torg+ (* 4 i)) 4 (aref *tjob* i))))
  (host-test-threads 4)
  (host-write-string "blocks ") (host-write-udec *lcode-blocks*)
  (host-write-string ", found by content ") (host-write-udec (lcode-found))
  (host-write-string ", new epochs ") (host-write-udec (lcode-bumps))
  (host-newline)
  (dotimes (k 4)
    (host-write-string "instance ") (host-write-udec k)
    (host-write-string ": epoch ") (host-write-udec (aref *lcode-epoch* k))
    (host-write-string ", left ") (host-write-udec (aref *tleaves* k))
    (host-newline)))

#-ctil (main)
