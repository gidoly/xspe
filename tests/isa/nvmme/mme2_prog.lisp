;; The Turing macro unit as a guest, lowered to C (lower_mme2) as well as evaluated: three macros of mme2_sem
;; (their words as sem.lisp's assembler made them, printed in mme2_sem.out) give the sends that mme2_sem checks by
;; hand, through the 96-bit fetch and the 64-bit products of the C; then a macro whose JAL goes to itself for ever
;; is cut off after +MME2-STEPS+ instructions, counted and said once, and a second call starts again from 0 steps.
;; Too slow for ctil --eval, so the test is the lowered program only.

(in-package :isa.nvmme)

(defparameter *code* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *params* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *next* 0)
(defparameter *spin* 0)                 ; 1: every word of the code is the JAL to itself
(defparameter *pause-at* 0)             ; method that triggers mme2-pause (0: none)
(declaim (type (simple-array (unsigned-byte 32) (64)) *code*) (type (simple-array (unsigned-byte 32) (8)) *params*)
         (type (unsigned-byte 32) *next* *spin* *pause-at*))

(defun mme2-fetch (w)
  (declare (type (unsigned-byte 32) w))
  ;; the JAL with offset 0 (#x8000), its words as sem.lisp's assembler lays them out
  (if (= *spin* 1)
      (case (mod w 3) (0 #x00000003) (1 #x18C02000) (t #x318C6300))
      (aref *code* (logand w 63))))
(defun mme2-param ()
  (prog1 (aref *params* (logand *next* 7)) (setq *next* (+ *next* 1))))
(defun mme2-send (m v)
  (declare (type (unsigned-byte 32) m v))
  (host-write-string "send ")
  (host-write-hex m 4)
  (host-write-string " ")
  (host-write-hex v 8)
  (host-newline)
  (when (and (/= *pause-at* 0) (= m *pause-at*))
    (setq *pause-at* 0)
    (nvmme-pause *cpu*)))

(defvar *cpu* (make-nvmme))
(declaim (type mme2 *cpu*))

(defmacro run-words (name params &rest words)
  `(progn
     (host-write-string ,name)
     (host-newline)
     (dotimes (i 64) (setf (aref *code* i) 0))
     ,@(loop for w in words for i from 0 collect `(setf (aref *code* ,i) ,w))
     ,@(loop for p in params for i from 0 collect `(setf (aref *params* ,i) ,p))
     (setq *next* 0 *spin* 0)
     (nvmme-start *cpu* 0)
     (nvmme-run *cpu*)))

(defun report ()
  (host-write-string "cut ")
  (host-write-dec *mme2-cut*)
  (host-write-string " steps ")
  (host-write-dec *mme2-steps*)
  (host-write-string " running ")
  (host-write-dec (mme2-running *cpu*))
  (host-newline))

(define-entry main "main" ()
  (run-words "mul" (#x80000000 3 #xFFFFFFFF #xFFFFFFFF)
             #x00000003 #x1D080000 #x31C00300 #x00000003 #x1D180000 #x31C10300 #x00000003 #x18294000 #x02021300
             #x00000003 #x18394000 #x06231B00 #x00000003 #x18494000 #x06241300 #x2C343407 #x05C00340 #x304C0300
             #x2C34340F #x07C00340 #xB06C0300 #x2C343417 #x09C00341 #x308C0301 #x00000003 #x18C00000 #x318C0300)
  (run-words "merge" (#x0C406FE0 #x76543210)
             #x00000003 #x1D080000 #x31C00300 #x0000C450 #x201C0C65 #x02014300 #x0000C820 #x202C0865 #x02024300
             #x00000003 #x18C01862 #x02034300 #x2C343407 #x03C00340 #x302C0300 #x2C34340F #x05C00340 #xB04C0300
             #x00340003 #x18C00341 #x306C0301 #x00000003 #x18C00000 #x318C0300)
  (run-words "loop-5" (5)
             #x00000003 #x18080000 #x31C00300 #x00000003 #x18C00000 #x31810300 #x00000003 #x18C00000 #xF00C5F00
             #x00000003 #x18C00000 #x318C0300 #x00000003 #x18C00000 #x00108300 #x00000003 #x18C00000 #x72210300
             #x2C343407 #x01C00340 #x300C0300 #x00340003 #x18C00340 #xB02C0301 #x00000003 #x18C00000 #x318C0300)
  (run-words "carry" (#xFFFFFFFF 1 5 7)
             #x00000003 #x1D080000 #x31C00300 #x00000003 #x1D180000 #x31C10300 #x00000000 #x62284000 #x02020300
             #x00000000 #x4338C000 #x06230B00 #x00000000 #x2048C000 #x04340B00 #x2C343407 #x05C00340 #x304C0300
             #x2C34340F #x07C00340 #xB06C0300 #x2C343417 #x09C00341 #x308C0301 #x00000003 #x18C00000 #x318C0300)
  (setq *pause-at* #xD02)
  (run-words "pause-resume" (#xFFFFFFFF 1 5 7)
             #x00000003 #x1D080000 #x31C00300 #x00000003 #x1D180000 #x31C10300 #x00000000 #x62284000 #x02020300
             #x00000000 #x4338C000 #x06230B00 #x00000000 #x2048C000 #x04340B00 #x2C343407 #x05C00340 #x304C0300
             #x2C34340F #x07C00340 #xB06C0300 #x2C343417 #x09C00341 #x308C0301 #x00000003 #x18C00000 #x318C0300)
  (host-write-string "paused ")
  (host-write-dec (mme2-paused *cpu*))
  (host-write-string " running ")
  (host-write-dec (mme2-running *cpu*))
  (host-newline)
  (nvmme-resume *cpu*)
  (host-write-string "resumed ")
  (host-write-dec (mme2-paused *cpu*))
  (host-write-string " running ")
  (host-write-dec (mme2-running *cpu*))
  (host-newline)
  (setq *spin* 1)
  (nvmme-start *cpu* 0)
  (nvmme-run *cpu*)
  (report)
  (nvmme-start *cpu* 0)
  (nvmme-run *cpu*)
  (report))
