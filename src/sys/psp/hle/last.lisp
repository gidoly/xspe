;;;; last.lisp - the HLE's dispatch: every DEFPHLE by NID, after all of them; the run's summary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.psp)

;; the imports with no HLE: each one's first call said
(declaim (type (simple-array (unsigned-byte 8) (4096)) *imp-said*))
(defparameter *imp-said* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defun hle-unknown (index)
  (declare (type u32 index))
  (setq *hle-unknown-calls* (+ *hle-unknown-calls* 1))
  (when (= (aref *imp-said* index) 0)
    (setf (aref *imp-said* index) 1)
    (let ((lib (logand (aref *imp-lib* index) #x1FFFFFFF)))
      (say 0 "hle: NID " (hex (aref *imp-nid* index) 8) " of " (text lib (cstr-len lib 64))
           " has no HLE yet: it returns 0")))
  0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun phle-arg-form (place)
    "the form reading a :mips-eabi32 HOOK-LAYOUT PLACE from C's state"
    (ecase (first place)
      (:r `(wrap 32 (aref (mips-gpr c) ,(nth (second place) *phle-arg-regs*))))
      (:stack `(mem-read 32 (logand (wrap 32 (+ (aref (mips-gpr c) ,*phle-sp-reg*) ,(second place))) #x1FFFFFFF) :le)))))

(defmacro define-psp-dispatch ()
  (let ((decls (remove-if-not (lambda (d) (getf (second d) :nid)) (hook-decls-of :mips-eabi32))))
    `(progn
       (defun hle-known (nid)
         (declare (type u32 nid))
         (case nid (,(mapcar (lambda (d) (getf (second d) :nid)) decls) 1) (t 0)))
       (defun hle-call (index)
         (declare (type u32 index))
         (cond
           ((= index +code-thread-return+) (thread-return))
           ((= index +code-start-return+) (start-return))
           ((>= index *imp-count*)
            (say 0 "psp: a syscall of code " (hex index 5) " that no import has, at pc " (hex (mips-pc *cpu*) 8))
            (setq *cpu-stopped* 1 *cpu-faulted* 1))
           (t
            (setq *hle-switched* 0 *hle-hi* 0)
            (let* ((c *cpu*)
                   (r (case (aref *imp-nid* index)
                        ,@(loop for d in decls
                                for p = (second d)
                                collect `(,(getf p :nid)
                                          (,(getf p :handler)
                                           ,@(mapcar #'phle-arg-form (hook-layout :mips-eabi32 (getf p :args))))))
                        (t (hle-unknown index)))))
              (when (= *hle-switched* 0)
                (setf (aref (mips-gpr *cpu*) (psp-res-reg 0)) (wrap 32 r)
                      (aref (mips-gpr *cpu*) (psp-res-reg 1)) (wrap 32 *hle-hi*))
                ;; the waits whose time passed during the call end now (a better thread among them runs)
                (th-wake-due))
              (when (= *hle-resched* 1) (kcore-resched)))))
         nil))))

;; a timed wait's end (cpu.lisp's hook): a delay or a vblank wait returns 0; an object's wait writes 0 to
;; its timeout and returns SCE_KERNEL_ERROR_WAIT_TIMEOUT, and its object lets the waiters after it go
;; when they may now (a FIFO semaphore's)
(defun th-timeout (i)
  (declare (type u32 i))
  (let ((wt (aref *th-wait* i)) (id (aref *th-wait-id* i)) (tptr (aref *th-wait-tptr* i)))
    (if (or (= wt +wt-delay+) (= wt +wt-vblank+))
        (progn (setf (aref *th-wake* i) 0) (kcore-resume i 0))
        (progn
          (when (/= tptr 0) (hle-write 32 (logand tptr #x1FFFFFFF) 0 :le))
          (setf (aref *th-wake* i) 0 (aref *th-wait-tptr* i) 0)
          (when (= wt +wt-eventflag+) (evf-put-pattern i id))
          (kcore-resume i +sce-error-wait-timeout+)
          (when (= wt +wt-sema+) (sema-serve id 1))
          (when (= wt +wt-vpl+) (vpl-timed-out id))))
    nil))
(define-psp-dispatch)

(defun hle-tick () nil)
(defun hle-say-summary ()
  (when (> *tty-len* 0) (tty-flush))
  (say 0 "run: hle unknown calls " (udec *hle-unknown-calls*)))
