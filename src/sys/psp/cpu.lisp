;;;; cpu.lisp - the PSP's CPU run loop: the Allegrex interpreted, its threads, the HLE's calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Allegrex (src/isa/mips, model allegrex) runs until it raises an
;;;; exception. A SYSCALL whose 20-bit code names an import (loader.lisp: each
;;;; import's stub is "jr ra" then "syscall code") is the HLE's (HLE-CALL,
;;;; hle/): it reads its arguments from a0-a3 and t0-t3, writes v0 (and v1),
;;;; and the CPU goes on past the syscall, at the stub's return. Any other
;;;; exception stops the run and says which, where.
;;;;
;;;; Threads: up to +max-threads+, each with the whole context the Allegrex
;;;; keeps (its GPRs, HI and LO, pc and npc, the FPU's and the VFPU's
;;;; registers, the link of LL), saved and restored whole when the HLE
;;;; switches from one to another. Switches happen only in an HLE call (a
;;;; thread that waits or ends, or one of higher priority made ready), on the
;;;; kernel's scheduler: the ready thread of the highest priority (the lowest
;;;; number) runs; among equals each priority keeps a queue, a thread made
;;;; ready at its back, the running one put back at its front when a higher
;;;; one takes the CPU ([PPSSPP] sceKernelThread.cpp __KernelChangeReadyState;
;;;; the queue's order is th-rq's). A suspended thread does not run. Time is
;;;; the instructions run at +cpu-hz+; when every thread waits, it jumps to the
;;;; first wake.

(in-package :sys.psp)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *phle-arg-regs*
    (mapcar (lambda (r) (abi-reg-number 'mips-eabi32 r)) (abi-args 'mips-eabi32 :int)))
  (defparameter *phle-res-regs*
    (mapcar (lambda (r) (abi-reg-number 'mips-eabi32 r)) (abi-results 'mips-eabi32 :int)))
  (defparameter *phle-sp-reg* (abi-reg-number 'mips-eabi32 (abi 'mips-eabi32 :sp)))
  (defparameter *phle-gp-reg* (abi-reg-number 'mips-eabi32 (abi-reserved 'mips-eabi32 :gp)))
  (defparameter *phle-link-reg* (abi-reg-number 'mips-eabi32 (abi 'mips-eabi32 :link))))
(defmacro psp-arg-reg (i) (nth i *phle-arg-regs*))
(defmacro psp-res-reg (&optional (i 0)) (nth i *phle-res-regs*))
(defmacro psp-sp-reg () *phle-sp-reg*)
(defmacro psp-gp-reg () *phle-gp-reg*)
(defmacro psp-link-reg () *phle-link-reg*)

(defconstant +max-threads+ 64)
(defconstant +cpu-go+ 0)
(defconstant +cpu-stop+ 1)
;; the syscall codes the machine keeps for itself, past the imports': a thread's return, module_start's
(defconstant +code-thread-return+ #xFFFF0)
(defconstant +code-start-return+ #xFFFF1)
;; thread states
(defconstant +th-free+ 0)
(defconstant +th-dormant+ 1)
(defconstant +th-ready+ 2)
(defconstant +th-waiting+ 3)

(declaim (type u64 *cpu-insns*) (type u8 *cpu-stopped* *cpu-faulted*) (type u32 *vblanks* *th-cur*))
(defparameter *cpu-insns* 0)
(defparameter *cpu-stopped* 0)
(defparameter *cpu-faulted* 0)
(defparameter *vblanks* 0)
(defparameter *th-cur* 0)

(defmacro def-th-array (name type n)
  `(progn (declaim (type (simple-array ,type (,n)) ,name))
          (defparameter ,name (make-array ,n :element-type ',type :initial-element 0))))
(def-th-array *th-state* (unsigned-byte 8) 64)
(def-th-array *th-prio* (unsigned-byte 32) 64)
(def-th-array *th-entry* (unsigned-byte 32) 64)
(def-th-array *th-stack* (unsigned-byte 32) 64)       ; its stack's top
(def-th-array *th-stack-size* (unsigned-byte 32) 64)
(def-th-array *th-name* (unsigned-byte 32) 64)        ; the guest address of its name
(def-th-array *th-gp* (unsigned-byte 32) 64)
(def-th-array *th-wake* (unsigned-byte 64) 64)        ; a timed wait's end, in microseconds
(def-th-array *th-wait* (unsigned-byte 8) 64)         ; what it waits for (hle/): 0 none
(def-th-array *th-wait-id* (unsigned-byte 32) 64)
(def-th-array *th-exit* (unsigned-byte 32) 64)        ; its exit status
(def-th-array *th-rq* (signed-byte 64) 64)            ; its place in its priority's ready queue
(def-th-array *th-susp* (unsigned-byte 8) 64)         ; 1: suspended
(def-th-array *th-iprio* (unsigned-byte 32) 64)       ; its initial priority
(def-th-array *th-attr* (unsigned-byte 32) 64)
(def-th-array *th-wait-val* (signed-byte 64) 64)      ; what its wait asks for (hle/)
(def-th-array *th-wait-tptr* (unsigned-byte 32) 64)   ; its wait's timeout, in guest memory: 0 none
(def-th-array *th-wait-out* (unsigned-byte 32) 64)    ; where its wait's result goes, in guest memory: 0 none
(def-th-array *th-wait-seq* (unsigned-byte 64) 64)    ; when it began its wait: a FIFO queue's order
(def-th-array *th-wakeups* (unsigned-byte 32) 64)     ; wakeups sent while it was not sleeping
(def-th-array *th-namebuf* (unsigned-byte 8) 2048)    ; its name, 32 bytes a thread
(def-th-array *th-uid* (unsigned-byte 32) 64)
;; the kernel's UIDs: every thread and object takes the next, none taken twice
(declaim (type u32 *uid-next*))
(defparameter *uid-next* #x100001)
(defun uid-new () (setq *uid-next* (+ *uid-next* 2)) *uid-next*)
(declaim (type (signed-byte 64) *rq-back* *rq-front*) (type u64 *wait-seq*))
(defparameter *rq-back* 0)
(defparameter *rq-front* 0)
(defparameter *wait-seq* 0)
;; the saved contexts
(def-th-array *ctx-gpr* (unsigned-byte 64) 2048)      ; 32 a thread
(def-th-array *ctx-fpr* (unsigned-byte 32) 2048)
(def-th-array *ctx-vfr* (unsigned-byte 32) 8192)      ; 128 a thread
(def-th-array *ctx-vfc* (unsigned-byte 32) 1024)      ; 16 a thread
(def-th-array *ctx-misc* (unsigned-byte 64) 512)      ; hi lo pc npc fcr31 llbit slot, 8 a thread

;; the current time: the instructions run and the cycles the kernel's calls took beyond theirs (hle/
;; kcore.lisp HLE-EAT), at the CPU's clock, plus the waits skipped
(declaim (type u64 *time-skipped* *cpu-eaten*))
(defparameter *time-skipped* 0)
(defparameter *cpu-eaten* 0)
(defun now-usec () (+ (floor (+ *cpu-insns* *cpu-eaten*) (floor +cpu-hz+ 1000000)) *time-skipped*))

;; The vblank interrupt, at each multiple of +vblank-usec+: the CPU takes it when its interrupts are
;; enabled (MTIC's, mips-ic), else at the first instruction they are. The kernel's handler runs and
;; returns by ERET, which clears LL's link ([PSPAUTOTESTS] cpu/lsu/llsc: an SC after a few vblanks
;; stores nothing).
(declaim (type u64 *vblank-next*))
(defparameter *vblank-next* +vblank-usec+)
(defun vblank-take ()
  (let ((now (now-usec)))
    (when (and (>= now *vblank-next*) (/= (mips-ic *cpu*) 0))
      ;; the exception empties the pipeline: a BC1 after it sees the last compare's condition
      (setf (mips-llbit *cpu*) 0 (mips-fcch *cpu*) 0)
      (setq *vblank-next* (* (+ (floor now +vblank-usec+) 1) +vblank-usec+))))
  nil)
;; the instructions to run before the next vblank: a few while one waits for the interrupts' enable
(defun vblank-insns ()
  (let ((now (now-usec)))
    (if (>= now *vblank-next*) 64 (* (- *vblank-next* now) (floor +cpu-hz+ 1000000)))))

(defun ctx-save (i)
  (declare (type u32 i))
  (let ((c *cpu*))
    (dotimes (k 32) (setf (aref *ctx-gpr* (+ (* i 32) k)) (aref (mips-gpr c) k)
                          (aref *ctx-fpr* (+ (* i 32) k)) (aref (mips-fpr c) k)))
    (dotimes (k 128) (setf (aref *ctx-vfr* (+ (* i 128) k)) (aref (mips-vfr c) k)))
    (dotimes (k 16) (setf (aref *ctx-vfc* (+ (* i 16) k)) (aref (mips-vfc c) k)))
    (setf (aref *ctx-misc* (* i 8)) (mips-hi c) (aref *ctx-misc* (+ (* i 8) 1)) (mips-lo c)
          (aref *ctx-misc* (+ (* i 8) 2)) (mips-pc c) (aref *ctx-misc* (+ (* i 8) 3)) (mips-npc c)
          (aref *ctx-misc* (+ (* i 8) 4)) (mips-fcr31 c) (aref *ctx-misc* (+ (* i 8) 5)) (mips-llbit c)
          ;; a switch between a taken branch and its delay slot keeps what the slot will do
          (aref *ctx-misc* (+ (* i 8) 6)) (logior (ash (mips-slota c) 8) (mips-slotk c)))
    nil))

(defun ctx-load (i)
  (declare (type u32 i))
  (let ((c *cpu*))
    (dotimes (k 32) (setf (aref (mips-gpr c) k) (aref *ctx-gpr* (+ (* i 32) k))
                          (aref (mips-fpr c) k) (aref *ctx-fpr* (+ (* i 32) k))))
    (dotimes (k 128) (setf (aref (mips-vfr c) k) (aref *ctx-vfr* (+ (* i 128) k))))
    (dotimes (k 16) (setf (aref (mips-vfc c) k) (aref *ctx-vfc* (+ (* i 16) k))))
    (setf (mips-hi c) (aref *ctx-misc* (* i 8)) (mips-lo c) (aref *ctx-misc* (+ (* i 8) 1))
          (mips-pc c) (wrap 32 (aref *ctx-misc* (+ (* i 8) 2))) (mips-npc c) (wrap 32 (aref *ctx-misc* (+ (* i 8) 3)))
          (mips-fcr31 c) (wrap 32 (aref *ctx-misc* (+ (* i 8) 4))) (mips-llbit c) (wrap 8 (aref *ctx-misc* (+ (* i 8) 5)))
          (mips-slotk c) (wrap 8 (aref *ctx-misc* (+ (* i 8) 6))) (mips-slota c) (wrap 32 (ash (aref *ctx-misc* (+ (* i 8) 6)) -8))
          (mips-fcch c) 0
          (mips-nnpc c) (wrap 32 (+ (mips-npc c) 4)) (mips-bd c) 0 (mips-jmp c) 0 (mips-exc c) 0)
    nil))

;; a new thread's context: everything zero but its pc, sp, gp, ra (its return stub), a0 and a1; the
;; VFPU's prefixes none [PPSSPP], its CC 3Fh and its registers a NaN ([PSPAUTOTESTS] cpu/vfpu/vector:
;; a VCMP.T leaves CC bit 3 set, no instruction having written it; cpu/vfpu/vavg: the lanes no
;; instruction wrote print as NaN; *unverified*: the NaN's bits, 7F800001h, the VFPU's own)
(defun ctx-new (i pc sp gp ra a0 a1)
  (declare (type u32 i pc sp gp ra a0 a1))
  (dotimes (k 32) (setf (aref *ctx-gpr* (+ (* i 32) k)) 0 (aref *ctx-fpr* (+ (* i 32) k)) 0))
  (dotimes (k 128) (setf (aref *ctx-vfr* (+ (* i 128) k)) #x7F800001))
  (dotimes (k 16) (setf (aref *ctx-vfc* (+ (* i 16) k)) 0))
  (setf (aref *ctx-vfc* (* i 16)) #xE4 (aref *ctx-vfc* (+ (* i 16) 1)) #xE4 (aref *ctx-vfc* (+ (* i 16) 3)) #x3F
        (aref *ctx-vfc* (+ (* i 16) 7)) #x7772CEAB)                 ; REV, a constant (vfpu.lisp)
  (dotimes (k 8) (setf (aref *ctx-misc* (+ (* i 8) k)) 0))
  ;; the kernel starts a thread with FCR31 = 00000E00h: invalid, divide by zero and overflow enabled
  ;; [PSPAUTOTESTS] cpu/fpu/fcr
  (setf (aref *ctx-misc* (+ (* i 8) 4)) #xE00)
  (setf (aref *ctx-gpr* (+ (* i 32) (psp-arg-reg 0))) a0 (aref *ctx-gpr* (+ (* i 32) (psp-arg-reg 1))) a1
        (aref *ctx-gpr* (+ (* i 32) (psp-gp-reg))) gp (aref *ctx-gpr* (+ (* i 32) (psp-sp-reg))) sp
        (aref *ctx-gpr* (+ (* i 32) (psp-link-reg))) ra
        (aref *ctx-misc* (+ (* i 8) 2)) pc (aref *ctx-misc* (+ (* i 8) 3)) (wrap 32 (+ pc 4)))
  nil)

;; the ready thread to run: the highest priority (lowest number), the first of its priority's queue;
;; -1 when none is ready
(defun th-pick ()
  (let ((best -1))
    (declare (type (signed-byte 32) best))
    (dotimes (i +max-threads+)
      (when (and (= (aref *th-state* i) +th-ready+) (= (aref *th-susp* i) 0)
                 (or (< best 0) (< (aref *th-prio* i) (aref *th-prio* best))
                     (and (= (aref *th-prio* i) (aref *th-prio* best)) (< (aref *th-rq* i) (aref *th-rq* best)))))
        (setq best i)))
    best))

;; thread I ready, at the back of its priority's queue (FRONT 1: at its front)
(defun th-ready (i front)
  (declare (type u32 i front))
  (if (= front 1)
      (setq *rq-front* (- *rq-front* 1))
      (setq *rq-back* (+ *rq-back* 1)))
  (setf (aref *th-state* i) +th-ready+ (aref *th-rq* i) (if (= front 1) *rq-front* *rq-back*))
  nil)

;; a timed wait's end (hle/ defines it again: its result by what the thread waits for)
(declaim (notinline th-timeout))
(defun th-timeout (i)
  (declare (type u32 i))
  (setf (aref *th-wake* i) 0 (aref *th-wait* i) 0 (aref *ctx-gpr* (+ (* i 32) (psp-res-reg))) 0)
  (th-ready i 0)
  nil)

;; end the timed waits that are due, the earliest first
(defun th-wake-due ()
  (let ((t0 (now-usec)))
    (loop
      (let ((n -1))
        (declare (type (signed-byte 32) n))
        (dotimes (i +max-threads+)
          (when (and (= (aref *th-state* i) +th-waiting+) (/= (aref *th-wake* i) 0) (<= (aref *th-wake* i) t0)
                     (or (< n 0) (< (aref *th-wake* i) (aref *th-wake* n))))
            (setq n i)))
        (when (< n 0) (return))
        (th-timeout n))))
  nil)

;; switch to the thread the scheduler picks (the current one's context saved first by the caller's
;; TH-SAVE-CURRENT); when none is ready, skip the time to the first timed wake; when there is none,
;; every thread waits for ever: the run stops, saying so
(defun th-schedule ()
  (th-wake-due)
  (let ((n (th-pick)))
    (declare (type (signed-byte 32) n))
    (when (< n 0)
      (let ((first 0))
        (declare (type u64 first))
        (dotimes (i +max-threads+)
          (when (and (= (aref *th-state* i) +th-waiting+) (/= (aref *th-wake* i) 0)
                     (or (= first 0) (< (aref *th-wake* i) first)))
            (setq first (aref *th-wake* i))))
        (if (= first 0)
            (progn (say 0 "psp: every thread waits and none has a time to wake: the run stops")
                   (setq *cpu-stopped* 1))
            (progn (setq *time-skipped* (+ *time-skipped* (- first (now-usec))))
                   (th-wake-due)
                   (setq n (th-pick))))))
    ;; the caller saved the running thread's context: the one picked is loaded, itself too
    (when (>= n 0)
      (setq *th-cur* n)
      (ctx-load n)))
  nil)

;; the current thread's context kept, its pc past the syscall it is in
(defun th-save-current () (ctx-save *th-cur*))

;; the HLE's hooks (hle/ defines them again): a call by import index, the run's ticks, the summary
(declaim (notinline hle-call hle-tick))
(defun hle-call (index)
  (declare (type u32 index))
  (say 0 "psp: import " (udec index) " called with no HLE in the build")
  (setq *cpu-stopped* 1)
  nil)
(defun hle-tick () nil)

;; the run's last line for an exception E at PC (a bus error's address A)
(defun say-fault (e pc a)
  (declare (type u8 e) (type u32 pc a))
  (case e
    (1 (say 0 "psp: a reserved instruction " (hex (mips-bus-read32 pc) 8) " at pc " (hex pc 8)
            " (thread " (udec *th-cur*) ")"))
    (3 (say 0 "psp: a breakpoint at pc " (hex pc 8) " (thread " (udec *th-cur*) ")"))
    (4 (say 0 "psp: an overflow at pc " (hex pc 8) " (thread " (udec *th-cur*) ")"))
    (5 (say 0 "psp: an address error (a load or fetch) at pc " (hex pc 8) " (thread " (udec *th-cur*) ")"))
    (6 (say 0 "psp: an address error (a store) at pc " (hex pc 8) " (thread " (udec *th-cur*) ")"))
    (10 (say 0 "psp: a bus error fetching " (hex a 8) " (thread " (udec *th-cur*) ")"))
    (11 (say 0 "psp: a bus error at address " (hex a 8) ", pc " (hex pc 8) " (thread " (udec *th-cur*) ")"))
    (17 (say 0 "psp: a floating-point exception at pc " (hex pc 8) " (thread " (udec *th-cur*) ")"))
    (18 (say 0 "psp: an instruction xspe refuses (why " (udec (mips-why *cpu*)) "), " (hex (mips-bus-read32 pc) 8)
             " at pc " (hex pc 8) " (thread " (udec *th-cur*) ")"))
    (t (say 0 "psp: exception " (udec e) " at pc " (hex pc 8) " (thread " (udec *th-cur*) ")")))
  nil)

;; the CPU past the syscall it raised: pc to npc (the stub's return when the syscall was in jr's slot)
(defun cpu-skip-syscall ()
  (let ((c *cpu*))
    (setf (mips-pc c) (mips-npc c) (mips-npc c) (wrap 32 (+ (mips-npc c) 4)) (mips-nnpc c) (wrap 32 (+ (mips-npc c) 4))
          (mips-bd c) 0 (mips-jmp c) 0 (mips-exc c) 0)
    nil))

;; The instructions at the pc, at most MAX, until one raises an exception -> how many ran (the one that raised
;; among them). The interpreter steps them; the recompiler (src/rec/psp.lisp, loaded after this) redefines it to
;; run blocks.
(declaim (notinline cpu-steps))
(defun cpu-steps (cpu max)
  (declare (type mips cpu) (type u32 max))
  (allegrex-run cpu #xFFFFFFFF max))

;; run up to MAX instructions -> +cpu-go+, or +cpu-stop+ once the run ended (an exit, a fault)
(defun cpu-run (max)
  (declare (type u32 max))
  (let ((left max))
    (declare (type u32 left))
    (loop
      (when (or (= *cpu-stopped* 1) (= left 0)) (return))
      (vblank-take)
      (let* ((c *cpu*) (n (cpu-steps c (min left (vblank-insns)))))
        (setq *cpu-insns* (+ *cpu-insns* n) left (- left (min left n)))
        (when (/= (mips-exc c) 0)
          (if (= (mips-exc c) +exc-syscall+)
              (let* ((w (mips-bus-read32 (mips-pc c))) (code (ldb (byte 20 6) w)))
                ;; an exception clears LL's link: an SC after a system call stores nothing
                ;; [PSPAUTOTESTS] cpu/lsu/llsc
                (setf (mips-llbit c) 0)
                (cpu-skip-syscall)
                (hle-call code))
              (progn
                (say-fault (mips-exc c) (mips-pc c) *bus-fault-addr*)
                (setq *cpu-stopped* 1 *cpu-faulted* 1)))))))
  (if (= *cpu-stopped* 1) +cpu-stop+ +cpu-go+))
