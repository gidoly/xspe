;;;; thread.lisp - the console's guest threads on the thread machinery (src/core/sched): their x86-64 states, the policy.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest thread is a slot of the machinery's table (src/core/sched/table.lisp); slot 0 is the main thread. The
;;;; running thread's x86-64 state is *CPU* (every HLE function and the interpreter read it), and it is the only
;;;; one there: the other threads' states are saved in arrays by slot (*XT-GPR*, *XT-XMM*, *XT-YMMH*, *XT-MISC*).
;;;; XT-LOAD copies a slot's state into *CPU* and XT-SAVE copies it back. Every hook that runs a thread loads it
;;;; first and saves it last (ctil refuses to replace the *CPU* global at run time, so the state is copied, not
;;;; swapped). Beside the states, by slot: the entry and argument, the stack top, the TEB, the id, whether a handle
;;;; names the thread (*XT-HELD*), the exit code, whether the thread has exited, whether a call blocked and waits for
;;;; its return (*XT-PENDING*), and whether its last run faulted.
;;;;
;;;; The machinery runs a slice (sched-slice): OS-STEP runs the thread's x86 code up to a call (its RIP in the
;;;; thunks: an HLE function, or the thread exit thunk), and OS-CALL runs that call. A call that blocks (its body
;;;; calls SCHED-BLOCK) leaves the thread at the call: OS-SET-RESULT puts the wait's result in RAX when the wait ends,
;;;; and the next OS-CALL returns from the call (pops its return address). A call that ends the thread (ExitThread,
;;;; or the entry's return to the thread exit thunk) sets the thread's state, and the slice ends.
;;;;
;;;; The stacks: the main thread's is the layout's (layout.lisp, 8 MiB); thread slot S has a stack of
;;;; +THREAD-STACK-SIZE+ bytes below it. Its TEB and TLS blocks come from the TEB range. Its id is 4 * (slot + 1).
;;;;
;;;; Facts: [MSDOCS-CREATETHREAD], [MSDOCS-EXITTHREAD], [MSDOCS-SLEEP], [MSDOCS-SWITCHTOTHREAD] (the Win32 semantics
;;;; the calls keep), [MSX64ABI] (RSP + 8 a multiple of 16 at the entry, the return address above the home space).
;;;; The TEB offsets (ClientId at 40h and 48h, LastErrorValue at 68h) are the x64 NT TEB's *(unverified: from memory)*.

(in-package :os.xbox)

(defconstant +thread-stack-size+ #x40000)
(defconstant +thread-limit+ 96)                  ; the live threads at most (approximate: a Switch 1 limit, not measured here)
(defconstant +main-stack-bottom+ (- +stack-end+ +main-stack-size+))
(defconstant +teb-end+ #x22100000)               ; the TEB range's end (layout.lisp): the loader's data after it
(defconstant +thread-exit-thunk+ (+ +thunk-base+ +thunk-size+ -48))  ; a thread's entry returns here: it exits
(defconstant +xwait-sleep+ 1)                    ; the wait kind of a Sleep (nonzero: WAIT-NONE is 0)
(defconstant +wait-timeout+ #x102)               ; WAIT_TIMEOUT: a wait ended by its deadline
(defconstant +error-invalid-handle+ 6)
(defconstant +error-not-enough-memory+ 8)
(defconstant +error-invalid-parameter+ 87)
(defconstant +still-active+ 259)                 ; STILL_ACTIVE: GetExitCodeThread of a running thread
(defconstant +xt-vec+ 32)                        ; the most vector registers (a state's xmm and ymmh arrays: 16, or 32 with AVX-512)

(declaim (type (simple-array (unsigned-byte 64) (4096)) *xt-gpr*)
         (type (simple-array (unsigned-byte 128) (8192)) *xt-xmm* *xt-ymmh*)
         (type (simple-array (unsigned-byte 64) (2048)) *xt-misc*)
         (type (simple-array (unsigned-byte 64) (256)) *xt-entry* *xt-arg* *xt-stack* *xt-teb*)
         (type (simple-array (unsigned-byte 32) (256)) *xt-id* *xt-exit*)
         (type (simple-array (unsigned-byte 8) (256)) *xt-held* *xt-pending* *xt-fault* *xt-exited*))
;; a slot's saved state: 16 registers (*XT-GPR*), +XT-VEC+ xmm and ymmh (*XT-XMM*, *XT-YMMH*), and in *XT-MISC* (8 a
;; slot) RIP, RFLAGS, MXCSR, the fault, FSBASE, GSBASE, two spare
(defparameter *xt-gpr* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *xt-xmm* (make-array 8192 :element-type '(unsigned-byte 128) :initial-element 0))
(defparameter *xt-ymmh* (make-array 8192 :element-type '(unsigned-byte 128) :initial-element 0))
(defparameter *xt-misc* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *xt-entry* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *xt-arg* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *xt-stack* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *xt-teb* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *xt-id* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *xt-exit* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *xt-held* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *xt-pending* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *xt-fault* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *xt-exited* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))

(defmacro xt-misc (slot k) `(aref *xt-misc* (+ (* ,slot 8) ,k)))
(defconstant +xm-rip+ 0)
(defconstant +xm-rflags+ 1)
(defconstant +xm-mxcsr+ 2)
(defconstant +xm-fault+ 3)
(defconstant +xm-fsbase+ 4)
(defconstant +xm-gsbase+ 5)

(defun xt-save (slot)
  "copy *CPU* into SLOT's saved state"
  (declare (type (unsigned-byte 32) slot))
  (let* ((c *cpu*) (g (isa.x86:x86-gprs c)) (x (isa.x86:x86-xmm c)) (y (isa.x86:x86-ymmh c)) (nv (length x)))
    (dotimes (i 16) (setf (aref *xt-gpr* (+ (* slot 16) i)) (aref g i)))
    (dotimes (i nv)
      (setf (aref *xt-xmm* (+ (* slot +xt-vec+) i)) (aref x i)
            (aref *xt-ymmh* (+ (* slot +xt-vec+) i)) (aref y i)))
    (setf (xt-misc slot +xm-rip+) (isa.x86:x86-rip c)
          (xt-misc slot +xm-rflags+) (isa.x86:x86-rflags c)
          (xt-misc slot +xm-mxcsr+) (isa.x86:x86-mxcsr c)
          (xt-misc slot +xm-fault+) (isa.x86:x86-fault c)
          (xt-misc slot +xm-fsbase+) (isa.x86:x86-fsbase c)
          (xt-misc slot +xm-gsbase+) (isa.x86:x86-gsbase c))
    nil))

(defun xt-load (slot)
  "copy SLOT's saved state into *CPU*"
  (declare (type (unsigned-byte 32) slot))
  (let* ((c *cpu*) (g (isa.x86:x86-gprs c)) (x (isa.x86:x86-xmm c)) (y (isa.x86:x86-ymmh c)) (nv (length x)))
    (dotimes (i 16) (setf (aref g i) (aref *xt-gpr* (+ (* slot 16) i))))
    (dotimes (i nv)
      (setf (aref x i) (aref *xt-xmm* (+ (* slot +xt-vec+) i))
            (aref y i) (aref *xt-ymmh* (+ (* slot +xt-vec+) i))))
    (setf (isa.x86:x86-rip c) (xt-misc slot +xm-rip+)
          (isa.x86:x86-rflags c) (xt-misc slot +xm-rflags+)
          (isa.x86:x86-mxcsr c) (xt-misc slot +xm-mxcsr+)
          (isa.x86:x86-fault c) (xt-misc slot +xm-fault+)
          (isa.x86:x86-fsbase c) (xt-misc slot +xm-fsbase+)
          (isa.x86:x86-gsbase c) (xt-misc slot +xm-gsbase+))
    nil))

(defun xt-thunk-p (pc)
  (declare (type (unsigned-byte 64) pc))
  (and (>= pc +thunk-base+) (< pc (+ +thunk-base+ +thunk-size+))))

(defun xt-last-error (code)
  "the running thread's last error (its TEB's LastErrorValue)"
  (declare (type (unsigned-byte 32) code))
  (mem-write 32 (+ (isa.x86:x86-gsbase *cpu*) #x68) code :le)
  nil)

(defun xt-return ()
  "the loaded state returns from its call: RIP from the stack"
  (let* ((g (isa.x86:x86-gprs *cpu*)) (sp (aref g 4)))
    (setf (isa.x86:x86-rip *cpu*) (mem-read 64 sp :le)
          (aref g 4) (wrap 64 (+ sp 8)))
    nil))

(defun xt-reset-state ()
  "the loaded state's registers, flags and MXCSR as at reset (its gs base is kept)"
  (let ((c *cpu*))
    (dotimes (i 16) (setf (aref (isa.x86:x86-gprs c) i) 0))
    (dotimes (i (length (isa.x86:x86-xmm c)))
      (setf (aref (isa.x86:x86-xmm c) i) 0 (aref (isa.x86:x86-ymmh c) i) 0))
    (setf (isa.x86:x86-rflags c) 2 (isa.x86:x86-mxcsr c) #x1F80 (isa.x86:x86-fault c) 0)
    nil))

(defun xt-boot ()
  "a boot: the table and the handles clear; the main thread is slot 0, ready (xbox-start sets its state)"
  (sched-threads-reset)
  (sched-reset)
  (handle-reset)
  (dotimes (i thread-max)
    (setf (aref *xt-held* i) 0 (aref *xt-pending* i) 0 (aref *xt-fault* i) 0 (aref *xt-exited* i) 0
          (aref *xt-exit* i) 0))
  (dotimes (i 256) (setf (aref *xs-wcount* i) 0 (aref *xs-wall* i) 0))
  (dotimes (i 64) (setf (aref *tls-used* i) 0))
  (dotimes (i thread-max) (xs-tls-reset i))
  (setf (aref *thr-state* 0) thread-ready (aref *thr-fresh* 0) 0 (aref *thr-mask* 0) 1
        (aref *xt-id* 0) +main-thread-id+ (aref *xt-teb* 0) +teb-base+)
  (sched-spawn-arm)
  nil)

(defun xbox-run (max)
  "run the threads for at most MAX instructions (sched-loop) -> 1 when the budget ran out, else 0 (the run ended:
   the program exited or faulted, or no thread can run). The main thread's state is *CPU* after it."
  (declare (type (unsigned-byte 64) max))
  (sched-loop max)
  (xt-load 0)
  (if (= *sched-stop* sched-stop-max-steps) 1 0))

;;; ---- the machinery's hooks ----------------------------------------------------------------

(defun os-setup (slot)
  "a thread's first registers: RCX its argument, RSP its stack (the return address the thread exit thunk, RSP + 8
   a multiple of 16 at the entry, the home space above it), RIP its entry"
  (declare (type (unsigned-byte 32) slot))
  (xt-load slot)
  (xt-reset-state)
  (let ((g (isa.x86:x86-gprs *cpu*)))
    (setf (aref g 4) (wrap 64 (- (aref *xt-stack* slot) +x64-home+ 8)))
    (mem-write 64 (aref g 4) +thread-exit-thunk+ :le)
    (setf (aref g 1) (aref *xt-arg* slot)
          (isa.x86:x86-rip *cpu*) (aref *xt-entry* slot)))
  (xt-save slot)
  nil)

(defun os-call-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (xt-thunk-p (xt-misc slot +xm-rip+)))

(defun os-call (slot)
  "the call SLOT stopped at: its HLE body, or the return of a call that blocked, or the thread's exit -> 0, or the
   SCHED-STOP- code that ends the run"
  (declare (type (unsigned-byte 32) slot))
  (xt-load slot)
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (cond ((= (aref *xt-pending* slot) 1)
           (setf (aref *xt-pending* slot) 0)
           (xt-return))
          ((= (isa.x86:x86-rip *cpu*) +thread-exit-thunk+)
           (xt-exit slot (wrap 32 (aref (isa.x86:x86-gprs *cpu*) 0))))
          (t
           (setq *cpu-rip-set* 0)
           (thunk-call (isa.x86:x86-rip *cpu*))
           (setq r (xt-after slot))))
    (xt-save slot)
    r))

(defun xt-after (slot)
  "after a call's body: a wait it began (its return waits), the thread's end, the process's end, else the return"
  (declare (type (unsigned-byte 32) slot))
  (let ((st (aref *thr-state* slot)))
    (cond ((= st thread-waiting)
           (setf (aref *xt-pending* slot) 1)
           (setq *cpu-rip-set* 0)
           0)
          ((or (= st thread-zombie) (= st thread-free))
           (setq *cpu-rip-set* 0)
           0)
          ((= *cpu-stopped* 1) sched-stop-exit)
          ((= *cpu-rip-set* 1) (setq *cpu-rip-set* 0) 0)
          (t (xt-return) 0))))

(defun os-step (slot max)
  "run SLOT's x86 code up to a call or MAX instructions -> how many (a fault ends the slice: OS-FAULT-P)"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max))
  (let ((n 0))
    (declare (type (unsigned-byte 64) n))
    (xt-load slot)
    (loop while (< n max)
          do (when (xt-thunk-p (isa.x86:x86-rip *cpu*)) (return))
             (let ((s (isa.x86:x86-step *cpu*)))
               (setq n (+ n 1))
               (unless (= s isa.x86:+x86-ok+)
                 (say-stop s)
                 (setf (aref *xt-fault* slot) 1)
                 (return))))
    (xt-save slot)
    (setq *cpu-insns* (+ *cpu-insns* n))
    n))

(defun os-fault-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (= (aref *xt-fault* slot) 1))

(defun os-set-result (slot result)
  "a wait ends with RESULT in RAX (of the saved state), unless it is a Sleep (which returns nothing)"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) result))
  (unless (= (aref *thr-wait* slot) +xwait-sleep+)
    (setf (aref *xt-gpr* (* slot 16)) result))
  nil)

(defun os-timeout (slot)
  "a wait's deadline passed: a Sleep ends with 0, another wait with WAIT_TIMEOUT"
  (declare (type (unsigned-byte 32) slot))
  (if (= (aref *thr-wait* slot) +xwait-sleep+)
      (sched-wake slot 0)
      (sched-wake slot +wait-timeout+)))

(defun os-pick ()
  "the ready thread that ran least recently (every thread has priority 0 here), or THREAD-MAX"
  (let ((best thread-max))
    (declare (type (unsigned-byte 32) best))
    (dotimes (i thread-max)
      (when (and (= (aref *thr-state* i) thread-ready)
                 (or (= best thread-max) (sched-runs-before i best)))
        (setq best i)))
    best))

;;; ---- the thread's life --------------------------------------------------------------------

(defun xt-free-slot ()
  "a slot for a new thread (1 and up: the main thread is 0): a free one while the live threads are below the
   limit, else THREAD-MAX"
  (let ((live 0) (slot thread-max))
    (declare (type (unsigned-byte 32) live slot))
    (dotimes (i thread-max)
      (unless (= (aref *thr-state* i) thread-free) (setq live (+ live 1))))
    (when (< live +thread-limit+)
      (dotimes (i thread-max)
        (when (and (> i 0) (= slot thread-max) (= (aref *thr-state* i) thread-free))
          (setq slot i))))
    slot))

(defun xt-tls-need ()
  "the bytes the TLS blocks of a new thread take: each module with TLS, its template and zero fill, with slack"
  (let ((n 0))
    (declare (type (unsigned-byte 64) n))
    (dotimes (m *mod-count*)
      (when (/= (aref *mod-tls-index* m) #xFFFFFFFF)
        (setq n (+ n (wrap 32 (- (aref *mod-tls-end* m) (aref *mod-tls-start* m))) (aref *mod-tls-zero* m) 32))))
    n))

(defun xt-create (start arg stack flags tid)
  "CreateThread: a thread that runs START(ARG) on its stack. STACK (the requested size) must not exceed the thread's
   stack, which is not a reservation. FLAGS must be 0 (CREATE_SUSPENDED is refused: there is no ResumeThread yet).
   TID, when not 0, gets the id -> the handle, or 0 with the last error."
  (declare (type (unsigned-byte 64) start arg stack tid) (type (unsigned-byte 32) flags))
  (let ((slot (xt-free-slot))
        (teb (logand (+ *tls-next* 15) (lognot 15))))
    (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) teb))
    (cond ((or (= start 0) (/= flags 0)) (xt-last-error +error-invalid-parameter+) 0)
          ((> stack +thread-stack-size+) (xt-last-error +error-not-enough-memory+) 0)
          ((= slot thread-max) (xt-last-error +error-not-enough-memory+) 0)
          ((> (+ teb +teb-size+ (xt-tls-need)) +teb-end+) (xt-last-error +error-not-enough-memory+) 0)
          (t
           (let ((h (handle-new +hk-thread+ slot)))
             (if (= h 0)
                 (progn (xt-last-error +error-not-enough-memory+) 0)
                 (let ((top (- +main-stack-bottom+ (* (- slot 1) +thread-stack-size+)))
                       (id (* 4 (+ slot 1))))
                   (declare (type (unsigned-byte 64) top))
                   (setq *tls-next* (+ teb +teb-size+))
                   (thread-env teb top +thread-stack-size+ id)
                   (setf (xt-misc slot +xm-gsbase+) teb)
                   (xs-tls-reset slot)
                   (setf (aref *xt-entry* slot) start (aref *xt-arg* slot) arg (aref *xt-stack* slot) top
                         (aref *xt-teb* slot) teb (aref *xt-id* slot) id (aref *xt-held* slot) 1
                         (aref *xt-pending* slot) 0 (aref *xt-fault* slot) 0 (aref *xt-exited* slot) 0
                         (aref *xt-exit* slot) 0)
                   (setf (aref *thr-state* slot) thread-ready (aref *thr-fresh* slot) 1
                         (aref *thr-wait* slot) wait-none (aref *thr-prio* slot) 0 (aref *thr-core* slot) 0
                         (aref *thr-mask* slot) 1 (aref *thr-stamp* slot) 0 (aref *thr-mark* slot) 0
                         (aref *thr-wobj* slot) 0 (aref *thr-deadline* slot) no-deadline)
                   (sched-spawn-arm)
                   (when (/= tid 0) (mem-write 32 tid id :le))
                   h)))))))

(defun xt-exit (slot code)
  "SLOT ends with CODE: a zombie while a handle names it, else free; the slice ends"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 32) code))
  (setf (aref *xt-exit* slot) code
        (aref *xt-exited* slot) 1
        (aref *thr-wait* slot) wait-none
        (aref *thr-state* slot) (if (= (aref *xt-held* slot) 1) thread-zombie thread-free))
  (setq *sched-switch* 1)
  (xs-reevaluate)                       ; the thread's handle is signaled: its waiters
  nil)

(defun xt-release (slot)
  "the last handle of SLOT is closed: a zombie thread is freed"
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *xt-held* slot) 0)
  (when (= (aref *thr-state* slot) thread-zombie)
    (setf (aref *thr-state* slot) thread-free))
  nil)

(defun xt-sleep (ms)
  "Sleep: 0 yields to the ready threads, INFINITE (0xFFFFFFFF) waits forever, else the wait of MS milliseconds"
  (declare (type (unsigned-byte 32) ms))
  (let ((slot *thr-current*))
    (cond ((= ms 0) (setq *sched-switch* 1))
          ((= ms #xFFFFFFFF) (sched-block slot +xwait-sleep+ 0 0))
          (t (sched-block slot +xwait-sleep+ 0 (* ms 1000))))
    nil))

(defun xt-yield ()
  "SwitchToThread: another ready thread takes the processor (1, the slice ends), else 0"
  (let ((other 0))
    (declare (type (unsigned-byte 32) other))
    (dotimes (i thread-max)
      (when (and (/= i *thr-current*) (= (aref *thr-state* i) thread-ready))
        (setq other 1)))
    (if (= other 1)
        (progn (setq *sched-switch* 1) 1)
        0)))

(defun xt-exit-code (h ptr)
  "GetExitCodeThread: the code of thread handle H into the DWORD at PTR -> 1, or 0 with the last error"
  (declare (type (unsigned-byte 64) h ptr))
  (cond ((/= (handle-kind h) +hk-thread+) (xt-last-error +error-invalid-handle+) 0)
        ((= ptr 0) (xt-last-error +error-invalid-parameter+) 0)
        (t (let* ((slot (handle-object h))
                  (code (if (= (aref *xt-exited* slot) 1) (aref *xt-exit* slot) +still-active+)))
             (mem-write 32 ptr code :le)
             1))))
