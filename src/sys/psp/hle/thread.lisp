;;;; thread.lisp - the kernel's threads, high-level: ThreadManForUser's thread functions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ThreadManForUser's threads on cpu.lisp's scheduler and kcore.lisp's
;;;; waits, with the console's checks and errors ([PPSSPP] sceKernelThread.cpp,
;;;; read for facts; [PSPAUTOTESTS] threads/threads): a thread is created
;;;; dormant with its stack (from the top of the user partition, filled with
;;;; FFh unless its attributes say not to), its name kept (31 bytes), and
;;;; started with its argument block copied to its stack's top (a0 its size, a1
;;;; its address) and 64 bytes below it; it ends when it returns (ra the
;;;; thread-return stub, v0 its exit status), exits or is terminated, dormant
;;;; again, its exit status what waits for its end returns (DORMANT's until it
;;;; first starts, NOT_DORMANT's while it runs). The top 256 bytes of its stack
;;;; are the kernel's (k0 points there: its UID at C0h, the stack's bottom at
;;;; C8h, FFFFFFFFh at F8h and FCh), its argument block below them; its UID is
;;;; also at its stack's bottom [PPSSPP] PSPThread::FillStack. UIDs are never
;;;; taken twice (cpu.lisp UID-NEW). The program's first thread runs its entry
;;;; (module_start of a PRX, _start of an ELF) at priority 32 with a 256 KiB
;;;; stack.

(in-package :sys.psp)

;; SceKernelThreadInfo's size [PSPSDK] pspthreadman.h, and from SDK 2.60 on [PPSSPP]
(defconstant +thread-info-size+ 104)
(defconstant +thread-info-size-260+ 108)
;; the attributes a user thread may give, those removed, the user one [PPSSPP] sceKernelThread.h
(defconstant +th-attr-user-mask+ #xF8F060FF)
(defconstant +th-attr-user-erase+ #x78800000)
(defconstant +th-attr-kernel+ #x1000)
(defconstant +th-attr-user+ #x80000000)
(defconstant +th-attr-no-fillstack+ #x100000)

(defun th-slot (uid)
  "the slot of thread UID, or -1"
  (declare (type u32 uid))
  (let ((n -1))
    (declare (type (signed-byte 32) n))
    (dotimes (i +max-threads+)
      (when (and (/= (aref *th-state* i) +th-free+) (= (aref *th-uid* i) uid)) (setq n i)))
    n))

(defun th-free-slot ()
  (let ((n -1))
    (dotimes (i +max-threads+) (when (and (< n 0) (= (aref *th-state* i) +th-free+)) (setq n i)))
    n))

;; the status SceKernelThreadInfo gives thread I: running 1, ready 2, waiting 4, suspended 8 (12 with a
;; wait), dormant 16
(defun th-status (i)
  (declare (type u32 i))
  (let ((st (aref *th-state* i)) (susp (aref *th-susp* i)))
    (cond ((= st +th-dormant+) 16)
          ((= susp 1) (if (= st +th-waiting+) 12 8))
          ((= st +th-waiting+) 4)
          ((= i *th-cur*) 1)
          (t 2))))

;; a new dormant thread: NAME (a guest string, 31 bytes kept), entry, priority, stack size and
;; attributes -> its UID, or an error
(defun th-create (name entry prio stack-size attr)
  (declare (type u32 name entry prio stack-size attr))
  (let ((i (th-free-slot)) (a (logand name #x1FFFFFFF)))
    (if (< i 0)
        +sce-error-no-memory+
        (let* ((size (logand (+ stack-size 255) #xFFFFFF00)) (base (user-alloc size 0)))
          (if (= base 0)
              +sce-error-no-memory+
              (let ((n (cstr-len a 31)))
                (dotimes (k 32) (setf (aref *th-namebuf* (+ (* i 32) k)) (if (< k n) (mem-read 8 (+ a k)) 0)))
                (setf (aref *th-state* i) +th-dormant+ (aref *th-prio* i) prio (aref *th-iprio* i) prio
                      (aref *th-entry* i) entry (aref *th-attr* i) attr (aref *th-susp* i) 0
                      (aref *th-stack* i) (+ base size) (aref *th-stack-size* i) size (aref *th-name* i) name
                      (aref *th-gp* i) *mod-gp* (aref *th-wake* i) 0 (aref *th-wait* i) +wt-none+
                      (aref *th-wait-id* i) 0 (aref *th-wakeups* i) 0 (aref *th-uid* i) (uid-new)
                      (aref *th-exit* i) +sce-error-dormant+)
                (when (= (logand attr +th-attr-no-fillstack+) 0)
                  (dotimes (k (floor size 4)) (hle-write 32 (+ base (* 4 k)) #xFFFFFFFF :le)))
                (aref *th-uid* i)))))))

;; start slot I: the kernel's 256 bytes at its stack's top, its argument block (LEN bytes at P) below
;; them, ready; RA its return. A priority better than the starting thread's goes back to its first
;; [PPSSPP] __KernelResetThread.
(defun th-start (i len p ra)
  (declare (type u32 i len p ra))
  (let* ((k0 (- (aref *th-stack* i) 256)) (bottom (- (aref *th-stack* i) (aref *th-stack-size* i)))
         (n (if (and (> len 0) (/= p 0)) (logand (+ len 15) #xFFFFFFF0) 0)) (args (- k0 n)))
    (guest-zero k0 256)
    (put32 (+ k0 #xC0) (aref *th-uid* i)) (put32 (+ k0 #xC8) bottom)
    (put32 (+ k0 #xF8) #xFFFFFFFF) (put32 (+ k0 #xFC) #xFFFFFFFF) (put32 bottom (aref *th-uid* i))
    (when (> n 0) (guest-move args (logand p #x1FFFFFFF) len))
    (ctx-new i (aref *th-entry* i) (- args 64) (aref *th-gp* i) ra (if (> n 0) len 0) (if (> n 0) args 0))
    (setf (aref *ctx-gpr* (+ (* i 32) 26)) k0)
    (when (< (aref *th-prio* i) (aref *th-prio* *th-cur*)) (setf (aref *th-prio* i) (aref *th-iprio* i)))
    (setf (aref *th-wakeups* i) 0 (aref *th-susp* i) 0 (aref *th-exit* i) +sce-error-not-dormant+)
    (th-ready i 0)
    nil))

;; the program's first thread: its entry with ARGV (the program's path, LEN bytes at PATH) as its
;; argument block, on the machine's start
(defun hle-start (path len)
  (declare (type u32 path len))
  (mb-init (logand (+ *mod-end* 255) #xFFFFFF00) +ram-end+)
  (let ((uid (th-create (stage-string "user_main") *mod-entry* 32 #x40000 (logior +th-attr-user+ #x40FF))))
    (if (>= uid #x80000000)
        (progn (say 0 "psp: no memory for the first thread") (setq *cpu-stopped* 1))
        (let ((i (th-slot uid)))
          (th-start i (1+ len) path (+ +stub-base+ 8))
          (setq *th-cur* i)
          (ctx-load i)
          ;; a user program runs with the CPU's interrupts enabled
          (setf (mips-ic *cpu*) 1))))
  nil)

;; slot I deleted: free, its stack given back
(defun th-forget (i)
  (declare (type u32 i))
  (setf (aref *th-state* i) +th-free+)
  (user-free (- (aref *th-stack* i) (aref *th-stack-size* i)))
  nil)

;; slot I stops with STATUS: dormant, its waiters let go with STATUS, its priority its first
(defun th-stop (i status)
  (declare (type u32 i status))
  (setf (aref *th-state* i) +th-dormant+ (aref *th-exit* i) status (aref *th-wait* i) +wt-none+
        (aref *th-wake* i) 0 (aref *th-susp* i) 0 (aref *th-prio* i) (aref *th-iprio* i))
  (kcore-release-all +wt-threadend+ (aref *th-uid* i) status)
  (mutex-thread-end (aref *th-uid* i))
  (tls-thread-end (aref *th-uid* i))
  nil)

;; the current thread ends with STATUS (FREE 1: deleted too), another scheduled
(defun th-end (status free)
  (declare (type u32 status free))
  (let ((me *th-cur*))
    (th-stop me status)
    (when (= free 1) (th-forget me))
    (setq *hle-switched* 1 *hle-resched* 0)
    (th-schedule)
    nil))

;; a negative exit status is kept as SCE_KERNEL_ERROR_ILLEGAL_ARGUMENT [PPSSPP] ([PSPAUTOTESTS]
;; threads/returnstatus)
(defun th-exit-status (s) (declare (type u32 s)) (if (>= s #x80000000) +sce-error-illegal-argument+ s))
;; the special stubs (cpu.lisp): a thread returned (v0 its status); module_start returned
;; a thread's end takes 3300 cycles [PPSSPP] THREAD_EXIT_CYCLES
(defconstant +th-exit-cycles+ 3300)
(defun thread-return () (hle-eat +th-exit-cycles+) (th-end (th-exit-status (wrap 32 (aref (mips-gpr *cpu*) (psp-res-reg)))) 0))
(defun start-return () (th-end (th-exit-status (wrap 32 (aref (mips-gpr *cpu*) (psp-res-reg)))) 0))

;; a user thread's priority: 8 to 119
(defmacro th-prio-ok (p) `(and (>= ,p 8) (<= ,p #x77)))

;;; ---- ThreadManForUser: creating, starting, ending ---------------------------------------

(defphle #x446D8DE6 "sceKernelCreateThread" (name entry prio stack attr opt)
  (cond ((= name 0) +sce-error-error+)
        ((< stack #x200) +sce-error-illegal-stack-size+)
        ((not (th-prio-ok prio)) +sce-error-illegal-priority+)
        ((/= (logand attr (wrap 32 (lognot +th-attr-user-mask+))) 0) +sce-error-illegal-attr+)
        ;; a user thread's attributes carry FFh, the UID's user permissions ([PSPAUTOTESTS]
        ;; threads/threads/create: attribute 0 reads back 800000FFh)
        (t (let* ((a (logand attr (wrap 32 (lognot +th-attr-user-erase+))))
                  (r (th-create name entry prio stack
                                (if (= (logand a +th-attr-kernel+) 0) (logior a +th-attr-user+ #xFF) a))))
             ;; about 150 us, and a cycle a byte of the stack it fills [PPSSPP] __KernelCreateThread
             (when (< r #x80000000)
               (hle-eat (+ 32000 (if (= (logand attr +th-attr-no-fillstack+) 0) (- stack (floor stack 64)) 0))))
             r))))
(defphle #xF475845D "sceKernelStartThread" (uid len p)
  (let ((i (th-slot uid)))
    (cond ((= uid 0) +sce-error-illegal-thid+)
          ((or (>= len #x80000000) (/= (logand p #x80000000) 0)) +sce-error-illegal-addr+)
          ((< i 0) +sce-error-unknown-thid+)
          ((/= (aref *th-state* i) +th-dormant+) +sce-error-not-dormant+)
          ;; 3400 cycles; 2000 more when the thread started outranks its starter and runs [PPSSPP]
          ;; __KernelStartThreadValidate, __KernelStartThread
          (t (hle-eat (if (and (< (aref *th-prio* i) (aref *th-prio* *th-cur*)) (= (mips-ic *cpu*) 1)) 5400 3400))
             (th-start i len p +stub-base+) (setq *hle-resched* 1) 0))))
(defphle #xAA73C935 "sceKernelExitThread" (status)
  (hle-eat +th-exit-cycles+) (th-end (th-exit-status status) 0) 0)
(defphle #x809CE29B "sceKernelExitDeleteThread" (status) (hle-eat +th-exit-cycles+) (th-end status 1) 0)
(defphle #x9FA03CD3 "sceKernelDeleteThread" (uid)
  (let ((i (th-slot uid)))
    (cond ((or (= uid 0) (= i *th-cur*)) +sce-error-not-dormant+)
          ((< i 0) +sce-error-unknown-thid+)
          ((/= (aref *th-state* i) +th-dormant+) +sce-error-not-dormant+)
          ;; 50 to 100 us whatever the stack's size [PPSSPP] sceKernelDeleteThread
          (t (hle-eat 15000) (th-forget i) 0))))
(defphle #x616403BA "sceKernelTerminateThread" (uid)
  (let ((i (th-slot uid)))
    (cond ((or (= uid 0) (= i *th-cur*)) +sce-error-illegal-thid+)
          ((< i 0) +sce-error-unknown-thid+)
          ((= (aref *th-state* i) +th-dormant+) +sce-error-dormant+)
          (t (th-stop i +sce-error-thread-terminated+) 0))))
(defphle #x383F7BCC "sceKernelTerminateDeleteThread" (uid)
  (let ((i (th-slot uid)))
    (cond ((or (= uid 0) (= i *th-cur*)) +sce-error-illegal-thid+)
          ((< i 0) +sce-error-unknown-thid+)
          (t (unless (= (aref *th-state* i) +th-dormant+) (th-stop i +sce-error-thread-terminated+))
             (th-forget i)
             0))))

;;; ---- waiting: delays, sleep and wakeups, a thread's end ------------------------------------

;; a delay of USEC: 210 us below 200, else USEC plus 10 [PPSSPP] __KernelDelayThreadUs
(defun th-delay (usec)
  (declare (type u32 usec))
  (hle-eat 2000)                        ; [PPSSPP] sceKernelDelayThread
  (kcore-wait-until +wt-delay+ (aref *th-uid* *th-cur*) (+ (now-usec) (if (< usec 200) 210 (+ usec 10)))))
(defphle #xCEADEB47 "sceKernelDelayThread" (usec) (th-delay usec))
(defphle #x68DA9E36 "sceKernelDelayThreadCB" (usec) (th-delay usec))
;; a sleep takes a wakeup sent before it, else waits for one
(defun th-sleep ()
  (cond ((> *ge-cb-depth* 0) +sce-error-illegal-context+)
        ((> (aref *th-wakeups* *th-cur*) 0)
         (setf (aref *th-wakeups* *th-cur*) (- (aref *th-wakeups* *th-cur*) 1)) 0)
        (t (kcore-wait-until +wt-sleep+ 0 0))))
(defphle #x9ACE131E "sceKernelSleepThread" () (th-sleep))
(defphle #x82826F70 "sceKernelSleepThreadCB" () (th-sleep))
(defphle #xD59EAD2F "sceKernelWakeupThread" (uid)
  (let ((i (th-slot uid)))
    (cond ((= i *th-cur*) +sce-error-illegal-thid+)
          ((< i 0) (if (= uid 0) +sce-error-illegal-thid+ +sce-error-unknown-thid+))
          ((kcore-waits-for i +wt-sleep+ 0) (kcore-resume i 0) 0)
          (t (setf (aref *th-wakeups* i) (+ (aref *th-wakeups* i) 1)) 0))))
(defphle #xFCCFAD26 "sceKernelCancelWakeupThread" (uid)
  (let ((i (if (= uid 0) *th-cur* (th-slot uid))))
    (if (< i 0)
        +sce-error-unknown-thid+
        (let ((n (aref *th-wakeups* i))) (setf (aref *th-wakeups* i) 0) n))))
(defun th-wait-end (uid timeout)
  (declare (type u32 uid timeout))
  (let ((i (th-slot uid)))
    (cond ((> *ge-cb-depth* 0) +sce-error-illegal-context+)
          ((or (= uid 0) (= i *th-cur*)) +sce-error-illegal-thid+)
          ((< i 0) +sce-error-unknown-thid+)
          ((= (aref *th-state* i) +th-dormant+) (aref *th-exit* i))
          (t (kcore-wait +wt-threadend+ uid 0 timeout)))))
(defphle #x278C0DF5 "sceKernelWaitThreadEnd" (uid timeout) (th-wait-end uid timeout))
(defphle #x840E8133 "sceKernelWaitThreadEndCB" (uid timeout) (th-wait-end uid timeout))
(defphle #x3B183E26 "sceKernelGetThreadExitStatus" (uid)
  (hle-eat 330)                         ; [PPSSPP] sceKernelGetThreadExitStatus
  (let ((i (th-slot uid)))
    (cond ((< i 0) +sce-error-unknown-thid+)
          ((= (aref *th-state* i) +th-dormant+) (aref *th-exit* i))
          (t +sce-error-not-dormant+))))
(defphle #x2C34E053 "sceKernelReleaseWaitThread" (uid)
  (let ((i (th-slot uid)))
    (cond ((or (= uid 0) (= i *th-cur*)) +sce-error-illegal-thid+)
          ((< i 0) +sce-error-unknown-thid+)
          ((/= (aref *th-state* i) +th-waiting+) +sce-error-not-wait+)
          (t (kcore-resume i +sce-error-release-wait+) 0))))

;;; ---- suspending, priorities, the ready queue ------------------------------------------------

(defphle #x9944F31F "sceKernelSuspendThread" (uid)
  (let ((i (th-slot uid)))
    (cond ((or (= uid 0) (= i *th-cur*)) +sce-error-illegal-thid+)
          ((< i 0) +sce-error-unknown-thid+)
          ((= (aref *th-state* i) +th-dormant+) +sce-error-dormant+)
          ((= (aref *th-susp* i) 1) +sce-error-suspend+)
          (t (setf (aref *th-susp* i) 1) 0))))
(defphle #x75156E8F "sceKernelResumeThread" (uid)
  (let ((i (th-slot uid)))
    (cond ((or (= uid 0) (= i *th-cur*)) +sce-error-illegal-thid+)
          ((< i 0) +sce-error-unknown-thid+)
          ((= (aref *th-susp* i) 0) +sce-error-not-suspend+)
          (t (setf (aref *th-susp* i) 0)
             (when (= (aref *th-state* i) +th-ready+) (th-ready i 0))
             (setq *hle-resched* 1)
             0))))
(defphle #x293B45B8 "sceKernelGetThreadId" () (hle-eat 180) (aref *th-uid* *th-cur*))   ; [PPSSPP]
(defphle #x94AA61EE "sceKernelGetThreadCurrentPriority" () (aref *th-prio* *th-cur*))
(defphle #x71BC9871 "sceKernelChangeThreadPriority" (uid prio)
  (let ((i (if (= uid 0) *th-cur* (th-slot uid))) (p (if (= prio 0) (aref *th-prio* *th-cur*) prio)))
    (cond ((< i 0) +sce-error-unknown-thid+)
          ((= (aref *th-state* i) +th-dormant+) +sce-error-dormant+)
          ((not (th-prio-ok p)) +sce-error-illegal-priority+)
          (t (setf (aref *th-prio* i) p)
             (hle-eat 450)                ; [PPSSPP] sceKernelChangeThreadPriority
             ;; a ready thread, the running one too, goes to the back of its new priority's queue
             ;; [PPSSPP] KernelChangeThreadPriority
             (when (= (aref *th-state* i) +th-ready+)
               (if (= i *th-cur*) (kcore-yield) (progn (th-ready i 0) (setq *hle-resched* 1))))
             0))))
;; the running thread yields to the others of its priority (0: its own); for another priority, the
;; first of its queue goes to its back [PPSSPP] KernelRotateThreadReadyQueue
(defphle #x912354A7 "sceKernelRotateThreadReadyQueue" (prio)
  (let ((p (if (= prio 0) (aref *th-prio* *th-cur*) prio)))
    (if (not (th-prio-ok p))
        +sce-error-illegal-priority+
        (progn
          (hle-eat 250)                 ; [PPSSPP] sceKernelRotateThreadReadyQueue
          (if (= p (aref *th-prio* *th-cur*))
              (let ((other 0))
                (dotimes (i +max-threads+)
                  (when (and (/= i *th-cur*) (= (aref *th-state* i) +th-ready+) (= (aref *th-susp* i) 0)
                             (= (aref *th-prio* i) p))
                    (setq other 1)))
                (when (= other 1)
                  (setf (aref (mips-gpr *cpu*) (psp-res-reg)) 0)
                  (th-save-current)
                  (th-ready *th-cur* 0)
                  (setq *hle-switched* 1)
                  (th-schedule)))
              (let ((n -1))
                (declare (type (signed-byte 32) n))
                (dotimes (i +max-threads+)
                  (when (and (= (aref *th-state* i) +th-ready+) (= (aref *th-prio* i) p)
                             (or (< n 0) (< (aref *th-rq* i) (aref *th-rq* n))))
                    (setq n i)))
                (when (>= n 0) (th-ready n 0))))
          0))))

;;; ---- a thread's status ([PSPSDK] SceKernelThreadInfo) -----------------------------------------

;; SceKernelThreadInfo of slot I at P, SIZE bytes of it at most (its size field the struct's)
(defun th-info (i p size)
  (declare (type u32 i p size))
  (let ((q (stage-alloc +thread-info-size-260+)))
    (guest-zero q +thread-info-size-260+)
    (put32 q +thread-info-size+)
    (dotimes (k 32) (hle-write 8 (+ q 4 k) (aref *th-namebuf* (+ (* i 32) k))))
    (put32 (+ q 36) (aref *th-attr* i)) (put32 (+ q 40) (th-status i)) (put32 (+ q 44) (aref *th-entry* i))
    (put32 (+ q 48) (- (aref *th-stack* i) (aref *th-stack-size* i))) (put32 (+ q 52) (aref *th-stack-size* i))
    (put32 (+ q 56) (aref *th-gp* i)) (put32 (+ q 60) (aref *th-iprio* i)) (put32 (+ q 64) (aref *th-prio* i))
    (when (= (aref *th-state* i) +th-waiting+)
      (put32 (+ q 68) (aref *th-wait* i)) (put32 (+ q 72) (aref *th-wait-id* i)))
    (put32 (+ q 76) (aref *th-wakeups* i)) (put32 (+ q 80) (aref *th-exit* i))
    (guest-move p q (min size +thread-info-size+))
    nil))
(defphle #x17C1684E "sceKernelReferThreadStatus" (uid info)
  (let ((i (if (= uid 0) *th-cur* (th-slot uid))) (p (logand info #x1FFFFFFF)))
    ;; 700 cycles for an unknown thread, else 1400, and a reschedule [PPSSPP] sceKernelReferThreadStatus
    (setq *hle-resched* 1)
    (if (< i 0)
        (progn (hle-eat 700) +sce-error-unknown-thid+)
;; SDK versions to 2.60 (sceKernelGetCompiledSdkVersion's 0 here) take 104 bytes at most [PPSSPP]
        (let ((size (mem-read 32 p :le)))
          (when (> size 0) (th-info i p size))
          (hle-eat 1400)
          0))))

;;; ---- the system's time -----------------------------------------------------------------------

(defphle #x369ED59D "sceKernelGetSystemTimeLow" () (wrap 32 (now-usec)))
(defphle #x82BC5777 "sceKernelGetSystemTimeWide" () (phle-result64 (now-usec)))
(defphle #xDB738F35 "sceKernelGetSystemTime" (p)
  (let ((t0 (now-usec)) (a (logand p #x1FFFFFFF)))
    (put32 a (wrap 32 t0)) (put32 (+ a 4) (wrap 32 (ash t0 -32))) 0))
;; callbacks are not described yet: a UID no thread is notified on
(defphle #xE81CAF8F "sceKernelCreateCallback" (name func arg) #x200)


;;; ---- the kernel's UIDs and a thread's stack ---------------------------------------------------

;; a UID's type (SceKernelIdListType: a thread 1, the objects' kcore.lisp's), else ILLEGAL_ARGUMENT
(defphle #x57CF62DD "sceKernelGetThreadmanIdType" (uid)
  (if (>= (th-slot uid) 0)
      1
      (let ((n -1))
        (declare (type (signed-byte 32) n))
        (dotimes (k +ko-max+) (when (and (/= (aref *ko-type* k) 0) (= (aref *ko-uid* k) uid)) (setq n k)))
        (if (< n 0) +sce-error-illegal-argument+ (aref *ko-type* n)))))
;; the UIDs of TYPE (1 to 14: an object type, 1 the threads; 40h sleeping, 41h delayed, 42h suspended,
;; 43h dormant threads), SIZE at most at BUF, how many there are at COUNTP -> how many written
;; [PPSSPP] sceKernelGetThreadmanIdList
(defun th-listed (i type)
  (declare (type u32 i type))
  (case type
    (1 1)
    (#x40 (if (kcore-waits-for i +wt-sleep+ 0) 1 0))
    (#x41 (if (kcore-waits-for i +wt-delay+ (aref *th-uid* i)) 1 0))
    (#x42 (aref *th-susp* i))
    (t (if (= (aref *th-state* i) +th-dormant+) 1 0))))
(defphle #x94416130 "sceKernelGetThreadmanIdList" (type buf size countp)
  (cond ((>= size #x8000000) +sce-error-illegal-addr+)
        ((not (or (and (>= type 1) (<= type 14)) (and (>= type #x40) (<= type #x43)))) +sce-error-illegal-type+)
        (t (let ((total 0) (b (logand buf #x1FFFFFFF)))
             (if (or (= type 1) (>= type #x40))
                 (dotimes (i +max-threads+)
                   (when (and (/= (aref *th-state* i) +th-free+) (= (th-listed i type) 1))
                     (when (< total size) (put32 (+ b (* 4 total)) (aref *th-uid* i)))
                     (setq total (1+ total))))
                 (dotimes (k +ko-max+)
                   (when (= (aref *ko-type* k) type)
                     (when (< total size) (put32 (+ b (* 4 total)) (aref *ko-uid* k)))
                     (setq total (1+ total)))))
             (when (/= countp 0) (put32 (logand countp #x1FFFFFFF) total))
             (min total size)))))
;; the bytes of FFh after the stack's first 16 (its UID there), a multiple of 4 [PPSSPP]
(defphle #xD13BDE95 "sceKernelGetThreadStackFreeSize" (uid)
  (let ((i (if (= uid 0) *th-cur* (th-slot uid))))
    (if (< i 0)
        +sce-error-unknown-thid+
        (let ((bottom (- (aref *th-stack* i) (aref *th-stack-size* i))) (n 0) (go 1))
          (loop for off from 16 below (aref *th-stack-size* i)
                while (= go 1)
                do (if (= (mem-read 8 (+ bottom off)) #xFF) (setq n (1+ n)) (setq go 0)))
          (logand n #xFFFFFFFC)))))
