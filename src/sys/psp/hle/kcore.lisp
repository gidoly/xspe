;;;; kcore.lisp - the kernel's waits: a thread waits for an object, a time or a wakeup, and is let go.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A waiting thread keeps what it waits for in its slot (cpu.lisp): the wait's
;;;; type (+wt-...+, the console's numbers as SceKernelThreadInfo.waitType
;;;; gives them [PPSSPP] sceKernelThread.h WaitType), the object's UID, the
;;;; value it asks for, its timeout's guest address and when it began (an
;;;; object's FIFO queue is its waiters by that order). An object keeps no list:
;;;; its waiters are the threads waiting on its UID.
;;;;
;;;; A timeout (the u32 at its address, in microseconds) ends the wait no sooner
;;;; than 205 us plus the kernel's 30 us after it began ([PPSSPP] __KernelWaitTimeoutUs,
;;;; measured by threads/semaphores/wait and threads/fpl/cancel). A short one may end
;;;; it at once, the call's result SCE_KERNEL_ERROR_WAIT_TIMEOUT, the CPU kept and the
;;;; timeout not written: on the console about 85% of the time for 0 us, half the
;;;; time for 1 us, 15% for 2 us, never from 3 us (a message pipe's: always to 2 us)
;;;; ([PPSSPP] __KernelWaitTimesOutAtOnce, measured by [PSPAUTOTESTS]
;;;; threads/scheduling/waittimeouts). An accumulator draws those rates the same way
;;;; in every run (KCORE-CHANCE), so a thread that loops on a 1 us wait still lets the
;;;; others run every other time. When the wait ends by its object, the time left is
;;;; written back; at its timeout, 0, and the result is SCE_KERNEL_ERROR_WAIT_TIMEOUT.
;;;;
;;;; A thread let go is ready at the back of its priority's queue; when it
;;;; outranks the running thread, the running one is put back at its queue's
;;;; front and the other runs when the call returns (KCORE-RESCHED, last.lisp).

(in-package :sys.psp)

(defun put32 (p v) (declare (type u32 p v)) (hle-write 32 p v :le))
;; are the LEN bytes at guest address A memory the bus answers (bus.lisp PSP-MAP), A not 0
(defun guest-range-p (a len)
  (declare (type u32 a len))
  (and (/= a 0) (/= (psp-map a) #xFFFFFFFF) (/= (psp-map (wrap 32 (+ a len -1))) #xFFFFFFFF)))

;;; wait types
(defconstant +wt-none+ 0)
(defconstant +wt-sleep+ 1)
(defconstant +wt-delay+ 2)
(defconstant +wt-sema+ 3)
(defconstant +wt-eventflag+ 4)
(defconstant +wt-mbx+ 5)
(defconstant +wt-vpl+ 6)
(defconstant +wt-fpl+ 7)
(defconstant +wt-msgpipe+ 8)
(defconstant +wt-threadend+ 9)
(defconstant +wt-vblank+ 12)
(defconstant +wt-mutex+ 13)
(defconstant +wt-lwmutex+ 14)
(defconstant +wt-tlspl+ 21)             ; PPSSPP's number, *unverified* on the console
(defconstant +wt-ge-list+ 22)           ; internal GE list sync wait (hle/ge.lisp)
(defconstant +wt-ge-draw+ 23)           ; internal GE draw sync wait (hle/ge.lisp)

;; the cycles a kernel call takes on the console beyond its instructions: time passes while its caller
;; runs, and a timed wait that ends meanwhile ends when the call returns ([PPSSPP] each call's
;; hleEatCycles, measured by [PSPAUTOTESTS] threads/scheduling/costs and the others it names)
(defun hle-eat (cycles)
  (declare (type u32 cycles))
  (setq *cpu-eaten* (+ *cpu-eaten* cycles))
  nil)

;; a thread made ready by another's call: the call reschedules before it returns
;; *ge-cb-depth*: nested guest GE callback depth (> 0 means interrupt context)
;; *ge-intr-pending*: 1 when GE hit SIGNAL/FINISH/END while CPU interrupts (mips-ic) were off
(declaim (type u8 *hle-resched* *ge-cb-depth* *ge-intr-pending*))
(defparameter *hle-resched* 0)
(defparameter *ge-cb-depth* 0)
(defparameter *ge-intr-pending* 0)

;; an event of PERCENT out of 100: never below 50, always from 100, else when the accumulator passes 100
(declaim (type u32 *kcore-acc*))
(defparameter *kcore-acc* 50)
(defun kcore-chance (percent)
  (declare (type (signed-byte 64) percent))
  (cond ((< percent 50) 0)
        ((>= percent 100) 1)
        (t (setq *kcore-acc* (+ *kcore-acc* percent))
           (if (>= *kcore-acc* 100) (progn (setq *kcore-acc* (- *kcore-acc* 100)) 1) 0))))

;; the microseconds a wait of timeout address TPTR lasts: 0 none, 1 at once (a chance of BASE percent,
;; STEP less for each us of the timeout)
(defun kcore-timeout-us (tptr base step)
  (declare (type u32 tptr base step))
  (if (= tptr 0)
      0
      (let ((us (mem-read 32 (logand tptr #x1FFFFFFF) :le)))
        (if (= (kcore-chance (- base (* (min us 100) step))) 1) 1 (+ (max us 205) 30)))))

;; the current thread waits (type WT, object ID, value VAL, timeout address TPTR, or WAKE an absolute
;; time for the waits that are times): its v0 0 until it is let go, another scheduled. A short timeout
;; may give SCE_KERNEL_ERROR_WAIT_TIMEOUT at once, no wait (BASE and STEP, KCORE-TIMEOUT-US).
(defun kcore-wait-n (wt id val tptr base step)
  (declare (type u8 wt) (type u32 id tptr base step) (type (signed-byte 64) val))
  (if (> *ge-cb-depth* 0)
      +sce-error-illegal-context+
      (let ((us (kcore-timeout-us tptr base step)))
        (if (= us 1)
            +sce-error-wait-timeout+
            (progn
              (setq *wait-seq* (+ *wait-seq* 1))
              (setf (aref *th-wait-val* *th-cur*) val (aref *th-wait-tptr* *th-cur*) tptr
                    (aref *th-wait-seq* *th-cur*) *wait-seq*)
              (kcore-wait-until wt id (if (= us 0) 0 (+ (now-usec) us))))))))
(defun kcore-wait (wt id val tptr)
  (declare (type u8 wt) (type u32 id tptr) (type (signed-byte 64) val))
  (kcore-wait-n wt id val tptr 85 35))

;; the current thread waits for WT and ID until the absolute time WAKE (0 none)
(defun kcore-wait-until (wt id wake)
  (declare (type u8 wt) (type u32 id) (type u64 wake))
  (if (> *ge-cb-depth* 0)
      +sce-error-illegal-context+
      (progn
        (setf (aref (mips-gpr *cpu*) (psp-res-reg)) 0)
        (th-save-current)
        (setf (aref *th-state* *th-cur*) +th-waiting+ (aref *th-wait* *th-cur*) wt (aref *th-wait-id* *th-cur*) id
              (aref *th-wake* *th-cur*) wake)
        (setq *hle-switched* 1)
        (th-schedule)
        0)))

;; let thread I go with RESULT (its v0): the time its wait had left written back, ready, the call
;; rescheduling. The time left counts to the deadline, not the 18 us a timeout takes past it [PPSSPP]
;; WAIT_TIMEOUT_LATENCY_US.
(defun kcore-resume (i result)
  (declare (type u32 i result))
  (let ((tptr (aref *th-wait-tptr* i)) (wake (aref *th-wake* i)))
    (when (and (/= tptr 0) (/= wake 0))
      (hle-write 32 (logand tptr #x1FFFFFFF) (wrap 32 (max 0 (- wake (now-usec) 18))) :le)))
  (setf (aref *th-wait* i) +wt-none+ (aref *th-wait-id* i) 0 (aref *th-wake* i) 0 (aref *th-wait-tptr* i) 0
        (aref *ctx-gpr* (+ (* i 32) (psp-res-reg))) result)
  (th-ready i 0)
  (setq *hle-resched* 1)
  nil)

;; is thread I waiting for WT and ID
(defun kcore-waits-for (i wt id)
  (declare (type u32 i id) (type u8 wt))
  (and (= (aref *th-state* i) +th-waiting+) (= (aref *th-wait* i) wt) (= (aref *th-wait-id* i) id)))

;; the number of threads waiting for WT and ID
(defun kcore-waiters (wt id)
  (declare (type u8 wt) (type u32 id))
  (let ((n 0))
    (dotimes (i +max-threads+) (when (kcore-waits-for i wt id) (setq n (1+ n))))
    n))

;; does waiter I come before waiter N in a queue of order PRIO (0 FIFO, 1 by priority, the earliest
;; among equals)
(defun kcore-before (i n prio)
  (declare (type u32 i n) (type u8 prio))
  (if (and (= prio 1) (/= (aref *th-prio* i) (aref *th-prio* n)))
      (< (aref *th-prio* i) (aref *th-prio* n))
      (< (aref *th-wait-seq* i) (aref *th-wait-seq* n))))

;; the first waiter of WT and ID in a queue of order PRIO (KCORE-BEFORE), or -1
(defun kcore-first (wt id prio)
  (declare (type u8 wt prio) (type u32 id))
  (let ((n -1))
    (declare (type (signed-byte 32) n))
    (dotimes (i +max-threads+)
      (when (and (kcore-waits-for i wt id) (or (< n 0) (kcore-before i n prio))) (setq n i)))
    n))
;; every waiter of WT and ID let go with RESULT in its queue's order PRIO -> how many
(defun kcore-release-ordered (wt id result prio)
  (declare (type u8 wt prio) (type u32 id result))
  (let ((n 0))
    (loop (let ((i (kcore-first wt id prio))) (when (< i 0) (return)) (kcore-resume i result) (setq n (1+ n))))
    n))

;; let every waiter of WT and ID go with RESULT (a deletion's, a cancel's) -> how many
(defun kcore-release-all (wt id result)
  (declare (type u8 wt) (type u32 id result))
  (let ((n 0))
    (dotimes (i +max-threads+)
      (when (kcore-waits-for i wt id) (kcore-resume i result) (setq n (1+ n))))
    n))

;; the running thread to the back of its priority's queue, the scheduler's pick running (itself
;; when no other of its priority or better is ready)
(defun kcore-yield ()
  (setf (aref (mips-gpr *cpu*) (psp-res-reg)) 0)
  (th-save-current)
  (th-ready *th-cur* 0)
  (setq *hle-switched* 1)
  (th-schedule)
  nil)

;; after a call that made threads ready: the best ready thread runs, when it outranks the running one
;; (put back at the front of its queue)
(defun kcore-resched ()
  (setq *hle-resched* 0)
  (when (and (= *hle-switched* 0) (= (aref *th-state* *th-cur*) +th-ready+))
    (let ((n (th-pick)))
      (declare (type (signed-byte 32) n))
      (when (and (>= n 0) (/= n *th-cur*) (< (aref *th-prio* n) (aref *th-prio* *th-cur*)))
        (th-save-current)
        (th-ready *th-cur* 1)
        (setq *hle-switched* 1)
        (th-schedule))))
  nil)

;;; ---- the kernel's objects --------------------------------------------------------------------
;;; Every object but a thread: its type (SceKernelIdListType's numbers [PSPSDK] pspthreadman.h, as
;;; sceKernelGetThreadmanIdType gives them), its name (31 bytes kept), its attributes and four values
;;; its family uses. Its UID is the next the kernel gives (UID-NEW).

(defconstant +tmid-sema+ 2)
(defconstant +tmid-eventflag+ 3)
(defconstant +tmid-mbox+ 4)
(defconstant +tmid-vpl+ 5)
(defconstant +tmid-fpl+ 6)
(defconstant +tmid-mpipe+ 7)
(defconstant +tmid-callback+ 8)
(defconstant +tmid-alarm+ 10)
(defconstant +tmid-vtimer+ 11)
(defconstant +tmid-mutex+ 12)
(defconstant +tmid-lwmutex+ 13)
(defconstant +tmid-tlspl+ 14)
(defconstant +ko-max+ 2048)
(def-th-array *ko-type* (unsigned-byte 8) 2048)
(def-th-array *ko-uid* (unsigned-byte 32) 2048)
(def-th-array *ko-attr* (unsigned-byte 32) 2048)
(def-th-array *ko-name* (unsigned-byte 8) 65536)      ; 32 bytes an object
(def-th-array *ko-v* (signed-byte 64) 8192)           ; 4 values an object

(defmacro ko-v (k n) `(aref *ko-v* (+ (* ,k 4) ,n)))

;; the slot of an object of TYPE with UID, or -1
(defun ko-slot (uid type)
  (declare (type u32 uid) (type u8 type))
  (let ((n -1))
    (declare (type (signed-byte 32) n))
    (dotimes (k +ko-max+) (when (and (/= (aref *ko-type* k) 0) (= (aref *ko-uid* k) uid)) (setq n k)))
    (if (and (>= n 0) (= (aref *ko-type* n) type)) n -1)))

;; a new object of TYPE, its name the guest string at NAME and ATTR -> its slot, or -1 when none is free
(defun ko-new (type name attr)
  (declare (type u8 type) (type u32 name attr))
  (let ((k -1) (a (logand name #x1FFFFFFF)))
    (declare (type (signed-byte 32) k))
    (dotimes (i +ko-max+) (when (and (< k 0) (= (aref *ko-type* i) 0)) (setq k i)))
    (when (>= k 0)
      (let ((n (if (= name 0) 0 (cstr-len a 31))))
        (dotimes (j 32) (setf (aref *ko-name* (+ (* k 32) j)) (if (< j n) (mem-read 8 (+ a j)) 0))))
      (setf (aref *ko-type* k) type (aref *ko-attr* k) attr (aref *ko-uid* k) (uid-new))
      (dotimes (j 4) (setf (ko-v k j) 0)))
    k))

;; the object's name, 32 bytes at P
(defun ko-put-name (k p)
  (declare (type u32 k p))
  (dotimes (j 32) (hle-write 8 (+ p j) (aref *ko-name* (+ (* k 32) j))))
  nil)
