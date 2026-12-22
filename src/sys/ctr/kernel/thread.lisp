;;;; thread.lisp - the application's threads, the scheduler, waits on objects, timers and the time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Up to 32 threads (the TLS slots, params.lisp), each with its registers
;;;; kept here while it is off the CPU. The scheduler is strict priority, as
;;;; Horizon's [SCARLETNX src/3ds/kernel/thread.c] (unverified): the ready
;;;; thread with the lowest priority number runs; among equals the current
;;;; one keeps the CPU, else the one ready longest. It runs after every SVC
;;;; and every timed event, so a thread that wakes one of higher priority
;;;; gives it the CPU at once. There is no time slice: a thread that never
;;;; calls the kernel keeps the CPU from the others of its priority, as on
;;;; the console's application core.
;;;;
;;;; A wait (WaitSynchronization1, N, ArbitrateAddress, SleepThread) blocks
;;;; the thread inside its SVC: the pc is past it, and the waker writes the
;;;; SVC's results into the thread's saved R0 and R1 (0 and the index of the
;;;; object that woke it; a timeout gives +R-TIMED-OUT+ and -1). Waiters are
;;;; woken by priority, then in the order they began to wait. A service's
;;;; request that waits (ipc.lisp, IPC-PARK) blocks with the pc at its SVC,
;;;; which runs again when it wakes, its registers untouched.
;;;;
;;;; When no thread is ready the CPU idles (*CPU-IDLE*) and the time goes to
;;;; the next event (*EVENT-AT*: a timeout, a timer) or the next vblank,
;;;; whichever comes first. A program whose threads all wait on what no
;;;; event will ever signal idles from vblank to vblank; at --log 2 the
;;;; threads' waits are said at the run's end (STUCK).

(in-package :sys.ctr.hle)

(defconstant +t-free+ 0)
(defconstant +t-ready+ 1)
(defconstant +t-waiting+ 2)
(defconstant +t-dead+ 3)

(defconstant +w-sync+ 0)
(defconstant +w-sleep+ 1)
(defconstant +w-arbiter+ 2)
(defconstant +w-ipc+ 3)                   ; a service's request parked (ipc.lisp, IPC-PARK)
(defconstant +w-usess+ 4)                 ; a client's SendSyncRequest on a user session
(defconstant +w-reply-recv+ 5)            ; a server's ReplyAndReceive waiting for a request or port

(defconstant +max-wait+ 64)               ; the handles a WaitSynchronizationN takes here

(declaim (type (simple-array u8 (32)) *t-state* *t-wait-kind* *t-wait-all* *t-affinity*)
         (type (simple-array u32 (32)) *t-prio* *t-obj* *t-id* *t-cpsr* *t-fpscr* *t-wait-n* *t-arb-addr*
               *t-arb-obj* *t-rw* *t-ideal-cpu*)
         (type (simple-array u64 (32)) *t-ready-seq* *t-wait-seq* *t-wake-at*)
         (type (simple-array u32 (512)) *t-r*)
         (type (simple-array u64 (1024)) *t-d*)
         (type (simple-array u16 (2048)) *t-wobj*)
         (type u32 *cur* *next-id* *threads-made*) (type u8 *cur-live*) (type u64 *seq*))
(defparameter *t-state* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *t-wait-kind* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *t-wait-all* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *t-affinity* (make-array 32 :element-type 'u8 :initial-element 1))
(defparameter *t-prio* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-obj* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-id* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-cpsr* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-fpscr* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-rw* (make-array 32 :element-type 'u32 :initial-element 0))        ; TPIDRURW
(defparameter *t-ideal-cpu* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-wait-n* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-arb-addr* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-arb-obj* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *t-ready-seq* (make-array 32 :element-type 'u64 :initial-element 0))
(defparameter *t-wait-seq* (make-array 32 :element-type 'u64 :initial-element 0))
(defparameter *t-wake-at* (make-array 32 :element-type 'u64 :initial-element 0))
(defparameter *t-r* (make-array 512 :element-type 'u32 :initial-element 0))        ; 16 a thread
(defparameter *t-d* (make-array 1024 :element-type 'u64 :initial-element 0))       ; 32 a thread
(defparameter *t-wobj* (make-array 2048 :element-type 'u16 :initial-element 0))    ; +MAX-WAIT+ a thread
(defparameter *cur* 0)
(defparameter *cur-live* 0)       ; 1 while the CPU holds *CUR*'s registers
(defparameter *next-id* 1)
(defparameter *threads-made* 0)
(defparameter *seq* 0)

(defun next-seq () (setq *seq* (+ *seq* 1)) *seq*)

(defun current-thread-obj () (aref *t-obj* *cur*))

(defun tls-of (i) (declare (type u32 i)) (+ +tls-base+ (* i +tls-slot+)))

;;; ---- time ----------------------------------------------------------------------------------------

(defun ns-ticks (ns)
  "NS nanoseconds as system ticks (at most about two years)"
  (declare (type u64 ns))
  (let ((ms (min (floor ns 1000000) 60000000000)) (rest (mod ns 1000000)))
    (+ (floor (* ms +cpu-hz+) 1000) (floor (* rest +cpu-hz+) 1000000000))))

(defun deadline (ns)
  "the tick a timeout of NS nanoseconds (as two registers: negative is none) ends at -> 0 for none"
  (declare (type u64 ns))
  (if (logbitp 63 ns) 0 (+ *ticks* (max 1 (ns-ticks ns)))))

;;; ---- registers -----------------------------------------------------------------------------------

(defun thread-save (i)
  (declare (type u32 i))
  (let ((c *cpu*) (b (* i 16)) (db (* i 32)))
    (dotimes (r 15) (setf (aref *t-r* (+ b r)) (aref (arm-r c) r)))
    (setf (aref *t-r* (+ b 15)) (arm-pc c) (aref *t-cpsr* i) (arm-cpsr c) (aref *t-fpscr* i) (arm-fpscr c)
          (aref *t-rw* i) (arm-tpidrurw c))
    (dotimes (r 32) (setf (aref *t-d* (+ db r)) (aref (arm-d c) r))))
  nil)

(defun thread-load (i)
  (declare (type u32 i))
  (let ((c *cpu*) (b (* i 16)) (db (* i 32)))
    (dotimes (r 15) (setf (aref (arm-r c) r) (aref *t-r* (+ b r))))
    (setf (arm-pc c) (aref *t-r* (+ b 15)) (arm-cpsr c) (aref *t-cpsr* i) (arm-fpscr c) (aref *t-fpscr* i)
          (arm-tpidrurw c) (aref *t-rw* i))
    (dotimes (r 32) (setf (aref (arm-d c) r) (aref *t-d* (+ db r))))
    (arm-clear-exclusive c)
    (cpu-set-tpidruro c (tls-of i)))
  nil)

(defun set-r (i r v)
  "register R of thread I: the CPU's when I is on it, else its saved one"
  (declare (type u32 i r v))
  (if (and (= i *cur*) (= *cur-live* 1))
      (setf (aref (arm-r *cpu*) r) v)
      (setf (aref *t-r* (+ (* i 16) r)) v))
  nil)

;;; ---- the scheduler -------------------------------------------------------------------------------

(defun make-ready (i)
  (declare (type u32 i))
  (setf (aref *t-state* i) +t-ready+ (aref *t-ready-seq* i) (next-seq) (aref *t-wake-at* i) 0)
  nil)

(defun schedule ()
  "the thread to run: the CPU to it, or idle"
  (let ((best 32))
    (declare (type u32 best))
    (dotimes (i 32)
      (when (= (aref *t-state* i) +t-ready+)
        (when (or (= best 32) (< (aref *t-prio* i) (aref *t-prio* best))
                  (and (= (aref *t-prio* i) (aref *t-prio* best))
                       (not (and (= best *cur*) (= *cur-live* 1)))
                       (or (and (= i *cur*) (= *cur-live* 1))
                           (< (aref *t-ready-seq* i) (aref *t-ready-seq* best)))))
          (setq best i))))
    (cond ((= best 32)
           (when (= *cur-live* 1) (thread-save *cur*) (setq *cur-live* 0))
           (setq *cpu-idle* 1))
          ((and (= best *cur*) (= *cur-live* 1)) (setq *cpu-idle* 0))
          (t
           (when (= *cur-live* 1) (thread-save *cur*))
           (thread-load best)
           (setq *cur* best *cur-live* 1 *cpu-idle* 0))))
  nil)

(defun yield ()
  "the current thread goes behind the others of its priority"
  (when (= (aref *t-state* *cur*) +t-ready+)
    (setf (aref *t-ready-seq* *cur*) (next-seq))
    (when (= *cur-live* 1) (thread-save *cur*) (setq *cur-live* 0)))
  nil)

;;; ---- objects as waits see them --------------------------------------------------------------------

(defun signaled-p (o i)
  "T when object O lets thread I through now"
  (declare (type u32 o i))
  (case (okind o)
    (2 (let ((t2 (oa o))) (= (aref *t-state* t2) +t-dead+)))                     ; thread: it ended
    (3 (or (= (oa o) 0) (= (oa o) (+ i 1))))                                     ; mutex: free or its own
    (4 (> (oa o) 0))                                                             ; semaphore
    ((5 6) (= (oa o) 1))                                                         ; event, timer
    (11 (> (aref *port-q-count* (oa o)) 0))                                      ; server port: pending accept
    (13 (let ((s (oa o)))
          (or (> (aref *us-req-count* s) 0) (= (aref *us-client-obj* s) 0))))    ; server session: req or closed
    (t nil)))

(defun acquire (o i)
  "thread I goes through object O"
  (declare (type u32 o i))
  (case (okind o)
    (3 (setf (oa o) (+ i 1) (ob o) (+ (ob o) 1)))
    (4 (setf (oa o) (- (oa o) 1)))
    ((5 6) (when (= (ob o) 0) (setf (oa o) 0))))
  nil)

(defun wobj (i k) (declare (type u32 i k)) (aref *t-wobj* (+ (* i +max-wait+) k)))

(defun wait-ready-index (i)
  "the index of the first object thread I's wait goes through now, #xFFFFFFFF none (a wait for all: 0
   when all do)"
  (declare (type u32 i))
  (let ((n (aref *t-wait-n* i)) (r #xFFFFFFFF) (all 1))
    (declare (type u32 n r all))
    (dotimes (k n)
      (if (signaled-p (wobj i k) i)
          (when (= r #xFFFFFFFF) (setq r k))
          (setq all 0)))
    (if (= (aref *t-wait-all* i) 1)
        (if (and (= all 1) (> n 0)) 0 #xFFFFFFFF)
        r)))

(defun wake (i r0 r1)
  "thread I's wait ends with R0 and R1"
  (declare (type u32 i r0 r1))
  (set-r i 0 r0)
  (set-r i 1 r1)
  (make-ready i)
  nil)

(defun wait-through (i k)
  "thread I's wait goes through: its objects acquired (all of them, or the K-th)"
  (declare (type u32 i k))
  (if (= (aref *t-wait-all* i) 1)
      (dotimes (j (aref *t-wait-n* i)) (acquire (wobj i j) i))
      (acquire (wobj i k) i))
  (wake i +ok+ k)
  nil)

(defun waits-on-p (i o)
  (declare (type u32 i o))
  (let ((r nil))
    (dotimes (k (aref *t-wait-n* i)) (when (= (wobj i k) o) (setq r t)))
    r))

(defun wake-waiters (o)
  "object O changed: the threads waiting on it that can go on, by priority then by when they began"
  (declare (type u32 o))
  (let ((done 0) (go t))
    (declare (type u32 done))
    (loop while go
          do (let ((best 32))
               (declare (type u32 best))
               (dotimes (i 32)
                 (when (and (= (aref *t-state* i) +t-waiting+)
                            (or (= (aref *t-wait-kind* i) +w-sync+)
                                (= (aref *t-wait-kind* i) +w-reply-recv+))
                            (not (logbitp i done)) (waits-on-p i o)
                            (or (= best 32) (< (aref *t-prio* i) (aref *t-prio* best))
                                (and (= (aref *t-prio* i) (aref *t-prio* best))
                                     (< (aref *t-wait-seq* i) (aref *t-wait-seq* best)))))
                   (setq best i)))
               (if (= best 32)
                   (setq go nil)
                   (let ((k (wait-ready-index best)))
                     (setq done (logior done (ash 1 best)))
                     (unless (= k #xFFFFFFFF)
                       (if (= (aref *t-wait-kind* best) +w-reply-recv+)
                           (reply-recv-wake best k)
                           (wait-through best k))))))))
  ;; a pulse lets the waiters through, then is clear again
  (when (and (or (= (okind o) +o-event+) (= (okind o) +o-timer+)) (= (ob o) 2)) (setf (oa o) 0))
  nil)

(defun block-current (kind until)
  "the current thread waits (KIND), until the tick UNTIL (0: no timeout)"
  (declare (type u32 kind) (type u64 until))
  (let ((i *cur*))
    (setf (aref *t-state* i) +t-waiting+ (aref *t-wait-kind* i) kind (aref *t-wait-seq* i) (next-seq)
          (aref *t-wake-at* i) until))
  nil)

;;; ---- threads ---------------------------------------------------------------------------------------

(defun thread-new (prio entry arg sp)
  "a thread of PRIO at ENTRY (bit 0: Thumb) with R0 ARG and its stack at SP, ready -> its index, 32 when
   none is free"
  (declare (type u32 prio entry arg sp))
  (let ((i 32))
    (declare (type u32 i))
    (dotimes (k 32) (when (and (= i 32) (= (aref *t-state* k) +t-free+)) (setq i k)))
    (unless (= i 32)
      (let ((o (obj-new +o-thread+)) (b (* i 16)))
        (if (= o 0)
            (setq i 32)
            (progn
              (setf (oa o) i (aref *t-obj* i) o (aref *t-prio* i) prio (aref *t-id* i) *next-id*
                    (aref *t-wait-n* i) 0 (aref *t-affinity* i) 1 (aref *t-ideal-cpu* i) 0)
              (setq *next-id* (+ *next-id* 1) *threads-made* (+ *threads-made* 1))
              (obj-ref o)                       ; the thread table's own reference while it runs
              (dotimes (r 16) (setf (aref *t-r* (+ b r)) 0))
              (dotimes (r 32) (setf (aref *t-d* (+ (* i 32) r)) 0))
              (setf (aref *t-r* b) arg (aref *t-r* (+ b 13)) (logand sp #xFFFFFFF8)
                    (aref *t-r* (+ b 15)) (logand entry #xFFFFFFFE)
                    (aref *t-cpsr* i) (logior #x10 (if (logbitp 0 entry) #x20 0))
                    (aref *t-fpscr* i) #x03C00000 (aref *t-rw* i) 0)
              (guest-zero (tls-of i) +tls-slot+)
              (make-ready i)))))
    i))

(defun live-threads ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i 32) (when (or (= (aref *t-state* i) +t-ready+) (= (aref *t-state* i) +t-waiting+)) (setq n (+ n 1))))
    n))

(defun thread-exit (i)
  "thread I ends: its mutexes let go, its waiters woken, its slot free once no handle names it"
  (declare (type u32 i))
  (let ((o (aref *t-obj* i)))
    (setf (aref *t-state* i) +t-dead+)
    (when (and (= i *cur*) (= *cur-live* 1)) (setq *cur-live* 0))
    (dotimes (m +objects+)
      (when (and (= (okind m) +o-mutex+) (= (oa m) (+ i 1)))
        (setf (oa m) 0 (ob m) 0)
        (wake-waiters m)))
    (wake-waiters o)
    (obj-unref o))                    ; the last reference frees the slot (obj-gone, ipc.lisp)
  (when (= (live-threads) 0)
    (say 1 "ctr: the last thread ended")
    (cpu-stop 0))
  nil)

;;; ---- timed events ----------------------------------------------------------------------------------

(defun next-event ()
  "*EVENT-AT* again: the earliest timeout, timer and the services' own"
  (let ((at (svc-next-event)))
    (declare (type u64 at))
    (dotimes (i 32)
      (when (and (= (aref *t-state* i) +t-waiting+) (/= (aref *t-wake-at* i) 0))
        (setq at (min at (aref *t-wake-at* i)))))
    (dotimes (o +objects+)
      (when (and (= (okind o) +o-timer+) (/= (aref *obj-at* o) 0)) (setq at (min at (aref *obj-at* o)))))
    (setq *event-at* at))
  nil)

(defun hle-tick ()
  (let ((now *ticks*))
    (dotimes (o +objects+)
      (when (and (= (okind o) +o-timer+) (/= (aref *obj-at* o) 0) (<= (aref *obj-at* o) now))
        (setf (oa o) 1
              (aref *obj-at* o) (if (= (aref *obj-every* o) 0) 0 (+ (aref *obj-at* o) (aref *obj-every* o))))
        (when (and (/= (aref *obj-at* o) 0) (<= (aref *obj-at* o) now)) (setf (aref *obj-at* o) (+ now 1)))
        (wake-waiters o)))
    (dotimes (i 32)
      (when (and (= (aref *t-state* i) +t-waiting+) (/= (aref *t-wake-at* i) 0) (<= (aref *t-wake-at* i) now))
        (case (aref *t-wait-kind* i)
          (1 (wake i +ok+ 0))                     ; +w-sleep+
          (3 (ipc-timed-out i))                   ; +w-ipc+: asked again, its registers as they were
          (t (wake i +r-timed-out+ #xFFFFFFFF)))))
    (svc-tick now))
  (schedule)
  (next-event)
  nil)

(defun stuck ()
  "each waiting thread's wait"
  (dotimes (i 32)
    (when (= (aref *t-state* i) +t-waiting+)
      (say 0 "ctr: thread " (udec (aref *t-id* i)) " priority " (hex (aref *t-prio* i) 2) " waits ("
           (udec (aref *t-wait-kind* i)) ") on " (udec (aref *t-wait-n* i)) " objects, first kind "
           (udec (if (> (aref *t-wait-n* i) 0) (okind (wobj i 0)) 0)) ", pc " (hex (aref *t-r* (+ (* i 16) 15)) 8)
           ", lr " (hex (aref *t-r* (+ (* i 16) 14)) 8))))
  nil)

(defun threads-reset ()
  (dotimes (i 32)
    (setf (aref *t-state* i) +t-free+ (aref *t-wake-at* i) 0
          (aref *t-affinity* i) 1 (aref *t-ideal-cpu* i) 0))
  (setq *cur* 0 *cur-live* 0 *next-id* 1 *threads-made* 0 *seq* 0)
  nil)
