;;;; condvar.lisp - cond_var: libc++ mutex, recursive_mutex, condition_variable, and pthread_cond_* on Horizon waits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/sync.c and hooks.hook ([SCARLETNX]). *(UNVERIFIED)*
;;;;
;;;; The C++ library's std::mutex, std::recursive_mutex and std::condition_variable, as ScarletNX's cond_var family
;;;; has them ([SCARLETNX] at 0f247545, sync.c): the guest object's bytes are the SDK's own, and go unread and
;;;; unwritten. std::mutex's constructor is the compiler's, inlined, and leaves the SDK's own state there (a 1 in the
;;;; first word, on SDKs whose mutex starts initialised), which no thread's handle is. Each mutex a thread holds is
;;;; an entry of a table by its address (CVM-): its owner's slot and how often the owner holds it; a free mutex has
;;;; no entry. The waits are the kernel's (src/os/horizon/kernel/sync.lisp), on the guest object's address:
;;;;
;;;;   * A lock of a mutex that another thread holds waits for it (WAIT-LOCK), and the owner runs at the waiter's
;;;;     priority when it is better (MUTEX-WAIT). The unlock that frees the last hold hands the mutex to the waiter
;;;;     of best priority (MUTEX-HAND-ON-WORD, which writes no word here), held once, or frees the entry.
;;;;   * A condition variable's wait hands its mutex on, every hold, and waits on the variable (WAIT-CV);
;;;;     notify_one and notify_all wake one or all in priority order, each holding its mutex when it is free, else
;;;;     waiting for its owner, its deadline kept. A timed wait that times out holds its mutex again before it
;;;;     returns.
;;;;   * The C library's pthread_cond_wait, _timedwait and _clockwait, which libc++'s inlined waits call with a
;;;;     std::mutex's address: on a mutex of the table that the caller holds, the wait is the table's; on any
;;;;     other, the function's own code runs.
;;;;
;;;; A std::mutex locked again by its owner stays held (the SDK aborts there). A table with no free entry
;;;; (CVM-MAX mutexes held at once) is said once, and the lock is taken as held. As in ScarletNX, a condition
;;;; variable's wait in the game's own code unlocks its mutex in the guest object, so the mutexes and the
;;;; condition variable go together; timed_mutex, shared_timed_mutex and condition_variable_any, whose templates the
;;;; game's code inlines over a std::mutex and a condition variable of these, call these.

(in-package :os.horizon.nn)

(defconstant +guest-etimedout+ 110)
(defconstant +guest-clock-monotonic+ 1)
(defconstant +condvar-epoch-usec+ 1767225600000000)
(defconstant cvm-max 1024)                         ; the mutexes held at once: a power of two
(defconstant cvm-bits 10)

(declaim (type (simple-array (unsigned-byte 8) (256)) *condvar-timed-out*)
         (type (simple-array (unsigned-byte 64) (1024)) *cvm-addr*)
         (type (simple-array (unsigned-byte 32) (1024)) *cvm-owner* *cvm-depth*)
         (type (simple-array (unsigned-byte 8) (1024)) *cvm-contended*)
         (type (unsigned-byte 32) *cvm-full-said*))
(defparameter *condvar-timed-out* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cvm-addr* (make-array cvm-max :element-type '(unsigned-byte 64) :initial-element 0)) ; 0: no entry
(defparameter *cvm-owner* (make-array cvm-max :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cvm-depth* (make-array cvm-max :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cvm-contended* (make-array cvm-max :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cvm-full-said* 0)

(defun condvar-reset ()
  "no mutex held, no thread in a timed wait (the hooks' install, at the boot)"
  (dotimes (i cvm-max)
    (setf (aref *cvm-addr* i) 0 (aref *cvm-owner* i) 0 (aref *cvm-depth* i) 0 (aref *cvm-contended* i) 0))
  (dotimes (i 256) (setf (aref *condvar-timed-out* i) 0))
  (setq *cvm-full-said* 0)
  nil)

(defun condvar-wall-ns ()
  (let ((usec (if (sched-host-mode-p)
                  (os.horizon.service::host-time-usec 1)
                  (+ +condvar-epoch-usec+ (clock-now)))))
    (declare (type (unsigned-byte 64) usec))
    (* usec 1000)))

(defun condvar-abs-usec (clock ns)
  "microseconds remaining until absolute NS on CLOCK (1 monotonic, else wall), 0 when expired"
  (declare (type (unsigned-byte 32) clock) (type (signed-byte 64) ns))
  (let ((now (if (= clock +guest-clock-monotonic+)
                 (* (clock-now) 1000)
                 (condvar-wall-ns))))
    (declare (type (unsigned-byte 64) now))
    (if (<= ns (sext 64 now))
        0
        (let ((left (- (wrap 64 ns) now)))
          (declare (type (unsigned-byte 64) left))
          (max 1 (floor (+ left 999) 1000))))))

(defun condvar-timespec-usec (clock abstime)
  (declare (type (unsigned-byte 32) clock) (type (unsigned-byte 64) abstime))
  (let* ((sec (sext 64 (wr64 abstime)))
         (nsec (sext 64 (wr64 (+ abstime 8))))
         (now (if (= clock +guest-clock-monotonic+)
                  (* (clock-now) 1000)
                  (condvar-wall-ns)))
         (now-sec (floor now 1000000000))
         (now-nsec (mod now 1000000000))
         (dsec (- sec now-sec)))
    (declare (type (signed-byte 64) sec nsec dsec) (type (unsigned-byte 64) now now-sec now-nsec))
    (cond ((< dsec -1000) 0)
          ((> dsec 1000000000) 1000000000000000)
          (t
           (let ((left (+ (* dsec 1000000000) (- nsec now-nsec))))
             (declare (type (signed-byte 64) left))
             (if (<= left 0) 0 (max 1 (floor (+ left 999) 1000))))))))

;;; ---- the table of the mutexes held -----------------------------------------------------------------------------

(defun cvm-home (a)
  "the first entry the mutex at A may have (the top bits of its Fibonacci hash)"
  (declare (type (unsigned-byte 64) a))
  (ldb (byte cvm-bits (- 64 cvm-bits)) (wrap 64 (* (ash a -3) #x9E3779B97F4A7C15))))

(defun cvm-find (a)
  "the entry of the mutex at A, or CVM-MAX when it has none (it is free)"
  (declare (type (unsigned-byte 64) a))
  (let ((i (cvm-home a)) (r cvm-max))
    (declare (type (unsigned-byte 32) i r))
    (dotimes (_ cvm-max)
      (let ((x (aref *cvm-addr* i)))
        (declare (type (unsigned-byte 64) x))
        (when (= x a) (setq r i) (return))
        (when (= x 0) (return))
        (setq i (logand (+ i 1) (- cvm-max 1)))))
    r))

(defun cvm-add (a owner)
  "the free mutex at A held once by thread OWNER -> its entry, or CVM-MAX when the table is full (said once)"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) owner))
  (let ((i (cvm-home a)) (r cvm-max))
    (declare (type (unsigned-byte 32) i r))
    (dotimes (_ cvm-max)
      (when (= (aref *cvm-addr* i) 0)
        (setf (aref *cvm-addr* i) a (aref *cvm-owner* i) owner (aref *cvm-depth* i) 1 (aref *cvm-contended* i) 0)
        (setq r i)
        (return))
      (setq i (logand (+ i 1) (- cvm-max 1))))
    (when (and (= r cvm-max) (= *cvm-full-said* 0))
      (setq *cvm-full-said* 1)
      (say 0 "hooks: " (udec cvm-max) " mutexes of the C++ library are held at once (a limit of xspe, not of the "
           "console): one more is taken as held"))
    r))

(defun cvm-remove (i)
  "entry I freed; each entry after it in its run moves back to the hole when its first entry is not between the
   hole and it, so that every entry stays where a search from its first entry finds it"
  (declare (type (unsigned-byte 32) i))
  (let ((hole i) (j i))
    (declare (type (unsigned-byte 32) hole j))
    (dotimes (_ cvm-max)
      (setq j (logand (+ j 1) (- cvm-max 1)))
      (when (= (aref *cvm-addr* j) 0) (return))
      (let ((h (cvm-home (aref *cvm-addr* j))))
        (declare (type (unsigned-byte 32) h))
        (unless (if (<= hole j) (and (< hole h) (<= h j)) (or (< hole h) (<= h j)))
          (setf (aref *cvm-addr* hole) (aref *cvm-addr* j) (aref *cvm-owner* hole) (aref *cvm-owner* j)
                (aref *cvm-depth* hole) (aref *cvm-depth* j) (aref *cvm-contended* hole) (aref *cvm-contended* j))
          (setq hole j))))
    (setf (aref *cvm-addr* hole) 0 (aref *cvm-owner* hole) 0 (aref *cvm-depth* hole) 0 (aref *cvm-contended* hole) 0))
  nil)

(defun cvm-mine-p (m)
  "the calling thread holds the mutex at M"
  (declare (type (unsigned-byte 64) m))
  (let ((i (cvm-find m)))
    (declare (type (unsigned-byte 32) i))
    (and (< i cvm-max) (= (aref *cvm-owner* i) *thr-current*))))

(defun cvm-hand-on (i)
  "the mutex of entry I, its last hold freed, goes to its waiter of best priority, held once, or is free (its entry
   goes)"
  (declare (type (unsigned-byte 32) i))
  (if (= (aref *cvm-contended* i) 0)
      (cvm-remove i)
      (let* ((m (aref *cvm-addr* i))
             (n (if (sched-waiting-bits-any-p) (sched-waiter wait-lock m 2) thread-max)))
        (declare (type (unsigned-byte 64) m) (type (unsigned-byte 32) n))
        (if (= n thread-max)
            (cvm-remove i)
            (progn
              (setf (aref *cvm-owner* i) n (aref *cvm-depth* i) 1)
              (mutex-hand-on-word m 0)))))            ; N woken, the others wait for it, no word written
  nil)

(defun cvm-lock (cpu m recursive resume)
  "the calling thread holds the mutex at M (once more when RECURSIVE is 1 and it held it) -> T; or NIL: it waits
   for the owner to hand the mutex on, then returns from the function holding it (RESUME 0) or runs the body
   again (RESUME 1)"
  (declare (type a64 cpu) (type (unsigned-byte 64) m) (type (unsigned-byte 32) recursive resume))
  (let ((i (cvm-find m)) (me *thr-current*))
    (declare (type (unsigned-byte 32) i me))
    (cond ((= i cvm-max) (cvm-add m me) t)
          ((= (aref *cvm-owner* i) me)
           (when (= recursive 1) (setf (aref *cvm-depth* i) (+ (aref *cvm-depth* i) 1)))
           t)
          (t (let ((owner (aref *cvm-owner* i)))
               (declare (type (unsigned-byte 32) owner))
               (setf (aref *cvm-contended* i) 1)
               (if (= resume 1) (hook-block-resume cpu wait-lock m 0) (hook-block cpu wait-lock m 0))
               (mutex-wait me owner))
             nil))))

(defun cvm-try (m recursive)
  "the mutex at M held by the calling thread when it is free (or, RECURSIVE 1, once more when it holds it) -> 1,
   else 0"
  (declare (type (unsigned-byte 64) m) (type (unsigned-byte 32) recursive))
  (let ((i (cvm-find m)) (me *thr-current*))
    (declare (type (unsigned-byte 32) i me))
    (cond ((= i cvm-max) (cvm-add m me) 1)
          ((and (= recursive 1) (= (aref *cvm-owner* i) me))
           (setf (aref *cvm-depth* i) (+ (aref *cvm-depth* i) 1))
           1)
          (t 0))))

(defun cvm-unlock (m)
  "one hold of the mutex at M, held by the calling thread, freed: the last one hands it on"
  (declare (type (unsigned-byte 64) m))
  (let ((i (cvm-find m)) (me *thr-current*))
    (declare (type (unsigned-byte 32) i me))
    (when (and (< i cvm-max) (= (aref *cvm-owner* i) me))
      (if (> (aref *cvm-depth* i) 1)
          (setf (aref *cvm-depth* i) (- (aref *cvm-depth* i) 1))
          (cvm-hand-on i))))
  nil)

(defun cvm-drop (m)
  "the object at M destroyed: an entry of a mutex nobody waits for goes"
  (declare (type (unsigned-byte 64) m))
  (let ((i (cvm-find m)))
    (declare (type (unsigned-byte 32) i))
    (when (and (< i cvm-max)
               (or (= (aref *cvm-contended* i) 0) (= (sched-waiters wait-lock m) 0)))
      (cvm-remove i)))
  nil)

(defun cvm-wait (cpu cv m usec resume)
  "the mutex at M, held by the calling thread, handed on, every hold, and the thread waits on the condition variable
   at CV (USEC microseconds at most, 0 none): it returns from the function when it is woken (RESUME 0), or runs
   the body again (RESUME 1)"
  (declare (type a64 cpu) (type (unsigned-byte 64) cv m usec) (type (unsigned-byte 32) resume))
  (let ((i (cvm-find m)) (me *thr-current*))
    (declare (type (unsigned-byte 32) i me))
    (when (< i cvm-max) (cvm-hand-on i))
    (if (= resume 1) (hook-block-resume cpu wait-cv cv usec) (hook-block cpu wait-cv cv usec))
    (setf (aref *thr-warg0* me) m (aref *thr-warg1* me) 0))
  nil)

(defun cvm-take (w)
  "waiter W, woken from its condition variable, holds its mutex (its WARG0) when it is free, else waits for the
   owner, its deadline kept"
  (declare (type (unsigned-byte 32) w))
  (let* ((m (aref *thr-warg0* w)) (i (cvm-find m)))
    (declare (type (unsigned-byte 64) m) (type (unsigned-byte 32) i))
    (if (= i cvm-max)
        (progn (cvm-add m w) (sched-wake w rc-ok))
        (progn
          (setf (aref *cvm-contended* i) 1)
          (let ((dl (aref *thr-deadline* w)))
            (declare (type (unsigned-byte 64) dl))
            (sched-requeue w wait-lock m)
            (setf (aref *thr-deadline* w) dl))
          (mutex-wait w (aref *cvm-owner* i)))))
  nil)

(defun cvm-signal (cv count)
  "up to COUNT (all when <= 0) waiters of the condition variable at CV woken, by priority"
  (declare (type (unsigned-byte 64) cv) (type (signed-byte 32) count))
  (unless (sched-waiting-bits-any-p) (return-from cvm-signal nil))
  (let ((n 0))
    (declare (type (signed-byte 32) n))
    (loop
      (when (and (> count 0) (>= n count)) (return))
      (let ((w (sched-waiter wait-cv cv 2)))
        (declare (type (unsigned-byte 32) w))
        (when (= w thread-max) (return))
        (cvm-take w)
        (setq n (+ n 1)))))
  nil)

(defun condvar-wait-on (cpu cv m usec timed-p)
  "pthread_cond_*'s wait on the condition variable at CV with the mutex at M, which the caller holds -> 0 when it
   is woken holding M; ETIMEDOUT when TIMED-P is 1 and USEC passed (0: at once), holding M again"
  (declare (type a64 cpu) (type (unsigned-byte 64) cv m usec) (type (unsigned-byte 8) timed-p))
  (let ((me *thr-current*))
    (declare (type (unsigned-byte 32) me))
    (cond ((hook-resumed)
           (cond ((/= (aref *condvar-timed-out* me) 0)  ; it timed out, then waited for M: handed it
                  (setf (aref *condvar-timed-out* me) 0)
                  +guest-etimedout+)
                 ((= (hook-woke) rc-ok) 0)              ; woken, M held
                 (t (unless (cvm-lock cpu m 0 1) (setf (aref *condvar-timed-out* me) 1))
                    +guest-etimedout+)))
          ((and (/= timed-p 0) (= usec 0))
           (setf (aref *condvar-timed-out* me) 0)
           +guest-etimedout+)
          (t
           (setf (aref *condvar-timed-out* me) 0)
           (cvm-wait cpu cv m (if (= timed-p 0) 0 usec) (if (= timed-p 0) 0 1))
           0))))

;;; ---- std::__1::mutex -------------------------------------------------------------------------------------------

(defhook sync-mutex-lock "_ZNSt3__15mutex4lockEv"
  :family cond-var :ret :void :args ((m :addr))
  (cvm-lock cpu m 0 0)
  nil)

(defhook sync-mutex-try-lock "_ZNSt3__15mutex8try_lockEv"
  :family cond-var :ret :bool :args ((m :addr))
  (cvm-try m 0))

(defhook sync-mutex-unlock "_ZNSt3__15mutex6unlockEv"
  :family cond-var :ret :void :args ((m :addr))
  (cvm-unlock m)
  nil)

(defhook sync-drop "_ZNSt3__115recursive_mutexD1Ev"
  :family cond-var :ret :void :args ((m :addr))
  (cvm-drop m)
  nil)

(defhook sync-drop "_ZNSt3__115recursive_mutexD2Ev"
  :family cond-var :ret :void :args ((m :addr)))

(defhook sync-drop "_ZNSt3__118condition_variableD1Ev"
  :family cond-var :ret :void :args ((cv :addr)))

(defhook sync-drop "_ZNSt3__118condition_variableD2Ev"
  :family cond-var :ret :void :args ((cv :addr)))

(defhook sync-drop "_ZNSt3__15mutexD1Ev"
  :family cond-var :ret :void :args ((m :addr)))

(defhook sync-drop "_ZNSt3__15mutexD2Ev"
  :family cond-var :ret :void :args ((m :addr)))

;;; ---- std::__1::recursive_mutex ---------------------------------------------------------------------------------

;; a new object where an old one may have been: no entry
(defhook sync-recursive-init "_ZNSt3__115recursive_mutexC1Ev"
  :family cond-var :ret :void :args ((m :addr))
  (cvm-drop m)
  nil)

(defhook sync-recursive-init "_ZNSt3__115recursive_mutexC2Ev"
  :family cond-var :ret :void :args ((m :addr)))

(defhook sync-recursive-lock "_ZNSt3__115recursive_mutex4lockEv"
  :family cond-var :ret :void :args ((m :addr))
  (cvm-lock cpu m 1 0)
  nil)

(defhook sync-recursive-try-lock "_ZNSt3__115recursive_mutex8try_lockEv"
  :family cond-var :ret :bool :args ((m :addr))
  (cvm-try m 1))

(defhook sync-recursive-unlock "_ZNSt3__115recursive_mutex6unlockEv"
  :family cond-var :ret :void :args ((m :addr))
  (cvm-unlock m)
  nil)

;;; ---- std::__1::condition_variable & pthread_cond_* -------------------------------------------------------------

(defhook sync-cond-notify-one "_ZNSt3__118condition_variable10notify_oneEv"
  :family cond-var :ret :void :args ((cv :addr))
  (cvm-signal cv 1)
  nil)

(defhook sync-cond-notify-all "_ZNSt3__118condition_variable10notify_allEv"
  :family cond-var :ret :void :args ((cv :addr))
  (cvm-signal cv -1)
  nil)

;; a unique_lock<mutex> is the mutex's address, then whether it owns it
(defhook sync-cond-wait "_ZNSt3__118condition_variable4waitERNS_11unique_lockINS_5mutexEEE"
  :family cond-var :ret :void :args ((cv :addr) (lock :addr))
  (let ((m (wr64 lock)))
    (declare (type (unsigned-byte 64) m))
    (if (cvm-mine-p m)
        (cvm-wait cpu cv m 0 0)
        (when (> *hook-depth* 0) (hook-original cpu))))
  nil)

(defhook sync-cond-timed-wait "_ZNSt3__118condition_variable15__do_timed_waitERNS_11unique_lockINS_5mutexEEENS_6chrono10time_pointINS5_12system_clockENS5_8durationIxNS_5ratioILl1ELl1000000000EEEEEEE"
  :family cond-var :ret :void :args ((cv :addr) (lock :addr) (ns :i64))
  (let ((m (wr64 lock)))
    (declare (type (unsigned-byte 64) m))
    (cond ((hook-resumed)
           (unless (= (hook-woke) rc-ok) (cvm-lock cpu m 0 0)))   ; timed out: M again, the call returns holding it
          ((not (cvm-mine-p m))
           (when (> *hook-depth* 0) (hook-original cpu)))
          (t
           (let ((usec (condvar-abs-usec 0 ns)))
             (declare (type (unsigned-byte 64) usec))
             (when (> usec 0) (cvm-wait cpu cv m usec 1))))))
  nil)

(defhook sync-pthread-cond-wait "pthread_cond_wait"
  :family cond-var :ret :i32 :args ((cv :addr) (m :addr))
  (if (cvm-mine-p m)
      (condvar-wait-on cpu cv m 0 0)
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))

(defhook sync-pthread-cond-timedwait "pthread_cond_timedwait"
  :family cond-var :ret :i32 :args ((cv :addr) (m :addr) (abstime :addr))
  (if (cvm-mine-p m)
      (condvar-wait-on cpu cv m (condvar-timespec-usec 0 abstime) 1)
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))

(defhook sync-pthread-cond-clockwait "pthread_cond_clockwait"
  :family cond-var :ret :i32 :args ((cv :addr) (m :addr) (clock :i32) (abstime :addr))
  (if (cvm-mine-p m)
      (condvar-wait-on cpu cv m (condvar-timespec-usec (wrap 32 clock) abstime) 1)
      (progn (when (> *hook-depth* 0) (hook-original cpu)) 0)))
