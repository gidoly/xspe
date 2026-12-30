;;;; sync.lisp - mutexes and condition variables in guest memory, address arbitration, WaitSynchronization.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each SVC checks a word of guest memory and, when it must wait, blocks
;;;; its thread on the machinery (sched-block) in the same step: the futex
;;;; form (src/core/sched/wait.lisp). In the host mode both happen under the
;;;; machine lock, while the other threads' guest code runs: the kernel's
;;;; read-modify-writes of a word are compare-and-swaps there (WORD-CAS),
;;;; as the guest's exclusives are (the a64-cas switch).
;;;;
;;;;   * A mutex is a word: 0 free, else the owner's handle, with bit 30
;;;;     (+HANDLE-WAIT+) when threads wait. ArbitrateLock waits for the word
;;;;     to be handed over when it still holds owner | +HANDLE-WAIT+;
;;;;     ArbitrateUnlock hands it to the waiter of highest priority (the
;;;;     earliest among equals), writing its tag, with the bit while others
;;;;     wait, or 0 when none does.
;;;;   * WaitProcessWideKeyAtomic hands the mutex on, writes 1 to the
;;;;     condition variable's key and waits on the key; SignalProcessWideKey
;;;;     wakes up to COUNT waiters (all when COUNT <= 0) in priority order,
;;;;     each taking its mutex when it is free or waiting for its owner, and
;;;;     writes 0 to the key when nobody waits on it any more. A timeout
;;;;     still ends the wait for the mutex (TimedOut).
;;;;   * WaitForAddress: wait if the word is less than VALUE (type 0), the
;;;;     same after decrementing it (1), if it equals VALUE (2), if the
;;;;     8-aligned doubleword equals VALUE (3); else InvalidState. Types 0
;;;;     to 2 take VALUE's low 32 bits, signed, whatever is above them, and
;;;;     type 3 all 64; a 32-bit program gives type 3 the upper half in R5
;;;;     ([AMS] libmesosphere).
;;;;     SignalToAddress: wake COUNT waiters (0), if the word equals VALUE
;;;;     and becomes VALUE + 1 (1), or VALUE changed by how many wait and wake
;;;;     (2: VALUE + 1 with none, VALUE - 1 when all wake, VALUE - 2 with
;;;;     COUNT <= 0, VALUE when some stay).
;;;;   * WaitSynchronization: up to 64 handles of threads and events
;;;;     (event.lisp), the lowest index of one that is signaled (a thread
;;;;     that exited, an event signaled) at once, else a wait for the first
;;;;     to be; 0 as a timeout times out at once. The handles are read again
;;;;     when an object is signaled (the console copies them when the wait
;;;;     starts).
;;;;
;;;;   * Priority inheritance: a thread runs at the best of its base
;;;;     priority (CreateThread's, SetThreadPriority's) and the priorities of
;;;;     the threads that wait for the mutexes it owns, and a change goes on
;;;;     to the owner of the mutex that it waits for itself (PRIO-RESTORE).
;;;;     GetThreadPriority reads the priority it runs at. A handover puts the
;;;;     old owner back to its own priority before the new owner wakes, so a
;;;;     new owner of a better priority takes the core at once.
;;;;
;;;; As ScarletNX's sync.c ([SCARLETNX] at f9f7619a59, ported from Eden's
;;;; KConditionVariable, KAddressArbiter, KSynchronizationObject and
;;;; KThread::RestorePriority, its prio_restore_nl) does: a word or handle
;;;; array on a page nothing is mapped at answers InvalidCurrentMemory (or
;;;; InvalidPointer for WaitSynchronization), leaving a plain SignalToAddress
;;;; to pass and handing a mutex on even when its word cannot be written.
;;;;
;;;; Ported from ScarletNX's src/nx/hle/kernel/sync.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/kernel/k_condition_variable.cpp,
;;;; k_thread.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 the ScarletNX contributors
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2021 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2023 yuzu Emulator Project

(in-package :os.horizon.kernel)

;; +handle-wait+ is defined in thread.lisp (loaded before sync.lisp) for os-call-weak too.

;; the word at A: 32 bits of the wide space
(defmacro word (a) `(wr32 ,a))

;; (word-cas a old new): the word at A holds OLD and becomes NEW -> T, else
;; NIL. One host compare-and-swap in the host mode, where guest code runs
;; beside the kernel; a compare and a store in the deterministic mode.
(defmacro word-cas (a old new)
  (let ((g-a (gensym "A"))
        (g-old (gensym "OLD"))
        (g-new (gensym "NEW")))
    `(let ((,g-a ,a)
           (,g-old ,old)
           (,g-new ,new))
       (declare (type (unsigned-byte 64) ,g-a)
                (type (unsigned-byte 32) ,g-old ,g-new))
       (if (sched-host-mode-p)
           (= (wmem-cas 32 (ldb (byte +aspace-bits+ 0) ,g-a) ,g-old ,g-new) 1)
           (when (= (word ,g-a) ,g-old) (ww32 ,g-a ,g-new) t)))))

(defun check-word (a)
  "a word's address: in the space, then 4-aligned -> 0, or the result. The space first, as ScarletNX's
   check_word (sync.c): a misaligned address past the space is InvalidCurrentMemory"
  (declare (type (unsigned-byte 64) a))
  (cond ((> a (- (aspace-end) 4)) rc-invalid-current-memory)
        ((/= (logand a 3) 0) rc-invalid-address)
        (t rc-ok)))

(defun check-mapped (a size)
  "a game pointer's range in mapped memory -> rc-ok, else rc-invalid-current-memory ([SCARLETNX] sync.c)"
  (declare (type (unsigned-byte 64) a size))
  (if (vm-mapped a size) rc-ok rc-invalid-current-memory))

;;; ---- priority inheritance -----------------------------------------------------------------------

(defun prio-restore (slot)
  "thread SLOT runs at the best of its base priority and the priorities of
   the threads that wait for the mutexes it owns; a change goes on to the
   owner of the mutex that SLOT waits for (ScarletNX's prio_restore_nl)"
  (declare (type (unsigned-byte 32) slot))
  (let ((t0 slot))
    (declare (type (unsigned-byte 32) t0))
    (dotimes (_ thread-max)
      (when (>= t0 thread-max) (return))
      (let ((p (aref *k-base-prio* t0)))
        (declare (type (signed-byte 32) p))
        ;; Fast path: scan only set bits of *THR-WAITING-BITS*. If T0 itself is
        ;; in THREAD-WAITING without its bit set (e.g. a unit test mutating
        ;; *THR-STATE* directly outside sched-block), fall back to a full scan.
        (if (and (= (aref *thr-state* t0) thread-waiting)
                 (= (logand (aref *thr-waiting-bits* (ash t0 -6)) (ash 1 (logand t0 63))) 0))
            (dotimes (i thread-max)
              (when (and (= (aref *thr-state* i) thread-waiting) (= (aref *thr-wait* i) wait-lock)
                         (= (aref *k-lock-owner* i) t0) (< (aref *thr-prio* i) p))
                (setq p (aref *thr-prio* i))))
            (when (sched-waiting-bits-any-p)
              (dotimes (word 4)
                (let ((bits (aref *thr-waiting-bits* word)))
                  (declare (type (unsigned-byte 64) bits))
                  (loop while (/= bits 0) do
                    (let ((i (+ (* word 64) (ctz 64 bits))))
                      (declare (type (unsigned-byte 32) i))
                      (setq bits (logand bits (- bits 1)))
                      (if (/= (aref *thr-state* i) thread-waiting)
                          (sched-wait-bit-clear i)
                          (when (and (= (aref *thr-wait* i) wait-lock)
                                     (= (aref *k-lock-owner* i) t0)
                                     (< (aref *thr-prio* i) p))
                            (setq p (aref *thr-prio* i))))))))))
        (when (= p (aref *thr-prio* t0)) (return))
        (setf (aref *thr-prio* t0) p)
        (setq *sched-switch* 1)                 ; the order of the ready threads changed
        (setq t0 (if (and (= (aref *thr-state* t0) thread-waiting) (= (aref *thr-wait* t0) wait-lock))
                     (aref *k-lock-owner* t0)
                     thread-max))))
    nil))

(defun mutex-wait (w owner)
  "W waits for OWNER to hand it the mutex: OWNER runs at W's priority if it is better"
  (declare (type (unsigned-byte 32) w owner))
  (setf (aref *k-lock-owner* w) owner)
  (prio-restore owner)
  nil)

(defun mutex-unwait (w)
  "W, which waited for a mutex, stops waiting without it (a timeout): its owner's priority goes back"
  (declare (type (unsigned-byte 32) w))
  (let ((owner (aref *k-lock-owner* w)))
    (setf (aref *k-lock-owner* w) thread-max)
    (prio-restore owner))
  nil)

;;; ---- mutexes -----------------------------------------------------------------------------------

(defun mutex-hand-on-word (addr write-p)
  "the mutex at ADDR goes to its best waiter, or becomes free; writes its word when WRITE-P is 1.
   The waiters left wait for the new owner now, and their priorities go with them; the
   old owner's priority goes back before the new owner wakes"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 8) write-p))
  (let ((n (if (sched-waiting-bits-any-p) (sched-waiter wait-lock addr 2) thread-max)))
    (declare (type (unsigned-byte 32) n))
    (if (= n thread-max)
        (when (/= write-p 0)
          ;; Free the word with a sequentially consistent CAS rather than plain ww32 so a
          ;; lock-free weak Enter/Lock on a weakly ordered host (A64) cannot observe 0
          ;; before the old owner's stores.
          (loop
            (when (word-cas addr (word addr) 0) (return))))
        (let* ((old (aref *k-lock-owner* n))
               (bucket (sched-wait-bucket wait-lock addr))
               (base (ash bucket 2))
               (others 0))
          (declare (type (unsigned-byte 32) old bucket base others))
          (setf (aref *k-lock-owner* n) thread-max)
          ;; Single bucket scan: count remaining waiters on ADDR and reparent their *k-lock-owner* to N
          (dotimes (word 4)
            (let* ((idx (+ base word))
                   (bits (aref *thr-wait-buckets* idx)))
              (declare (type (unsigned-byte 32) idx) (type (unsigned-byte 64) bits))
              (loop while (/= bits 0) do
                (let ((i (+ (* word 64) (ctz 64 bits))))
                  (declare (type (unsigned-byte 32) i))
                  (setq bits (logand bits (- bits 1)))
                  (when (and (/= i n) (= (aref *thr-state* i) thread-waiting)
                             (= (aref *thr-wait* i) wait-lock) (= (aref *thr-wobj* i) addr))
                    (setf (aref *k-lock-owner* i) n)
                    (setq others (+ others 1)))))))
          (when (/= write-p 0)
            (ww32 addr (logior (wrap 32 (aref *thr-warg1* n))
                               (if (> others 0) +handle-wait+ 0))))
          (when (< old thread-max) (prio-restore old))
          (sched-wake n rc-ok)
          (when (or (> others 0) (/= (aref *thr-prio* n) (aref *k-base-prio* n)))
            (prio-restore n)))))
  nil)

(defun mutex-hand-on (addr)
  "the mutex at ADDR goes to its best waiter, or becomes free"
  (declare (type (unsigned-byte 64) addr))
  (mutex-hand-on-word addr 1))

(defun lock-tag-live-p (w)
  "the mutex word W names a thread of ours -> T. A word can name a tag the guest makes
   for itself (its own thread ids), which no thread of ours answers to: waiting for that
   owner to hand the word on would wait forever, so the caller takes it (say-lock-taken)"
  (declare (type (unsigned-byte 32) w))
  (let ((tag (logand w #x3FFFFFFF)))
    (declare (type (unsigned-byte 32) tag))
    (and (/= tag 0) (/= (thread-handle tag) thread-max))))

(defparameter *lock-taken-said* 0)

(defun say-lock-taken (addr w where lr)
  "say, the first few times, that a lock word whose tag names no thread was taken"
  (declare (type (unsigned-byte 64) addr lr) (type (unsigned-byte 32) w))
  (when (< *lock-taken-said* 8)
    (setq *lock-taken-said* (+ *lock-taken-said* 1))
    (host-write-string "nx: note: the lock word ")
    (host-write-hex addr 10)
    (host-write-string " says ")
    (host-write-hex w 8)
    (host-write-string ", whose tag is no thread of ours: taken in ")
    (host-write-string where)
    (host-write-string ", lr ")
    (host-write-hex lr 10)
    (host-newline)))

(defsvc arbitrate-lock
  (let ((r (check-word address)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok) (setq r (check-mapped address 4)))
    (if (/= r rc-ok)
        r
        (progn
          (vm-record-mapped *thr-current* address)
          (let ((w (word address)))
            (declare (type (unsigned-byte 32) w))
            (cond ((and (/= w 0) (not (lock-tag-live-p w)))
                   (say-lock-taken address w "arbitrate-lock" (k-lr *thr-current*))
                   rc-ok)                                                           ; the guest's own tag: take it
                  ((/= w (logior thread-handle +handle-wait+)) rc-ok)               ; unlocked meanwhile: the guest tries again
                  (t (let ((owner (thread-object thread-handle)))
                       (declare (type (unsigned-byte 32) owner))
                       (if (= owner thread-max)
                           rc-invalid-handle
                           (let ((me *thr-current*))
                             (declare (type (unsigned-byte 32) me))
                             (sched-block me wait-lock address 0)
                             (setf (aref *thr-warg1* me) tag)
                             (mutex-wait me owner)
                             rc-ok))))))))))

(defsvc arbitrate-unlock
  (let ((r (check-word address)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok)
        r
        (let ((mr (check-mapped address 4)))
          (declare (type (unsigned-byte 32) mr))
          (when (= mr rc-ok) (vm-record-mapped *thr-current* address))
          ;; the next owner has the mutex whether the word can be written or not ([SCARLETNX] sync.c)
          (mutex-hand-on-word address (if (= mr rc-ok) 1 0))
          mr))))

;;; ---- condition variables ---------------------------------------------------------------------

(defsvc wait-process-wide-key-atomic
  (let ((r (check-word address)) (key (logand cv-key (lognot 3))) (me *thr-current*))
    (declare (type (unsigned-byte 32) r me) (type (unsigned-byte 64) key))
    (cond ((/= r rc-ok) r)
          ((> key (- (aspace-end) 4)) rc-invalid-current-memory)
          (t (let ((key-mapped (vm-mapped key 4))
                   (mr (check-mapped address 4)))
               (declare (type (unsigned-byte 32) mr))
               ;; mark the key before the mutex changes hands where it can be written; hand on either way
               (when key-mapped (ww32 key 1))
               (mutex-hand-on-word address (if (= mr rc-ok) 1 0))
               (cond ((/= mr rc-ok) mr)
                     ((= timeout-ns 0) rc-timed-out)
                     (t (sched-block me wait-cv key (ns-usec timeout-ns))
                        (setf (aref *thr-warg0* me) address (aref *thr-warg1* me) tag)
                        rc-ok)))))))

(defun cv-take-mutex (w)
  "signalled waiter W takes its mutex when it is free, else waits for its owner"
  (declare (type (unsigned-byte 32) w))
  (let ((m (aref *thr-warg0* w)) (tag (wrap 32 (aref *thr-warg1* w))) (old 0) (nv 0))
    (declare (type (unsigned-byte 64) m) (type (unsigned-byte 32) tag old nv))
    (if (not (vm-mapped m 4))
        (sched-wake w rc-invalid-current-memory)
        (progn
          (loop
            (setq old (word m)
                  nv (cond ((= old 0) tag)
                           ((lock-tag-live-p old) (logior old +handle-wait+))
                           (t tag)))            ; a tag no thread of ours: the waiter takes it
            (when (word-cas m old nv) (return)))
          (if (or (= old 0) (not (lock-tag-live-p old)))
              (sched-wake w rc-ok)
              (let ((owner (thread-object (logand old (lognot +handle-wait+)))))
                (declare (type (unsigned-byte 32) owner))
                (if (< owner thread-max)
                    (progn
                      ;; it waits for the owner now, its deadline kept
                      (let ((dl (aref *thr-deadline* w)))
                        (declare (type (unsigned-byte 64) dl))
                        (sched-requeue w wait-lock m)
                        (setf (aref *thr-deadline* w) dl))
                      (mutex-wait w owner))
                    (sched-wake w rc-invalid-state)))))))
  nil)

(defun cv-signal (key count)
  "wake up to COUNT (all when <= 0) waiters on the condition variable's KEY"
  (declare (type (unsigned-byte 64) key) (type (signed-byte 32) count))
  (when (sched-waiting-bits-any-p)
    (let ((n 0))
      (declare (type (signed-byte 32) n))
      (loop
        (when (and (> count 0) (>= n count)) (return))
        (let ((w (sched-waiter wait-cv key 2)))
          (when (= w thread-max) (return))
          (cv-take-mutex w)
          (setq n (+ n 1))))))
  (when (and (or (not (sched-waiting-bits-any-p)) (= (sched-waiters wait-cv key) 0))
             (<= key (- (aspace-end) 4)) (vm-mapped key 4))
    (ww32 key 0))
  nil)

(defsvc signal-process-wide-key
  (cv-signal (logand cv-key (lognot 3)) count))

;;; ---- address arbitration ---------------------------------------------------------------------

(defsvc wait-for-address
  (let ((r (if (= arb-type 3)
               ;; a doubleword: in the space, then 8-aligned (ScarletNX's svc_wait_addr)
               (cond ((> address (- (aspace-end) 8)) rc-invalid-current-memory)
                     ((/= (logand address 7) 0) rc-invalid-address)
                     (t rc-ok))
               (check-word address)))
        (low (sext 32 (wrap 32 value)))                  ; what types 0 to 2 compare with
        (unmet t) (me *thr-current*))
    (declare (type (unsigned-byte 32) r me) (type (signed-byte 32) low))
    (cond ((/= r rc-ok) r)
          ((> arb-type 3) rc-invalid-enum-value)
          ((not (vm-mapped address (if (= arb-type 3) 8 4))) rc-invalid-current-memory)
          (t
           (cond ((= arb-type 3)
                  ;; the table's registers have no place for R5: the calls before type 3 had none
                  (setq unmet (/= (wr64 address)
                                  (if (proc32-p) (logior (wrap 32 value) (ash (wrap 32 (k-reg me 5)) 32)) value))))
                 ((= arb-type 1)
                  (loop
                    (let ((cur (word address)))
                      (declare (type (unsigned-byte 32) cur))
                      (when (>= (sext 32 cur) low) (return))
                      (when (word-cas address cur (wrap 32 (- cur 1)))
                        (setq unmet nil)
                        (return)))))
                 ((= arb-type 2) (setq unmet (/= (sext 32 (word address)) low)))
                 (t (setq unmet (>= (sext 32 (word address)) low))))
           (cond (unmet rc-invalid-state)
                 ((= timeout-ns 0) rc-timed-out)
                 (t (sched-block me wait-addr address (ns-usec timeout-ns)) rc-ok))))))

(defun addr-wake (addr count)
  "wake up to COUNT (all when <= 0) threads waiting on ADDR, by priority"
  (declare (type (unsigned-byte 64) addr) (type (signed-byte 32) count))
  (unless (sched-waiting-bits-any-p) (return-from addr-wake nil))
  (let ((n 0))
    (declare (type (signed-byte 32) n))
    (loop
      (when (and (> count 0) (>= n count)) (return))
      (let ((w (sched-waiter wait-addr addr 2)))
        (when (= w thread-max) (return))
        (sched-wake w rc-ok)
        (setq n (+ n 1))))))

(defun addr-signal (address signal-type value count)
  "SignalToAddress on the checked word at ADDRESS -> the result"
  (declare (type (unsigned-byte 64) address) (type (unsigned-byte 32) signal-type)
           (type (signed-byte 32) value count))
  (let ((v (wrap 32 value)))
    (declare (type (unsigned-byte 32) v))
    (cond ((> signal-type 2) rc-invalid-enum-value)
          ((= signal-type 0) (addr-wake address count) rc-ok)
          ((not (vm-mapped address 4)) rc-invalid-current-memory)
          (t
           (let* ((waiting (if (and (/= signal-type 1) (sched-waiting-bits-any-p))
                               (sched-waiters wait-addr address)
                               0))
                  (nv (cond ((= signal-type 1) (wrap 32 (+ v 1)))
                            ((= waiting 0) (wrap 32 (+ v 1)))
                            ((<= count 0) (wrap 32 (- v 2)))
                            ((<= waiting count) (wrap 32 (- v 1)))
                            (t v))))
             (declare (type (unsigned-byte 32) waiting nv))
             (if (if (= nv v) (= (word address) v) (word-cas address v nv))
                 (progn (when (or (= signal-type 1) (> waiting 0)) (addr-wake address count)) rc-ok)
                 rc-invalid-state))))))

(defsvc signal-to-address
  (let ((r (check-word address)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok) r (addr-signal address signal-type value count))))

;;; ---- WaitSynchronization ---------------------------------------------------------------------

;; what a thread waits on: a thread's slot, SYNC-EVENT + an event's slot,
;; SYNC-SERVER-SESSION + a local session's slot, or SYNC-SERVER-PORT + a local port's slot
(defconstant sync-event #x10000)
(defconstant sync-server-session #x20000)
(defconstant sync-server-port #x30000)
(defconstant sync-none #xFFFFFFFF)

(defun sync-signaled-p (slot)
  "a thread's handle is signaled once it exited"
  (declare (type (unsigned-byte 32) slot))
  (or (= (aref *thr-state* slot) thread-zombie) (= (aref *thr-state* slot) thread-free)))

(defun sync-object (h)
  "the object handle H names that a thread can wait on, or SYNC-NONE"
  (declare (type (unsigned-byte 32) h))
  (let ((slot (thread-object h)))
    (if (/= slot thread-max)
        slot
        (let ((e (handle-object h handle-event)))
          (if (/= e handle-none)
              (+ sync-event e)
              (let ((s (handle-object h handle-server-session)))
                (if (/= s handle-none)
                    (+ sync-server-session s)
                    (let ((p (handle-object h handle-server-port)))
                      (if (/= p handle-none) (+ sync-server-port p) sync-none)))))))))

(defun sync-ready-p (o)
  (declare (type (unsigned-byte 32) o))
  (cond ((< o sync-event) (sync-signaled-p o))
        ((< o sync-server-session) (event-signaled-p (- o sync-event)))
        ((< o sync-server-port) (ksess-signaled-p (- o sync-server-session)))
        (t (kport-signaled-p (- o sync-server-port)))))

(defun sync-snapshot-handles (slot handles n)
  "resolve and snapshot N handles from guest HANDLES into *K-WAIT-OBJS* for thread SLOT"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) handles) (type (signed-byte 32) n))
  (let ((base (* slot +wait-handles-max+)))
    (declare (type (unsigned-byte 32) base))
    (dotimes (i (min (max n 0) +wait-handles-max+))
      (setf (aref *k-wait-objs* (+ base i)) (sync-object (word (+ handles (* 4 i)))))))
  (setf (aref *k-wait-seq* slot) (aref *thr-seq* slot))
  nil)

(defun sync-find-waiter (slot o)
  "first index in thread SLOT's wait handles matching O (using snapshot when current), or -1"
  (declare (type (unsigned-byte 32) slot o))
  (let ((n (aref *thr-warg1* slot))
        (base (* slot +wait-handles-max+))
        (snap (if (= (aref *k-wait-seq* slot) (aref *thr-seq* slot)) 1 0))
        (h (aref *thr-warg0* slot)))
    (declare (type (unsigned-byte 64) n h) (type (unsigned-byte 32) base) (type (unsigned-byte 8) snap))
    (dotimes (i (min n +wait-handles-max+) -1)
      (let ((obj (if (= snap 1)
                     (aref *k-wait-objs* (+ base i))
                     (sync-object (word (+ h (* 4 i)))))))
        (declare (type (unsigned-byte 32) obj))
        (when (= obj o) (return i))))))

(defsvc wait-synchronization
  (let ((bad 0) (hit0 -1) (me *thr-current*) (base (* *thr-current* +wait-handles-max+)))
    (declare (type (unsigned-byte 8) bad) (type (signed-byte 32) hit0) (type (unsigned-byte 32) me base))
    (setq out-index -1)
    (cond ((or (< num-handles 0) (> num-handles 64)) rc-out-of-range)
          ((and (> num-handles 0) (not (vm-mapped handles (* 4 num-handles)))) rc-invalid-pointer)
          (t
           (dotimes (i num-handles)
             (let ((o (sync-object (word (+ handles (* 4 i))))))
               (setf (aref *k-wait-objs* (+ base i)) o)
               (cond ((= o sync-none) (setq bad 1))
                     ((and (< hit0 0) (sync-ready-p o)) (setq hit0 i)))))
           (cond ((= bad 1) rc-invalid-handle)
                 ((>= hit0 0) (setq out-index hit0) rc-ok)
                 ((= timeout-ns 0) rc-timed-out)
                 ((= (aref *k-cancel* me) 1) (setf (aref *k-cancel* me) 0) rc-cancelled)
                 (t (sched-block me wait-sync 0 (ns-usec timeout-ns))
                    (setf (aref *thr-warg0* me) handles (aref *thr-warg1* me) num-handles
                          (aref *k-wait-seq* me) (aref *thr-seq* me))
                    rc-ok))))))

(defun sync-wake (o)
  "object O is signaled: each WaitSynchronization that names it ends, its
   index in X1"
  (declare (type (unsigned-byte 32) o))
  (unless (sched-waiting-bits-any-p) (return-from sync-wake nil))
  (dotimes (word 4)
    (let ((bits (aref *thr-waiting-bits* word)))
      (declare (type (unsigned-byte 64) bits))
      (loop while (/= bits 0) do
        (let ((w (+ (* word 64) (ctz 64 bits))))
          (declare (type (unsigned-byte 32) w))
          (setq bits (logand bits (- bits 1)))
          (if (/= (aref *thr-state* w) thread-waiting)
              (sched-wait-bit-clear w)
              (when (or (= (aref *thr-wait* w) wait-sync)
                        (and (= (aref *thr-wait* w) wait-reply)
                             (or (< o sync-server-session) (>= o sync-server-port))))
                (let ((hit (sync-find-waiter w o)))
                  (declare (type (signed-byte 32) hit))
                  (when (>= hit 0)
                    (k-set-reg w 1 (wrap 64 hit))
                    (sched-wake w rc-ok))))))))))

(defun sync-waiting-event-p (e)
  "T when a waiting thread waits on kernel event E in WaitSynchronization"
  (declare (type (unsigned-byte 32) e))
  (unless (sched-waiting-bits-any-p) (return-from sync-waiting-event-p nil))
  (let ((o (+ sync-event e)))
    (declare (type (unsigned-byte 32) o))
    (dotimes (word 4 nil)
      (let ((bits (aref *thr-waiting-bits* word)))
        (declare (type (unsigned-byte 64) bits))
        (loop while (/= bits 0) do
          (let ((w (+ (* word 64) (ctz 64 bits))))
            (declare (type (unsigned-byte 32) w))
            (setq bits (logand bits (- bits 1)))
            (if (/= (aref *thr-state* w) thread-waiting)
                (sched-wait-bit-clear w)
                (when (and (= (aref *thr-wait* w) wait-sync) (>= (sync-find-waiter w o) 0))
                  (return-from sync-waiting-event-p t)))))))))

;; svcCancelSynchronization (ScarletNX's cancel_sync): the thread's WaitSynchronization ends with Cancelled, its index
;; -1; a thread that does not wait keeps it for its next wait, which a signaled object or a timeout of 0 still ends first
(defsvc cancel-synchronization
  (let ((slot (thread-handle handle)))
    (cond ((= slot thread-max) rc-invalid-handle)
          ((and (= (aref *thr-state* slot) thread-waiting)
                (or (= (aref *thr-wait* slot) wait-sync) (= (aref *thr-wait* slot) wait-reply)))
           (setf (aref *k-cancel* slot) 0)
           (k-set-reg slot 1 #xFFFFFFFF)
           (sched-wake slot rc-cancelled)
           rc-ok)
          (t (setf (aref *k-cancel* slot) 1) rc-ok))))

(defun sync-thread-exited (slot)
  "thread SLOT exited: each wait on it ends"
  (declare (type (unsigned-byte 32) slot))
  (sync-wake slot))
