;;;; sync.lisp - events, mutants, semaphores, timers, keyed events, I/O completion ports, the waits and the alerts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The objects are slots of one table of +SY-MAX+ slots, shared by the kinds (object.lisp): a handle's payload
;;;; is its slot. A slot keeps its kind, its name (UTF-16, case sensitive *(unverified: from the Windows
;;;; documentation of CreateEvent and its kin)*) and its state. The names share one namespace: a name of
;;;; another kind is STATUS_OBJECT_TYPE_MISMATCH, and a name of the same kind is STATUS_OBJECT_NAME_EXISTS
;;;; with the existing object's handle ([WINESRC] server/object.c, create_named_object).
;;;;
;;;; A wait that its objects do not satisfy calls THREAD-BLOCK (thread.lisp). The call is made again when the
;;;; thread is woken or its time runs out, so a wait keeps only its thread's state (SY-TH: busy, deadline,
;;;; alert) and the keyed waiters. Each call checks its objects, its alert and its deadline again.
;;;;
;;;; A timeout is a LARGE_INTEGER (NT-TIMEOUT-USEC). A finite wait of at most 1 us is a poll, so a wait with
;;;; a zero timeout returns STATUS_TIMEOUT at once. A wait without a time limit that THREAD-BLOCK refuses is
;;;; a deadlock: it is said once, and the call returns STATUS_TIMEOUT.
;;;;
;;;; Not here: NtSetIoCompletionEx (a stub), the directories of the object namespace (a named object with a
;;;; root directory is refused), the APC of a timer (refused). See the gap list at the end of the file.

(in-package :os.win32)

(defconstant +sy-max+ 512)                  ; the objects of this file, every kind: one slot each
(defconstant +sy-name-max+ 128)             ; a name's UTF-16 units; a longer name is refused
(defconstant +sy-depth+ 32)                 ; an I/O completion port's packets
(defconstant +sy-th-max+ 64)                ; threads with a wait or an alert state
(defconstant +sy-kw-max+ 64)                ; keyed event waiters
(defconstant +sy-wait-max+ 64)              ; MAXIMUM_WAIT_OBJECTS ([WINESRC] include/winnt.h, a fact)
(defconstant +sy-obj-permanent+ #x10)       ; OBJ_PERMANENT ([WINESRC] include/winternl.h)
(defconstant +sy-status-name-too-long+ #xC0000106)           ; [WINESRC] include/ntstatus.h
(defconstant +sy-status-not-same-object+ #xC00001AC)         ; [WINESRC] include/ntstatus.h
(defconstant +sy-status-invalid-parameter-1+ #xC00000EF)     ; [WINESRC] include/ntstatus.h
(defconstant +sy-status-no-yield+ #x40000024)                ; [WINESRC] include/ntstatus.h
(defconstant +sy-status-invalid-cid+ #xC000000B)             ; [WINESRC] include/ntstatus.h
(defconstant +sy-boot-filetime+ #x01DB5A3C4E8F0000)         ; the FILETIME at the run's start (*(unverified)*: the fixed boot epoch of the brief)
(defconstant +sy-basic-size+ #x38)          ; OBJECT_BASIC_INFORMATION, x64 ([WINESRC] include/winternl.h)
(defconstant +sy-type-info-size+ #x68)      ; OBJECT_TYPE_INFORMATION's fixed part, x64 *(unverified: its size from the field list)*

(declaim (type (simple-array u8 (#.+sy-max+)) *sy-used* *sy-kind* *sy-perm* *sy-active*)
         (type (simple-array u32 (#.+sy-max+)) *sy-nlen* *sy-state* *sy-aux* *sy-aux2* *sy-period*
               *sy-qhead* *sy-qcount*)
         (type (simple-array u64 (#.+sy-max+)) *sy-due*)
         (type (simple-array u16 (#.(* +sy-max+ +sy-name-max+))) *sy-name*)
         (type (simple-array u64 (#.(* +sy-max+ +sy-depth+))) *pk-key* *pk-apc* *pk-info*)
         (type (simple-array u32 (#.(* +sy-max+ +sy-depth+))) *pk-status*)
         (type (simple-array u32 (#.+sy-th-max+)) *sy-th-tid*)
         (type (simple-array u8 (#.+sy-th-max+)) *sy-th-used* *sy-th-alert* *sy-th-busy*)
         (type (simple-array u64 (#.+sy-th-max+)) *sy-th-dl*)
         (type (simple-array u8 (#.+sy-kw-max+)) *sy-kw-used* *sy-kw-rel*)
         (type (simple-array u32 (#.+sy-kw-max+)) *sy-kw-tid*)
         (type (simple-array u64 (#.+sy-kw-max+)) *sy-kw-key*)
         (type (simple-array u64 (#.+sy-wait-max+)) *sy-wt-h*)
         (type (simple-array u32 (#.+sy-wait-max+)) *sy-wt-slot*)
         (type u32 *sy-found* *sy-cur* *sy-new*))

(defparameter *sy-used* (make-array +sy-max+ :element-type 'u8 :initial-element 0))
(defparameter *sy-kind* (make-array +sy-max+ :element-type 'u8 :initial-element 0))
(defparameter *sy-perm* (make-array +sy-max+ :element-type 'u8 :initial-element 0))
(defparameter *sy-active* (make-array +sy-max+ :element-type 'u8 :initial-element 0))
(defparameter *sy-nlen* (make-array +sy-max+ :element-type 'u32 :initial-element 0))
;; the state: an event's signalled flag, a mutant's count, a semaphore's count, a timer's signalled flag
(defparameter *sy-state* (make-array +sy-max+ :element-type 'u32 :initial-element 0))
;; the kind's second word: an event's or a timer's type (1 synchronisation), a mutant's owner thread, a
;; semaphore's maximum, a completion port's concurrency
(defparameter *sy-aux* (make-array +sy-max+ :element-type 'u32 :initial-element 0))
(defparameter *sy-aux2* (make-array +sy-max+ :element-type 'u32 :initial-element 0))   ; a mutant's abandoned flag
(defparameter *sy-period* (make-array +sy-max+ :element-type 'u32 :initial-element 0)) ; a timer's period, ms
(defparameter *sy-due* (make-array +sy-max+ :element-type 'u64 :initial-element 0))    ; a timer's due time, host usec
(defparameter *sy-qhead* (make-array +sy-max+ :element-type 'u32 :initial-element 0))
(defparameter *sy-qcount* (make-array +sy-max+ :element-type 'u32 :initial-element 0))
(defparameter *sy-name* (make-array (* +sy-max+ +sy-name-max+) :element-type 'u16 :initial-element 0))
(defparameter *pk-key* (make-array (* +sy-max+ +sy-depth+) :element-type 'u64 :initial-element 0))
(defparameter *pk-apc* (make-array (* +sy-max+ +sy-depth+) :element-type 'u64 :initial-element 0))
(defparameter *pk-status* (make-array (* +sy-max+ +sy-depth+) :element-type 'u32 :initial-element 0))
(defparameter *pk-info* (make-array (* +sy-max+ +sy-depth+) :element-type 'u64 :initial-element 0))
(defparameter *sy-th-tid* (make-array +sy-th-max+ :element-type 'u32 :initial-element 0))
(defparameter *sy-th-used* (make-array +sy-th-max+ :element-type 'u8 :initial-element 0))
(defparameter *sy-th-alert* (make-array +sy-th-max+ :element-type 'u8 :initial-element 0))
(defparameter *sy-th-busy* (make-array +sy-th-max+ :element-type 'u8 :initial-element 0))  ; 1: a wait is blocked
(defparameter *sy-th-dl* (make-array +sy-th-max+ :element-type 'u64 :initial-element 0))   ; its deadline, host usec, 0 none
(defparameter *sy-kw-used* (make-array +sy-kw-max+ :element-type 'u8 :initial-element 0))
(defparameter *sy-kw-rel* (make-array +sy-kw-max+ :element-type 'u8 :initial-element 0))
(defparameter *sy-kw-tid* (make-array +sy-kw-max+ :element-type 'u32 :initial-element 0))
(defparameter *sy-kw-key* (make-array +sy-kw-max+ :element-type 'u64 :initial-element 0))
(defparameter *sy-wt-h* (make-array +sy-wait-max+ :element-type 'u64 :initial-element 0))
(defparameter *sy-wt-slot* (make-array +sy-wait-max+ :element-type 'u32 :initial-element 0))
(defparameter *sy-found* 0)
(defparameter *sy-cur* 0)
(defparameter *sy-new* 0)
(defparameter *sy-said-deadlock* 0)

(defun sy-reset ()
  "no object, no thread state and no keyed waiter is left (a boot)"
  (dotimes (i +sy-max+) (sy-free i))
  (dotimes (i +sy-th-max+)
    (setf (aref *sy-th-used* i) 0 (aref *sy-th-busy* i) 0 (aref *sy-th-alert* i) 0 (aref *sy-th-dl* i) 0))
  (dotimes (i +sy-kw-max+) (setf (aref *sy-kw-used* i) 0 (aref *sy-kw-rel* i) 0))
  nil)

;;; ---- the slots and the names ---------------------------------------------------------------------------

(defmacro sy-put-wide (at s)
  "the ASCII literal S as UTF-16 units at AT -> its length"
  (let ((a (gensym "AT")))
    `(let ((,a ,at))
       ,@(loop for c across s for k from 0
               collect `(mem-write 16 (+ ,a ,(* 2 k)) ,(char-code c) :le))
       ,(length s))))

(defmacro sy-use (&rest vars)
  "the arguments VARS are not used by this body"
  `(progn ,@vars nil))

(defun sy-flag (x)
  "a BOOLEAN argument (its low byte) -> 1 or 0"
  (declare (type u64 x))
  (if (= (logand x #xFF) 0) 0 1))

(defun sy-kind-p (k)
  "the kind K is one of this file's -> 1, else 0"
  (declare (type u32 k))
  (if (or (= k +obj-event+) (= k +obj-mutant+) (= k +obj-semaphore+) (= k +obj-timer+)
          (= k +obj-keyed-event+) (= k +obj-iocp+))
      1
      0))

(defun sy-free (idx)
  "slot IDX is free"
  (declare (type u32 idx))
  (setf (aref *sy-used* idx) 0 (aref *sy-kind* idx) 0 (aref *sy-perm* idx) 0 (aref *sy-nlen* idx) 0
        (aref *sy-state* idx) 0 (aref *sy-aux* idx) 0 (aref *sy-aux2* idx) 0 (aref *sy-active* idx) 0
        (aref *sy-due* idx) 0 (aref *sy-period* idx) 0 (aref *sy-qhead* idx) 0 (aref *sy-qcount* idx) 0)
  nil)

(defun sy-alloc (kind)
  "a free slot for an object of KIND (its fields reset) -> the slot, +SY-MAX+ when none is free"
  (declare (type u32 kind))
  (let ((r +sy-max+))
    (declare (type u32 r))
    (dotimes (i +sy-max+)
      (when (and (= r +sy-max+) (= (aref *sy-used* i) 0))
        (setq r i)))
    (when (< r +sy-max+)
      (sy-free r)
      (setf (aref *sy-used* r) 1 (aref *sy-kind* r) kind))
    r))

(defun sy-name-eq (idx at n)
  "the name of slot IDX is the N UTF-16 units at AT (case sensitive)"
  (declare (type u32 idx n) (type u64 at))
  (let ((same 1))
    (declare (type u32 same))
    (when (/= (aref *sy-nlen* idx) n) (setq same 0))
    (dotimes (k n)
      (when (/= (aref *sy-name* (+ (* idx +sy-name-max+) k)) (mem-read 16 (+ at (* 2 k)) :le))
        (setq same 0)))
    (= same 1)))

(defun sy-find (at n)
  "the slot of the live object named by the N UTF-16 units at AT, +SY-MAX+ when none"
  (declare (type u64 at) (type u32 n))
  (let ((r +sy-max+))
    (declare (type u32 r))
    (dotimes (i +sy-max+)
      (when (and (= r +sy-max+) (= (aref *sy-used* i) 1) (> n 0) (sy-name-eq i at n))
        (setq r i)))
    r))

(defun sy-name-store (idx at n)
  "the N UTF-16 units at AT are the name of slot IDX"
  (declare (type u32 idx n) (type u64 at))
  (setf (aref *sy-nlen* idx) n)
  (dotimes (k n)
    (setf (aref *sy-name* (+ (* idx +sy-name-max+) k)) (mem-read 16 (+ at (* 2 k)) :le)))
  nil)

(defun sy-lookup (attr kind)
  "the named object OBJECT_ATTRIBUTES ATTR names: *SY-FOUND* its slot (+SY-MAX+: none), of KIND or not -> 0,
   or the NTSTATUS of an error (a name of another kind: STATUS_OBJECT_TYPE_MISMATCH)"
  (declare (type u64 attr) (type u32 kind))
  (let ((us (oa-name attr)) (n 0) (st 0))
    (declare (type u64 us) (type u32 n st))
    (setq *sy-found* +sy-max+)
    (when (/= us 0)
      (setq n (floor (ustr-len us) 2))
      (cond ((= n 0) nil)
            ((and (/= attr 0) (/= (oa-root attr) 0))
             (say 0 "win32: a named object in a root directory: not implemented")
             (setq st +status-not-implemented+))
            ((> n +sy-name-max+) (setq st +sy-status-name-too-long+))
            (t (setq *sy-found* (sy-find (ustr-buf us) n))
               (when (and (< *sy-found* +sy-max+) (/= (aref *sy-kind* *sy-found*) kind))
                 (setq st +status-object-type-mismatch+)))))
    st))

(defun sy-check (h kind)
  "the handle H names an object of KIND -> 0, else STATUS_INVALID_HANDLE or STATUS_OBJECT_TYPE_MISMATCH"
  (declare (type u64 h) (type u32 kind))
  (let ((k (obj-kind h)))
    (cond ((= k 0) +status-invalid-handle+)
          ((= k kind) 0)
          (t +status-object-type-mismatch+))))

(defun sy-create (kind attr access handle)
  "NtCreate* of KIND: the object of ATTR's name (a new one or the existing one) gets a handle at HANDLE. *SY-NEW*
   is 1 when the object is new and *SY-CUR* is its slot (the caller sets its fields). An existing name gives
   STATUS_OBJECT_NAME_EXISTS with its handle ([WINESRC] server/object.c, create_named_object)"
  (declare (type u32 kind) (type u64 attr access handle))
  (setq *sy-new* 0)
  (let ((st (sy-lookup attr kind)))
    (declare (type u32 st))
    (cond ((/= st 0) st)
          ((< *sy-found* +sy-max+)
           (let ((h (obj-new kind *sy-found* (wrap 32 access))))
             (setq *sy-cur* *sy-found*)
             (if (= h 0)
                 +status-insufficient-resources+
                 (progn (put-u64 handle h) +status-object-name-exists+))))
          (t (let ((idx (sy-alloc kind)))
               (declare (type u32 idx))
               (if (= idx +sy-max+)
                   +status-insufficient-resources+
                   (let ((us (oa-name attr)) (h 0))
                     (declare (type u64 us h))
                     (when (/= us 0)
                       (sy-name-store idx (ustr-buf us) (floor (ustr-len us) 2)))
                     (when (/= (logand (oa-attributes attr) +sy-obj-permanent+) 0)
                       (setf (aref *sy-perm* idx) 1))
                     (setq h (obj-new kind idx (wrap 32 access)))
                     (cond ((= h 0) (sy-free idx) +status-insufficient-resources+)
                           (t (put-u64 handle h)
                              (setq *sy-cur* idx *sy-new* 1)
                              +status-success+)))))))))

(defun sy-open (kind attr access handle)
  "NtOpen* of KIND: the object named by ATTR gets a handle at HANDLE"
  (declare (type u32 kind) (type u64 attr access handle))
  (let ((st (sy-lookup attr kind)))
    (declare (type u32 st))
    (cond ((/= st 0) st)
          ((= *sy-found* +sy-max+)
           (if (or (= attr 0) (= (oa-name attr) 0) (= (ustr-len (oa-name attr)) 0))
               +status-object-name-invalid+
               +status-object-name-not-found+))
          (t (let ((h (obj-new kind *sy-found* (wrap 32 access))))
               (if (= h 0)
                   +status-insufficient-resources+
                   (progn (put-u64 handle h) +status-success+)))))))

(defun sync-release (kind payload)
  "the last handle to the object in slot PAYLOAD of KIND closed: the slot is free, unless the object is permanent"
  (declare (type u32 kind payload))
  (when (and (< payload +sy-max+) (= (aref *sy-kind* payload) kind) (= (aref *sy-perm* payload) 0))
    (sy-free payload))
  nil)

;;; ---- the time ----------------------------------------------------------------------------------------------

(defun nt-timeout-usec (at)
  "the LARGE_INTEGER timeout at AT -> the microseconds it gives: 0 when AT is 0 (no time limit); a negative value
   is a relative time, a positive one an absolute system time (a FILETIME: +SY-BOOT-FILETIME+ plus 10 times the
   host clock at the run's start). A finite time is at least 1 us: 1 is the poll, a time that is past or 0
   [WINESRC] dlls/ntdll/unix/sync.c, get_absolute_timeout (the relative and absolute forms)"
  (declare (type u64 at))
  (if (= at 0)
      0
      (let* ((v (mem-read 64 at :le)) (us 0))
        (declare (type u64 v us))
        (if (>= v #x8000000000000000)
            (setq us (floor (wrap 64 (- 0 v)) 10))
            (let ((now (+ +sy-boot-filetime+ (* 10 (w32-usec)))))
              (declare (type u64 now))
              (setq us (if (> v now) (floor (- v now) 10) 0))))
        (if (< us 1) 1 us))))

(defun sy-poll (idx)
  "a timer whose due time has come is signalled; its period runs on from the due time, a timer with no period
   stops [WINESRC] server/timer.c, timer_expire (the period in ms)"
  (declare (type u32 idx))
  (when (and (= (aref *sy-kind* idx) +obj-timer+) (= (aref *sy-active* idx) 1))
    (let ((now (w32-usec)))
      (declare (type u64 now))
      (when (>= now (aref *sy-due* idx))
        (setf (aref *sy-state* idx) 1)
        (cond ((> (aref *sy-period* idx) 0)
               (setf (aref *sy-due* idx) (wrap 64 (+ (aref *sy-due* idx) (* 1000 (aref *sy-period* idx)))))
               (when (<= (aref *sy-due* idx) now)
                 (setf (aref *sy-due* idx) (wrap 64 (+ now (* 1000 (aref *sy-period* idx)))))))
              (t (setf (aref *sy-active* idx) 0))))))
  nil)

;;; ---- the signals: an object that a wait can take ----------------------------------------------------------

(defun sy-ready (idx tid)
  "the object in slot IDX can be taken by thread TID now -> 1, else 0 [WINESRC] server/event.c, server/mutex.c,
   server/semaphore.c (a mutant is free or owned by the thread; a semaphore has a count)"
  (declare (type u32 idx tid))
  (sy-poll idx)
  (let ((k (aref *sy-kind* idx)) (r 0))
    (declare (type u32 k r))
    (cond ((= k +obj-event+) (when (= (aref *sy-state* idx) 1) (setq r 1)))
          ((= k +obj-mutant+)
           (when (or (= (aref *sy-state* idx) 0) (= (aref *sy-aux* idx) tid)) (setq r 1)))
          ((= k +obj-semaphore+) (when (> (aref *sy-state* idx) 0) (setq r 1)))
          ((= k +obj-timer+) (when (= (aref *sy-state* idx) 1) (setq r 1))))
    r))

(defun sy-take (idx tid)
  "the object in slot IDX, ready for TID, is taken: an auto-reset event is reset, a mutant is owned (its count
   up), a semaphore's count goes down, a synchronisation timer is reset -> 1 when it was an abandoned mutant"
  (declare (type u32 idx tid))
  (let ((k (aref *sy-kind* idx)) (ab 0))
    (declare (type u32 k ab))
    (cond ((= k +obj-event+)
           (when (= (aref *sy-aux* idx) 1) (setf (aref *sy-state* idx) 0)))
          ((= k +obj-mutant+)
           (when (= (aref *sy-state* idx) 0) (setf (aref *sy-aux* idx) tid))
           (setf (aref *sy-state* idx) (wrap 32 (+ (aref *sy-state* idx) 1)))
           (when (= (aref *sy-aux2* idx) 1)
             (setf (aref *sy-aux2* idx) 0)
             (setq ab 1)))
          ((= k +obj-semaphore+)
           (setf (aref *sy-state* idx) (- (aref *sy-state* idx) 1)))
          ((= k +obj-timer+)
           (when (= (aref *sy-aux* idx) 1) (setf (aref *sy-state* idx) 0))))
    ab))

(defun sy-abandon-mutants (tid)
  "every mutant owned by exiting thread TID is abandoned: count 0, owner 0, abandoned flag 1; waiters woken
   [WINESRC] server/mutex.c, abandon_mutexes"
  (declare (type u32 tid))
  (let ((woke 0))
    (declare (type u32 woke))
    (dotimes (idx +sy-max+)
      (when (and (= (aref *sy-used* idx) 1)
                 (= (aref *sy-kind* idx) +obj-mutant+)
                 (> (aref *sy-state* idx) 0)
                 (= (aref *sy-aux* idx) tid))
        (setf (aref *sy-state* idx) 0
              (aref *sy-aux* idx) 0
              (aref *sy-aux2* idx) 1)
        (setq woke 1)))
    (when (= woke 1) (thread-wake +wait-objects+ 0)))
  nil)

;;; ---- the threads' wait and alert states ---------------------------------------------------------------------

(defun sy-th (tid)
  "the wait and alert state of thread TID: its slot, +SY-TH-MAX+ when no slot is free"
  (declare (type u32 tid))
  (let ((r +sy-th-max+))
    (declare (type u32 r))
    (dotimes (i +sy-th-max+)
      (when (and (= r +sy-th-max+) (= (aref *sy-th-used* i) 1) (= (aref *sy-th-tid* i) tid))
        (setq r i)))
    (dotimes (i +sy-th-max+)
      (when (and (= r +sy-th-max+) (= (aref *sy-th-used* i) 0))
        (setf (aref *sy-th-used* i) 1 (aref *sy-th-tid* i) tid (aref *sy-th-alert* i) 0
              (aref *sy-th-busy* i) 0 (aref *sy-th-dl* i) 0)
        (setq r i)))
    r))

(defun sy-done (tid)
  "thread TID's call is complete: no wait of it is blocked"
  (declare (type u32 tid))
  (let ((s (sy-th tid)))
    (when (< s +sy-th-max+) (setf (aref *sy-th-busy* s) 0 (aref *sy-th-dl* s) 0)))
  nil)

(defun sy-alert-take (tid)
  "thread TID's alert is pending: it is taken -> 1, else 0"
  (declare (type u32 tid))
  (let ((s (sy-th tid)) (r 0))
    (declare (type u32 s r))
    (when (and (< s +sy-th-max+) (= (aref *sy-th-alert* s) 1))
      (setf (aref *sy-th-alert* s) 0)
      (setq r 1))
    r))

(defun sy-alert (tid)
  "thread TID is alerted: the alert stays until a wait or a test takes it; the thread's waits run again"
  (declare (type u32 tid))
  (let ((s (sy-th tid)))
    (when (< s +sy-th-max+) (setf (aref *sy-th-alert* s) 1)))
  (thread-wake +wait-alert+ tid)
  (thread-wake +wait-objects+ 0)
  +status-success+)

;; [WINE1123] dlls/ntdll/unix/sync.c, NtAlertThreadByThreadId: any thread of the process, the caller's or another's:
;; its alert set and its wait for it ended; a TID that names no thread is STATUS_INVALID_CID
(defun sy-alert-thread (tid)
  (declare (type u64 tid))
  (if (< (thread-index-of tid) +max-threads+)
      (sy-alert (wrap 32 tid))
      +sy-status-invalid-cid+))

(defun sy-block-go (kind obj tid s now lim)
  "thread TID (slot S) blocks on (KIND OBJ) for what is left of its deadline, or LIM when that is sooner -> 1 when
   it blocked, else 0 (its state is reset; a wait without a time limit that cannot block is said once)"
  (declare (type u32 kind tid s) (type u64 obj now lim))
  (let* ((dl (aref *sy-th-dl* s)) (left 0) (r 0))
    (declare (type u64 dl left) (type u32 r))
    (setq left (if (= dl 0) 0 (- dl now)))
    (when (and (/= lim 0) (or (= left 0) (< lim left)))
      (setq left lim))
    (setq r (thread-block kind obj left))
    (cond ((= r 1) 1)
          (t (sy-done tid)
             (when (and (= dl 0) (= lim 0) (= *sy-said-deadlock* 0))
               (setq *sy-said-deadlock* 1)
               (say 0 "win32: a wait with no time limit cannot block (no other thread can run): a deadlock, STATUS_TIMEOUT"))
             0))))

(defun sy-block (kind obj tid us lim)
  "the first call that does not satisfy a wait blocks thread TID on (KIND OBJ) (US: NT-TIMEOUT-USEC, 0 none; LIM:
   the time to a timer, 0 none). A call made again checks the deadline: when it has passed (or THREAD-TIMED-OUT-P
   is true) the wait ends -> 0. A poll (US 1) ends at once -> 0. Otherwise -> 1 (the thread is blocked; its call
   is made again) or 0 (it cannot block)"
  (declare (type u32 kind tid) (type u64 obj us lim))
  (let* ((s (sy-th tid)) (now (w32-usec)))
    (declare (type u32 s) (type u64 now))
    (cond ((= s +sy-th-max+) 0)
          ((= (aref *sy-th-busy* s) 0)
           (cond ((= us 1) 0)
                 (t (setf (aref *sy-th-busy* s) 1
                          (aref *sy-th-dl* s) (if (= us 0) 0 (wrap 64 (+ now us))))
                    (sy-block-go kind obj tid s now lim))))
          ((and (/= (aref *sy-th-dl* s) 0)
                (or (thread-timed-out-p) (>= now (aref *sy-th-dl* s))))
           (sy-done tid)
           0)
          (t (sy-block-go kind obj tid s now lim)))))

(defun sy-timer-lim (n)
  "the time until the first unsignalled timer of the N slots in *SY-WT-SLOT* is due (at least 1 us), 0 none"
  (declare (type u32 n))
  (let ((r 0) (now (w32-usec)))
    (declare (type u64 r now))
    (dotimes (i n)
      (let ((idx (aref *sy-wt-slot* i)))
        (declare (type u32 idx))
        (when (and (= (aref *sy-kind* idx) +obj-timer+) (= (aref *sy-active* idx) 1) (= (aref *sy-state* idx) 0))
          (let ((left (if (> (aref *sy-due* idx) now) (- (aref *sy-due* idx) now) 1)))
            (declare (type u64 left))
            (when (or (= r 0) (< left r)) (setq r left))))))
    r))

;;; ---- the waits on objects ----------------------------------------------------------------------------------

(defun sy-wait (n waitall alertable at)
  "the wait on the N handles in *SY-WT-H*: WAITALL 1 for every object, 0 for one; ALERTABLE 1: a pending alert ends
   the wait with STATUS_ALERTED; AT: the timeout's address (0 none). A satisfied wait takes its objects -> the
   NTSTATUS (STATUS_WAIT_0 + index, or STATUS_ABANDONED_WAIT_0 for an abandoned mutant)
   [WINESRC] dlls/ntdll/unix/sync.c, NtWaitForMultipleObjects and NtWaitForSingleObject"
  (declare (type u32 n waitall alertable) (type u64 at))
  (let ((tid (thread-current)) (st 0))
    (declare (type u32 tid st))
    (if (or (= n 0) (> n +sy-wait-max+))
        (setq st +status-invalid-parameter+)
        (dotimes (i n)
          (when (= st 0)
            (let* ((h (aref *sy-wt-h* i)) (k (obj-kind h)))
              (declare (type u32 k))
              (cond ((= k 0) (setq st +status-invalid-handle+))
                    ((or (= k +obj-event+) (= k +obj-mutant+) (= k +obj-semaphore+) (= k +obj-timer+))
                     (setf (aref *sy-wt-slot* i) (obj-payload h)))
                    ((or (= k +obj-keyed-event+) (= k +obj-iocp+))
                     (setq st +status-object-type-mismatch+))
                    (t (say 0 "win32: a wait on a handle of kind " (udec k) ": not implemented")
                       (setq st +status-not-implemented+)))))))
    (cond ((/= st 0) st)
          ((and (= alertable 1) (= (sy-alert-take tid) 1)) (sy-done tid) +status-alerted+)
          (t (let ((sat 0) (res 0) (ok 1) (ab 0) (pick n))
               (declare (type u32 sat res ok ab pick))
               (if (= waitall 1)
                   (progn
                     (dotimes (i n)
                       (when (= (sy-ready (aref *sy-wt-slot* i) tid) 0) (setq ok 0)))
                     (when (= ok 1)
                       (dotimes (i n)
                         (when (= (sy-take (aref *sy-wt-slot* i) tid) 1) (setq ab 1)))
                       (setq sat 1 res (if (= ab 1) +status-abandoned-wait-0+ +status-wait-0+))))
                   (progn
                     (dotimes (i n)
                       (when (and (= pick n) (= (sy-ready (aref *sy-wt-slot* i) tid) 1))
                         (setq pick i)))
                     (when (< pick n)
                       (setq ab (sy-take (aref *sy-wt-slot* pick) tid)
                             sat 1
                             res (if (= ab 1) (+ +status-abandoned-wait-0+ pick) pick)))))
               (cond ((= sat 1) (sy-done tid) res)
                     (t (let ((us (nt-timeout-usec at)))
                          (declare (type u64 us))
                          (if (= (sy-block +wait-objects+ 0 tid us (sy-timer-lim n)) 1)
                              +status-success+
                              +status-timeout+)))))))))

;;; ---- keyed events ([WINESRC] dlls/ntdll/unix/sync.c, NtWaitForKeyedEvent and NtReleaseKeyedEvent) ----

(defun sy-kw-find (tid)
  "the keyed waiter of thread TID, +SY-KW-MAX+ when none"
  (declare (type u32 tid))
  (let ((r +sy-kw-max+))
    (declare (type u32 r))
    (dotimes (i +sy-kw-max+)
      (when (and (= r +sy-kw-max+) (= (aref *sy-kw-used* i) 1) (= (aref *sy-kw-tid* i) tid))
        (setq r i)))
    r))

(defun sy-kw-drop (tid)
  "the keyed waiter of thread TID is gone"
  (declare (type u32 tid))
  (let ((w (sy-kw-find tid)))
    (when (< w +sy-kw-max+)
      (setf (aref *sy-kw-used* w) 0 (aref *sy-kw-rel* w) 0)))
  nil)

(defun sy-keyed-check (h)
  "the keyed event handle H: 0 is the process's default keyed event, else it names a keyed event -> 0 or the status"
  (declare (type u64 h))
  (if (= h 0) 0 (sy-check h +obj-keyed-event+)))

(defun sy-keyed-wait (key alertable at)
  "the thread waits for a release of KEY (its waiter entry), until its time -> the NTSTATUS"
  (declare (type u64 key at) (type u32 alertable))
  (let* ((tid (thread-current)) (s (sy-th tid))
         (busy (if (< s +sy-th-max+) (aref *sy-th-busy* s) 0))
         (w (sy-kw-find tid))
         (us (nt-timeout-usec at)))
    (declare (type u32 tid s busy w) (type u64 us))
    (cond ((and (= busy 0) (= alertable 1) (= (sy-alert-take tid) 1)) (sy-done tid) +status-alerted+)
          ((= busy 0)
           (let ((f +sy-kw-max+))
             (declare (type u32 f))
             (dotimes (i +sy-kw-max+)
               (when (and (= f +sy-kw-max+) (= (aref *sy-kw-used* i) 0)) (setq f i)))
             (cond ((= f +sy-kw-max+) +status-insufficient-resources+)
                   ((= us 1) +status-timeout+)
                   (t (setf (aref *sy-kw-used* f) 1 (aref *sy-kw-tid* f) tid
                            (aref *sy-kw-key* f) key (aref *sy-kw-rel* f) 0)
                      (if (= (sy-block +wait-keyed+ key tid us 0) 1)
                          +status-success+
                          (progn (sy-kw-drop tid) +status-timeout+))))))
          ((and (/= w +sy-kw-max+) (= (aref *sy-kw-rel* w) 1))
           (sy-kw-drop tid) (sy-done tid) +status-success+)
          ((= (sy-block +wait-keyed+ key tid us 0) 1) +status-success+)
          (t (sy-kw-drop tid) +status-timeout+))))

(defun sy-keyed-release (key at)
  "a waiter of KEY is released (it is woken) -> STATUS_SUCCESS. With no waiter, the releaser would block: this
   returns STATUS_TIMEOUT (a deadlock is said when there is no time limit)"
  (declare (type u64 key at))
  (let ((w +sy-kw-max+))
    (declare (type u32 w))
    (dotimes (i +sy-kw-max+)
      (when (and (= w +sy-kw-max+) (= (aref *sy-kw-used* i) 1) (= (aref *sy-kw-rel* i) 0)
                 (= (aref *sy-kw-key* i) key))
        (setq w i)))
    (cond ((< w +sy-kw-max+)
           (setf (aref *sy-kw-rel* w) 1)
           (thread-wake +wait-keyed+ key)
           +status-success+)
          (t (when (= (nt-timeout-usec at) 0)
               (say 0 "win32: NtReleaseKeyedEvent with no waiter and no time limit: a deadlock, STATUS_TIMEOUT"))
             +status-timeout+))))

;;; ---- I/O completion ports ([WINESRC] dlls/ntdll/unix/sync.c, NtRemoveIoCompletion) ---------------------------

(defun sy-io-put (idx key apc status info)
  "a packet (KEY APC STATUS INFO) is queued on the port in slot IDX -> 1, or 0 when its queue is full"
  (declare (type u32 idx status) (type u64 key apc info))
  (if (>= (aref *sy-qcount* idx) +sy-depth+)
      0
      (let ((p (+ (* idx +sy-depth+) (mod (+ (aref *sy-qhead* idx) (aref *sy-qcount* idx)) +sy-depth+))))
        (declare (type u32 p))
        (setf (aref *pk-key* p) key (aref *pk-apc* p) apc (aref *pk-status* p) status (aref *pk-info* p) info)
        (setf (aref *sy-qcount* idx) (+ (aref *sy-qcount* idx) 1))
        1)))

(defun sy-io-pop (idx)
  "the oldest packet of the port in slot IDX is taken out -> its index in the packet tables"
  (declare (type u32 idx))
  (let* ((q (aref *sy-qhead* idx)) (p (+ (* idx +sy-depth+) q)))
    (declare (type u32 q p))
    (setf (aref *sy-qhead* idx) (mod (+ q 1) +sy-depth+)
          (aref *sy-qcount* idx) (- (aref *sy-qcount* idx) 1))
    p))

;;; ---- NtQueryObject ([WINESRC] include/winternl.h, OBJECT_BASIC_INFORMATION, OBJECT_NAME_INFORMATION,
;;; OBJECT_TYPE_INFORMATION) -----------------------------------------------------------------------------------

(defun sy-type-len (kind)
  "the length in UTF-16 units of the type name of KIND (the name of a kind's object type)"
  (declare (type u32 kind))
  (cond ((= kind +obj-event+) 5)
        ((= kind +obj-mutant+) 6)
        ((= kind +obj-semaphore+) 9)
        ((= kind +obj-timer+) 5)
        ((= kind +obj-keyed-event+) 10)
        ((= kind +obj-iocp+) 12)
        (t 0)))

(defun sy-type-write (kind ptr)
  "the type name of KIND as OBJECT_TYPE_INFORMATION at PTR (its UNICODE_STRING, the characters after the fixed
   part) -> the length in units"
  (declare (type u32 kind) (type u64 ptr))
  (let ((n (cond ((= kind +obj-event+) (sy-put-wide (+ ptr +sy-type-info-size+) "Event"))
                 ((= kind +obj-mutant+) (sy-put-wide (+ ptr +sy-type-info-size+) "Mutant"))
                 ((= kind +obj-semaphore+) (sy-put-wide (+ ptr +sy-type-info-size+) "Semaphore"))
                 ((= kind +obj-timer+) (sy-put-wide (+ ptr +sy-type-info-size+) "Timer"))
                 ((= kind +obj-keyed-event+) (sy-put-wide (+ ptr +sy-type-info-size+) "KeyedEvent"))
                 ((= kind +obj-iocp+) (sy-put-wide (+ ptr +sy-type-info-size+) "IoCompletion"))
                 (t 0))))
    (declare (type u32 n))
    (mem-write 16 ptr (* 2 n) :le)
    (mem-write 16 (+ ptr 2) (* 2 n) :le)
    (mem-write 64 (+ ptr 8) (+ ptr +sy-type-info-size+) :le)
    n))

(defun sy-query-object (h cls ptr len retlen)
  "NtQueryObject of handle H of this file's kinds: class 0 the basic information, 1 the name, 2 the type"
  (declare (type u64 h ptr retlen) (type u32 cls len))
  (let* ((k (obj-kind h)) (idx (obj-payload h)) (named (aref *sy-nlen* idx)) (need 0))
    (declare (type u32 k idx named need))
    (cond ((= k 0) +status-invalid-handle+)
          ((= (sy-kind-p k) 0)
           (say 0 "win32: NtQueryObject of a handle of kind " (udec k) ": not implemented")
           +status-not-implemented+)
          ((= cls 0)
           (setq need +sy-basic-size+)
           (cond ((< len need) (put-u32 retlen need) +status-info-length-mismatch+)
                 (t (guest-zero ptr need)
                    (mem-write 32 ptr (if (= (aref *sy-perm* idx) 1) +sy-obj-permanent+ 0) :le)
                    (mem-write 32 (+ ptr 4) (aref *obj-access* (obj-slot h)) :le)
                    (mem-write 32 (+ ptr 8) (obj-refs k idx) :le)
                    (mem-write 32 (+ ptr #xC) (obj-refs k idx) :le)
                    (mem-write 32 (+ ptr #x24) (if (= named 0) 0 (+ 16 (* 2 named))) :le)
                    (mem-write 32 (+ ptr #x28) (+ +sy-type-info-size+ (* 2 (sy-type-len k))) :le)
                    (put-u32 retlen need)
                    +status-success+)))
          ((= cls 1)
           (setq need (+ 16 (* 2 named)))
           (cond ((< len need) (put-u32 retlen need) +status-info-length-mismatch+)
                 (t (mem-write 16 ptr (* 2 named) :le)
                    (mem-write 16 (+ ptr 2) (* 2 named) :le)
                    (mem-write 64 (+ ptr 8) (+ ptr 16) :le)
                    (dotimes (i named)
                      (mem-write 16 (+ ptr 16 (* 2 i)) (aref *sy-name* (+ (* idx +sy-name-max+) i)) :le))
                    (put-u32 retlen need)
                    +status-success+)))
          ((= cls 2)
           (setq need (+ +sy-type-info-size+ (* 2 (sy-type-len k))))
           (cond ((< len need) (put-u32 retlen need) +status-info-length-mismatch+)
                 (t (guest-zero ptr +sy-type-info-size+)
                    (sy-type-write k ptr)
                    (mem-write 32 (+ ptr 8) (obj-refs k idx) :le)
                    (put-u32 retlen need)
                    +status-success+)))
          (t +status-invalid-info-class+))))

;;; ---- the gaps (said by name at their first use, or here) ----
;;; - a root directory of a named object, and the object directories: refused (STATUS_NOT_IMPLEMENTED)
;;; - a timer's APC routine: refused (STATUS_NOT_IMPLEMENTED)
;;; - NtPulseEvent: a waiter that has not run yet misses the pulse
;;; - NtReleaseKeyedEvent with no waiter: STATUS_TIMEOUT where Windows blocks the releaser
;;; - an alertable keyed-event wait is not woken by an alert (its thread blocks on the key)
;;; - NtQueryObject: the type information's counts are 0; the other kinds (file, key, section, thread, process,
;;;   token, ...) are refused until their areas give their kinds
;;; - the completion port's queue holds 32 packets; a packet past them is STATUS_INSUFFICIENT_RESOURCES
;;; - NtSetIoCompletionEx is not here
;;; - NtAlertThreadByThreadId: only the current thread (the threads' table: nt/thread.lisp, one thread)
;;; - sy-reset is for dispatch.lisp's w32-state-reset (not called here)

(defun sync-event-set (payload)
  "the event PAYLOAD signalled, as NtSetEvent does (nt/file.lisp after an I/O with an event; the caller wakes
   the waits)"
  (declare (type u32 payload))
  (setf (aref *sy-state* payload) 1)
  nil)
