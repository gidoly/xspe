;;;; ksync.lisp - libkernel's kernel semaphores, named POSIX semaphores and POSIX timers on the PS5.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ksem_*: 32 semaphores by id (1000 + a slot; the console gives a descriptor), each one of
;;;; thread.lisp's semaphore blocks; values up to SEM_VALUE_MAX (#x7FFFFFFF). sem_open: 16 named
;;;; semaphores (a name of up to 31 bytes; O_CREAT #x200, O_EXCL #x800; the fourth argument the value),
;;;; each a sem_t (a cell holding the block) that sem_wait and the rest of thread.lisp take; NULL
;;;; (SEM_FAILED) and errno on a failure. ktimer_*: 32 timers (ids from 3) of CLOCK_REALTIME (0) or
;;;; CLOCK_MONOTONIC (4), their expiry and interval kept and run down; no signal goes when one
;;;; expires (no signals are delivered), so the overrun stays 0. As [ANYPS5]
;;;; core/libs/prx/libkernel/Semaphore/src/Ksem.cpp, Pthread/Posix/Sem.cpp and Time/Ktimer.cpp
;;;; (checks, limits, errors).

(in-package :os.orbis)

(declaim (type (simple-array u64 (32)) *ksem* *ktimer-end* *ktimer-int*)
         (type (simple-array u8 (32)) *ktimer-live*)
         (type (simple-array u64 (16)) *nsem*) (type (simple-array u8 (512)) *nsem-name*))
(defparameter *ksem* (make-array 32 :element-type 'u64 :initial-element 0))
(defparameter *ktimer-end* (make-array 32 :element-type 'u64 :initial-element 0))   ; guest-usec, 0 off
(defparameter *ktimer-int* (make-array 32 :element-type 'u64 :initial-element 0))
(defparameter *ktimer-live* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *nsem* (make-array 16 :element-type 'u64 :initial-element 0))         ; the sem_t cell
(defparameter *nsem-name* (make-array 512 :element-type 'u8 :initial-element 0))

;;; ---- ksem -------------------------------------------------------------------------------------------

(defun ksem-of (id)
  (declare (type u64 id))
  (if (and (>= id 1000) (< id 1032) (/= (aref *ksem* (- id 1000)) 0)) (aref *ksem* (- id 1000)) 0))
(defun ksem-ret (e) (declare (type u64 e)) (if (= e 0) 0 (kerr (- e))))

;; (*id value)
(defposix ("ksem_init") (idp v)
  (let ((free 32))
    (declare (type u64 free))
    (dotimes (i 32) (when (and (= free 32) (= (aref *ksem* i) 0)) (setq free i)))
    (cond ((> (wrap 32 v) #x7FFFFFFF) (kerr -22))
          ((= free 32) (kerr -28))
          ((= idp 0) (kerr -14))
          (t (setf (aref *ksem* free) (sema-new (wrap 32 v) #x7FFFFFFF))
             (mem-write 64 idp (+ 1000 free) :le)
             0))))
(defposix ("ksem_destroy") (id)
  (if (= (ksem-of id) 0) (kerr -22) (progn (setf (aref *ksem* (- id 1000)) 0) 0)))
(defposix ("ksem_getvalue") (id out)
  (let ((o (ksem-of id)))
    (cond ((= o 0) (kerr -22)) ((= out 0) (kerr -14)) (t (mem-write 32 out (mem-read 32 o :le) :le) 0))))
(defposix ("ksem_post") (id)
  (let ((o (ksem-of id)))
    (cond ((= o 0) (kerr -22))
          ((>= (mem-read 32 o :le) #x7FFFFFFF) (kerr -75))                     ; EOVERFLOW
          (t (sema-signal o 1)))))
(defposix ("ksem_wait") (id)
  (let ((o (ksem-of id))) (if (= o 0) (kerr -22) (ksem-ret (sema-wait o 1 0 0)))))
(defposix ("ksem_trywait") (id)
  (let ((o (ksem-of id))) (if (= o 0) (kerr -22) (ksem-ret (let ((e (sema-wait o 1 0 1))) (if (= e 16) 35 e))))))
(defposix ("ksem_timedwait") (id ts)
  (let ((o (ksem-of id)))
    (cond ((= o 0) (kerr -22))
          ((= ts 0) (ksem-ret (sema-wait o 1 0 0)))
          ((or (logbitp 63 (mem-read 64 ts :le)) (>= (mem-read 64 (+ ts 8) :le) 1000000000)) (kerr -22))
          (t (let ((now (guest-usec)) (at (timespec-usec ts)))
               (ksem-ret (sema-wait o 1 (if (> at now) (- at now) 1) 0)))))))

;;; ---- named POSIX semaphores ----------------------------------------------------------------------

(defun nsem-find (name)
  "the slot of the semaphore named NAME (a C string) -> 0..15, or 16"
  (declare (type u64 name))
  (let ((r 16) (n (cstr-len (wrap 32 name) 32)))
    (declare (type u64 r n))
    (dotimes (i 16)
      (when (and (= r 16) (/= (aref *nsem* i) 0))
        (let ((same 1))
          (dotimes (k (1+ n)) (when (/= (aref *nsem-name* (+ (* i 32) k)) (if (< k n) (mem-read 8 (+ name k)) 0)) (setq same 0)))
          (when (= same 1) (setq r i)))))
    r))
(defun sem-fail (e) (declare (type u64 e)) (set-errno e) 0)

;; (name flags mode value)
(defhle "libkernel" "sem_open" :ret :u64 :args ((name :u64) (flags :u64) (mode :u64) (v :u64))
  (let ((n (if (= name 0) 0 (cstr-len (wrap 32 name) 64))) (i (if (= name 0) 16 (nsem-find name))))
    (cond ((or (= name 0) (= n 0)) (sem-fail 22))
          ((>= n 32) (sem-fail 63))                                              ; ENAMETOOLONG
          ((/= (logand flags (lognot #xA00)) 0) (sem-fail 22))
          ((and (< i 16) (= (logand flags #xA00) #xA00)) (sem-fail 17))           ; EEXIST
          ((< i 16) (aref *nsem* i))
          ((= (logand flags #x200) 0) (sem-fail 2))                               ; ENOENT
          ((> (wrap 32 v) #x7FFFFFFF) (sem-fail 22))
          (t (let ((free 16))
               (declare (type u64 free))
               (dotimes (k 16) (when (and (= free 16) (= (aref *nsem* k) 0)) (setq free k)))
               (if (= free 16)
                   (sem-fail 28)                                                  ; ENOSPC
                   (let ((cell (heap-alloc 16 16)))
                     (mem-write 64 cell (sema-new (wrap 32 v) #x7FFFFFFF) :le)
                     (dotimes (k 32) (setf (aref *nsem-name* (+ (* free 32) k)) (if (< k n) (mem-read 8 (+ name k)) 0)))
                     (setf (aref *nsem* free) cell)
                     cell)))))))
(defposix ("sem_close") (s) (if (= s 0) (kerr -22) 0))
(defposix ("sem_unlink") (name)
  (let ((i (if (= name 0) 16 (nsem-find name))))
    (cond ((= name 0) (kerr -22)) ((= i 16) (kerr -2)) (t (setf (aref *nsem* i) 0) 0))))
(defposix ("sem_setname") (s name) (if (= s 0) (kerr -22) 0))
;; (sem usec)
(defposix ("sem_reltimedwait_np") (s usec)
  (if (or (= s 0) (= (mem-read 64 s :le) 0))
      (kerr -22)
      (ksem-ret (sema-wait (mem-read 64 s :le) 1 (max 1 (wrap 32 usec)) 0))))

;;; ---- POSIX timers ---------------------------------------------------------------------------------

(defun kt-of (id) (declare (type u64 id)) (if (and (>= id 3) (< id 35) (= (aref *ktimer-live* (- id 3)) 1)) (- id 3) 32))
(defun ts-ok (ts) (declare (type u64 ts)) (and (< (mem-read 64 ts :le) #x8000000000000000) (< (mem-read 64 (+ ts 8) :le) 1000000000)))
(defun ts-put (ts usec) (declare (type u64 ts usec))
  (mem-write 64 ts (floor usec 1000000) :le) (mem-write 64 (+ ts 8) (* 1000 (mod usec 1000000)) :le))
(defun kt-put (i out)
  "struct itimerspec {interval, value} of timer I at OUT"
  (declare (type u64 i out))
  (let ((now (guest-usec)) (end (aref *ktimer-end* i)))
    (ts-put out (aref *ktimer-int* i))
    (ts-put (+ out 16) (if (> end now) (- end now) 0))))

;; (clock *sigevent *id)
(defposix ("ktimer_create") (clock ev out)
  (let ((free 32))
    (declare (type u64 free))
    (dotimes (i 32) (when (and (= free 32) (= (aref *ktimer-live* i) 0)) (setq free i)))
    (cond ((not (or (= (wrap 32 clock) 0) (= (wrap 32 clock) 4))) (kerr -22))
          ((= free 32) (kerr -35))
          ((= out 0) (kerr -14))
          (t (setf (aref *ktimer-live* free) 1 (aref *ktimer-end* free) 0 (aref *ktimer-int* free) 0)
             (mem-write 32 out (+ free 3) :le)
             0))))
(defposix ("ktimer_delete") (id)
  (let ((i (kt-of id))) (if (= i 32) (kerr -22) (progn (setf (aref *ktimer-live* i) 0) 0))))
(defposix ("ktimer_getoverrun") (id) (if (= (kt-of id) 32) (kerr -22) 0))
(defposix ("ktimer_gettime") (id out)
  (let ((i (kt-of id))) (cond ((= i 32) (kerr -22)) ((= out 0) (kerr -14)) (t (kt-put i out) 0))))
;; (id flags *value *old): TIMER_ABSTIME (1) gives the expiry as a time of the clock
(defposix ("ktimer_settime") (id flags v old)
  (let ((i (kt-of id)))
    (cond ((= v 0) (kerr -14))
          ((= i 32) (kerr -22))
          ((not (ts-ok (+ v 16))) (kerr -22))
          (t (let* ((val (timespec-usec (+ v 16))) (on (/= val 0)))
               (if (and on (not (ts-ok v)))
                   (kerr -22)
                   (let ((now (guest-usec)))
                     (when (/= old 0) (kt-put i old))
                     (setf (aref *ktimer-int* i) (if on (timespec-usec v) 0)
                           (aref *ktimer-end* i) (cond ((not on) 0)
                                                       ((= (logand flags 1) 1) (max val 1))
                                                       (t (+ now val))))
                     0)))))))
