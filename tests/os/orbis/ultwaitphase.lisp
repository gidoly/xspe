;; ultwaitphase.lisp - a libSceUlt condition-variable wait that wakes and must block to retake its mutex
;; marks its own thread in phase 2 before THREAD-SWITCH, not the thread that runs next
;; (src/os/orbis/hle/ult.lisp, ult-block-phase / ult-cond-retake). Three threads (0, 1, 2), with thread 2
;; always ready so THREAD-SWITCH never returns to the caller; two threads wait on the same condition variable
;; one right after the other, are signaled together, and the second must block to retake the mutex.
;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :os.orbis)

(defconstant +uwp-at+ #x00100000)

(defun uwp-start ()
  (stage-reset)
  (setq *cpu-nested* 0 *cpu-stopped* 0 *cur-thread* 0 *thr-count* 3)
  (dotimes (i 3)
    (setf (aref *thr-state* i) +thr-run+ (aref *thr-phase* i) 0 (aref *thr-wait-kind* i) 0
          (aref *thr-wait-obj* i) 0 (aref *thr-timed-out* i) 0 (aref *thr-wake-at* i) 0)))

(defun uwp-as (i fn)
  "FN called on thread I"
  (setq *cur-thread* i)
  (funcall fn))

(defun uwp-call (f a0)
  "call HLE wrapper F with first argument A0 and return its integer result"
  (let ((c *cpu*))
    (setq *cpu-rip-set* 0)
    (setf (gpr 7) a0 (gpr 0) #xDEAD)
    (funcall f c)
    (gpr 0)))

(defun uwp-now ()
  "each of the three threads: (phase wait-kind)"
  (loop for i below 3
        collect (list (aref *thr-phase* i)
                      (if (= (aref *thr-state* i) +thr-blocked+) (aref *thr-wait-kind* i) 0))))

(uwp-start)
(let* ((wp (+ +uwp-at+ #x100))
       (wa (+ +uwp-at+ #x400))
       (m  (+ +uwp-at+ #x800))
       (c  (+ +uwp-at+ #xA00)))
  (ult-wpool-create wp 0 4 4 wa)
  (ult-mutex-create m 0 wp 0)
  (ult-cond-create c 0 m)
  (let ((ms (ult-find m +ult-mutex+))
        (cs (ult-find c +ult-cond+)))
    (flet ((owner () (case (uf ms 2) (0 "free") (1 "the first's") (2 "the second's") (t "other")))
           (waiters () (list (uf cs 1) (uf ms 4) (uf ms 6))))
      (uwp-as 0 (lambda () (ult-mutex-lock m 0)))
      (uwp-as 0 (lambda () (uwp-call #'hle/sceultconditionvariablewait c)))
      (format t "first waits: ~S owner=~A waiters=~S~%" (uwp-now) (owner) (waiters))
      (uwp-as 1 (lambda () (ult-mutex-lock m 0)))
      (uwp-as 1 (lambda () (uwp-call #'hle/sceultconditionvariablewait c)))
      (format t "second waits: ~S owner=~A waiters=~S~%" (uwp-now) (owner) (waiters))
      (uwp-as 2 (lambda () (ult-cond-signal c 1)))
      (let ((r0 (uwp-as 0 (lambda () (uwp-call #'hle/sceultconditionvariablewait c)))))
        (format t "signaled first ret=~D: ~S owner=~A waiters=~S~%" r0 (uwp-now) (owner) (waiters)))
      ;; Thread 1 wakes from phase 1 while thread 0 holds the mutex: must block in phase 2 without
      ;; touching thread 0's or thread 2's phase.
      (uwp-as 1 (lambda () (uwp-call #'hle/sceultconditionvariablewait c)))
      (format t "second retakes: ~S owner=~A waiters=~S~%" (uwp-now) (owner) (waiters))
      (uwp-as 0 (lambda () (uwp-call #'hle/sceultmutexunlock m)))
      (let ((r1 (uwp-as 1 (lambda () (uwp-call #'hle/sceultconditionvariablewait c)))))
        (format t "unlocked second ret=~D: ~S owner=~A waiters=~S~%" r1 (uwp-now) (owner) (waiters)))
      (uwp-as 1 (lambda () (uwp-call #'hle/sceultmutexunlock m)))
      (let ((dc (uwp-as 2 (lambda () (uwp-call #'hle/sceultconditionvariabledestroy c))))
            (dm (uwp-as 2 (lambda () (uwp-call #'hle/sceultmutexdestroy m)))))
        (format t "destroy cond=~D mutex=~D waiters=~S~%" dc dm (waiters))))))
