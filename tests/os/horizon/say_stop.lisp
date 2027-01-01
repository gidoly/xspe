;;;; say_stop.lisp - regression test for horizon-say-stop deadlock and slot OOB guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.horizon.kernel)

(defun test-horizon-say-stop ()
  (kernel-reset)
  (setq sched::*sched-stop-slot* 0
        *thr-current* thread-max)
  (unless (= (sched-stop-thread) thread-max)
    (error "expected sched-stop-thread = thread-max (~D), got ~D"
           thread-max (sched-stop-thread)))
  ;; 1. Deadlock stop must report deadlock without indexing *k-cpu* / k-pc at slot = thread-max.
  (horizon-say-stop sched-stop-deadlock)
  ;; 2. Non-deadlock stop codes with slot = thread-max (*sched-stop-slot* = 0) must fall back cleanly.
  (horizon-say-stop sched-stop-exception)
  (horizon-say-stop sched-stop-syscall-todo)
  ;; 3. Non-zero *sched-stop-slot* OOB path ((+ thread-max 1) -> slot = thread-max) must fall back cleanly.
  (setq sched::*sched-stop-slot* (+ thread-max 1)
        *thr-current* 0)
  (unless (= (sched-stop-thread) thread-max)
    (error "expected sched-stop-thread = thread-max (~D), got ~D"
           thread-max (sched-stop-thread)))
  (horizon-say-stop sched-stop-exception)
  ;; 4. Valid slot (< thread-max) exception path must still report PC and exception cleanly.
  (let ((cpu (aref *k-cpu* 0)))
    (setf (a64-pc cpu) #x7100001234
          (a64-exc cpu) +exc-refused+))
  (setq sched::*sched-stop-slot* 1)
  (unless (= (sched-stop-thread) 0)
    (error "expected sched-stop-thread = 0, got ~D" (sched-stop-thread)))
  (horizon-say-stop sched-stop-exception)
  (format t "horizon_say_stop: PASS~%"))

(test-horizon-say-stop)
