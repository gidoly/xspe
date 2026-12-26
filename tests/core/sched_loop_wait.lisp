;;;; sched_loop_wait.lisp - regression test for #3701: sched-loop-host reads clock-now once when computing a bounded wait.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sched)

(defparameter *slw-times* #(100 101 101 102))
(defparameter *slw-tidx* 0)
(defparameter *slw-wait-calls* 0)
(defparameter *slw-wait-who* 0)
(defparameter *slw-wait-usec* 0)

(defun slw-check (ok label)
  (unless ok
    (princ "FAIL ")
    (princ label)
    (princ " wait-calls=") (princ *slw-wait-calls*)
    (princ " wait-who=") (princ *slw-wait-who*)
    (princ " wait-usec=") (princ *slw-wait-usec*)
    (terpri)
    (error "sched_loop_wait check failed")))

(defun slw-case (times deadline expected-usec label)
  (sched-threads-reset)
  (sched-reset)
  (setq *sched-host* 1
        *sched-conc-calibrated* 1
        *sched-lock-prof* 0
        *clock-host0* 0
        *sched-until* 100)
  ;; One waiting thread with a finite deadline, no ready threads and no busy units:
  ;; sched-loop-host hits the *sched-until* branch and computes a bounded wait for thread-max.
  (sched-block 0 1 1 0)
  (setf (aref *thr-deadline* 0) deadline)
  ;; Arm the scripted clock after sched-block (which itself reads clock-now for *thr-wait-start*).
  (setq *slw-times* times
        *slw-tidx* 0
        *slw-wait-calls* 0
        *slw-wait-who* 0
        *slw-wait-usec* 0)
  (sched-loop-host 1000)
  (slw-check (= *slw-wait-calls* 1) (concatenate 'string label "-called-once"))
  (slw-check (= *slw-wait-who* thread-max) (concatenate 'string label "-who"))
  (slw-check (and (>= *slw-wait-usec* 1) (<= *slw-wait-usec* sched-host-tick))
             (concatenate 'string label "-bounded-nonzero"))
  (slw-check (= *slw-wait-usec* expected-usec) (concatenate 'string label "-exact"))
  (princ label) (princ ": PASS") (terpri))

(defun slw-run ()
  (let ((orig-usec (fdefinition 'host-sched-usec))
        (orig-wait (fdefinition 'host-sched-wait)))
    (unwind-protect
        (progn
          (setf (fdefinition 'host-sched-usec)
                (lambda ()
                  (let* ((n (length *slw-times*))
                         (i (if (< *slw-tidx* n) *slw-tidx* (- n 1)))
                         (v (aref *slw-times* i)))
                    (when (< *slw-tidx* n)
                      (setq *slw-tidx* (+ *slw-tidx* 1)))
                    v)))
          (setf (fdefinition 'host-sched-wait)
                (lambda (who usec)
                  (setq *slw-wait-calls* (+ *slw-wait-calls* 1)
                        *slw-wait-who* who
                        *slw-wait-usec* usec)
                  nil))
          ;; 1. Clock advances from 101 to 102 (equal to deadline) between two reads:
          ;;    reading clock-now twice passed usec=0 (infinite wait) to host-sched-wait (#3701).
          (slw-case #(100 101 101 102) 102 1 "1-clock-reaches-next")

          ;; 2. Clock advances from 101 to 105 (past deadline) between two reads:
          ;;    reading clock-now twice underflowed (- next (clock-now)).
          (slw-case #(100 101 101 105) 102 1 "2-clock-passes-next")

          ;; 3. Clock already at deadline on the single read -> clamped to 1 us.
          (slw-case #(100 101 102 102) 102 1 "3-clock-already-at-next")

          ;; 4. Far deadline -> capped at sched-host-tick (1000 us).
          (slw-case #(100 101 101 5000) 5000 sched-host-tick "4-far-deadline-capped")

          ;; 5. Direct sched-loop-host early exit on os-slice-stop-p and os-slice-usec (silent on pass).
          (let ((orig-stop (fdefinition 'os-slice-stop-p))
                (orig-susec (fdefinition 'os-slice-usec)))
            (unwind-protect
                (progn
                  ;; 5a. os-slice-stop-p -> immediate sched-stop-max-steps with 0 host-sched-wait calls.
                  (sched-threads-reset)
                  (sched-reset)
                  (setq *sched-host* 1 *sched-conc-calibrated* 1 *sched-lock-prof* 0
                        *clock-host0* 0 *sched-until* #xFFFFFFFFFFFFFFFF
                        *slw-times* #(100 100) *slw-tidx* 0 *slw-wait-calls* 0)
                  (sched-block 0 1 1 0)
                  (setf (aref *thr-deadline* 0) 5000)
                  (setf (fdefinition 'os-slice-stop-p) (lambda () t))
                  (sched-loop-host 32000000)
                  (slw-check (and (= *sched-stop* sched-stop-max-steps) (= *slw-wait-calls* 0))
                             "5a-slice-stop-early-exit")
                  ;; 5b. os-slice-usec elapsed -> immediate sched-stop-max-steps with 0 host-sched-wait calls.
                  (setf (fdefinition 'os-slice-stop-p) (lambda () nil)
                        (fdefinition 'os-slice-usec) (lambda () 16000))
                  (sched-threads-reset)
                  (sched-reset)
                  (setq *sched-host* 1 *sched-conc-calibrated* 1 *sched-lock-prof* 0
                        *clock-host0* 0 *sched-until* #xFFFFFFFFFFFFFFFF)
                  (sched-block 0 1 1 0)
                  (setf (aref *thr-deadline* 0) 50000)
                  (setq *slw-times* #(100 20000) *slw-tidx* 0 *slw-wait-calls* 0)
                  (sched-loop-host 32000000)
                  (slw-check (and (= *sched-stop* sched-stop-max-steps) (= *slw-wait-calls* 0))
                             "5b-slice-usec-early-exit"))
              (setf (fdefinition 'os-slice-stop-p) orig-stop
                    (fdefinition 'os-slice-usec) orig-susec)))

          (princ "ALL PASS") (terpri))
      (setf (fdefinition 'host-sched-usec) orig-usec
            (fdefinition 'host-sched-wait) orig-wait))))

(slw-run)
