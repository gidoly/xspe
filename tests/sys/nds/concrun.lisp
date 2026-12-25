;;;; concrun.lisp - lowered C99 thread & deterministic smoke test for NDS :STREAM unit (nds-gx).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nds)

(defun ncr-check (ok code)
  (declare (type u32 code))
  (unless ok
    (host-write-string "FAIL ")
    (host-write-udec code)
    (host-newline))
  nil)

(define-entry main "main" ()
  (setq *fmt-verbose* 0)
  (board-power-on)
  (devices-reset)
  (sched:sched-threads-reset)
  (sched:sched-reset)

  ;; Force 4-core host topology so concplan enables worker thread even on 1-core CI runners
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) 4)
  (sched:sched-conc-set-cluster 0 0 4 4000 15 0)

  ;; 1. Multi-core threaded mode: start nds-gx, push work, drain via sync & units-rest
  (sched:sched-conc-set-deterministic 0)
  (nds-gx-stream-reset)
  (nds-gx-thread-start)
  (ncr-check (build-case (:threads-host (= *nds-gx-thread* 1)) (t (= *nds-gx-thread* 0))) 101)
  (ncr-check (= (sched:os-unit-role 0) +cc-role-compute+) 102)
  (dotimes (i 8)
    (nds-gx-push (logand i 1)))
  (nds-gx-sync)
  (units-rest)
  (ncr-check (= *nds-gx-submitted* 8) 103)
  (ncr-check (= *nds-gx-completed* 8) 104)

  ;; 2. Deterministic mode: concplan folds nds-gx inline (*nds-gx-thread* = 0)
  (sched:sched-conc-set-deterministic 1)
  (nds-gx-thread-start)
  (ncr-check (= *nds-gx-thread* 0) 201)
  (dotimes (i 4)
    (nds-gx-push 0))
  (units-rest)
  (ncr-check (= *nds-gx-submitted* 12) 202)
  (ncr-check (= *nds-gx-completed* 12) 203)

  (host-write-string "ok")
  (host-newline)
  0)
