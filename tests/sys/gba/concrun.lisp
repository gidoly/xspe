;;;; concrun.lisp - lowered C99 scheduler/topology & deterministic smoke test for GBA CORE:CONCPLAN wiring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gba)

(defun gcr-check (ok code)
  (declare (type u32 code))
  (unless ok
    (host-write-string "FAIL ")
    (host-write-udec code)
    (host-newline))
  nil)

(define-entry main "main" ()
  (setq *fmt-verbose* 0)
  (board-power-on)
  (apu-reset)
  (sched:sched-threads-reset)
  (sched:sched-reset)

  ;; 1. Host topology & multi-core wiring
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) 4)
  (sched:sched-conc-set-cluster 0 0 4 4000 15 0)
  (sched:sched-conc-set-deterministic 0)
  (gcr-check (= (ccrt-total-cores sched:*sched-conc-table*) 4) 101)
  (gcr-check (= sched:*sched-conc-deterministic* 0) 102)
  (units-rest)

  ;; 2. Deterministic mode toggle
  (sched:sched-conc-set-deterministic 1)
  (gcr-check (= sched:*sched-conc-deterministic* 1) 201)
  (units-rest)

  (host-write-string "ok")
  (host-newline)
  0)
