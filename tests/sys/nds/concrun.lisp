;;;; concrun.lisp - lowered C99 thread & deterministic smoke test for NDS :STREAM units (nds-gx, nds-spu).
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

  ;; Force 4-core host topology so concplan enables worker threads even on 1-core CI runners
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) 4)
  (sched:sched-conc-set-cluster 0 0 4 4000 15 0)

  ;; 1. Multi-core threaded mode: start nds-gx and nds-spu, push work, drain via sync & units-rest
  (sched:sched-conc-set-deterministic 0)
  (nds-gx-stream-reset)
  (nds-spu-stream-reset)
  (nds-gx-thread-start)
  (nds-spu-thread-start)
  (ncr-check (build-case (:threads-host (= *nds-gx-thread* 1)) (t (= *nds-gx-thread* 0))) 101)
  (ncr-check (build-case (:threads-host (= *nds-spu-thread* 1)) (t (= *nds-spu-thread* 0))) 102)
  (ncr-check (= (sched:os-unit-role 0) +cc-role-compute+) 103)
  (ncr-check (= (sched:os-unit-role 1) +cc-role-io-wait+) 104)
  (dotimes (i 8)
    (nds-gx-push (logand i 1)))
  (dotimes (i 32)
    (nds-spu-push (logand (* i 17) #xFFFF) (logand (- (* i 13)) #xFFFFFFFF)))
  (nds-gx-sync)
  (units-rest)
  (ncr-check (= *nds-gx-submitted* 8) 105)
  (ncr-check (= *nds-gx-completed* 8) 106)
  (ncr-check (= *nds-spu-submitted* 32) 107)
  (ncr-check (= *nds-spu-completed* 32) 108)

  ;; 2. Deterministic mode: concplan folds both units inline (*-thread* = 0)
  (sched:sched-conc-set-deterministic 1)
  (nds-gx-thread-start)
  (nds-spu-thread-start)
  (ncr-check (= *nds-gx-thread* 0) 201)
  (ncr-check (= *nds-spu-thread* 0) 202)
  (dotimes (i 4)
    (nds-gx-push 0))
  (dotimes (i 16)
    (nds-spu-push 0 0))
  (units-rest)
  (ncr-check (= *nds-gx-submitted* 12) 203)
  (ncr-check (= *nds-gx-completed* 12) 204)
  (ncr-check (= *nds-spu-submitted* 48) 205)
  (ncr-check (= *nds-spu-completed* 48) 206)

  (host-write-string "ok")
  (host-newline)
  0)
