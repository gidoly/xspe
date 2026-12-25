;;;; concrun.lisp - lowered C99 thread & deterministic smoke test for GBA :STREAM unit (gba-apu).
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

  ;; Force 4-core host topology so concplan enables worker thread even on 1-core CI runners
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) 4)
  (sched:sched-conc-set-cluster 0 0 4 4000 15 0)

  ;; 1. Multi-core threaded mode: start gba-apu, push stereo samples, drain via sync & units-rest
  (sched:sched-conc-set-deterministic 0)
  (gba-apu-stream-reset)
  (gba-apu-thread-start)
  (gcr-check (build-case (:threads-host (= *gba-apu-thread* 1)) (t (= *gba-apu-thread* 0))) 101)
  (gcr-check (= (sched:os-unit-role 0) +cc-role-io-wait+) 102)
  (dotimes (i 32)
    (gba-apu-push (logand (* i 11) #x3FF) (logand (- (* i 7)) #xFFFFFFFF)))
  (gba-apu-sync)
  (units-rest)
  (gcr-check (= *gba-apu-submitted* 32) 103)
  (gcr-check (= *gba-apu-completed* 32) 104)

  ;; 2. Deterministic mode: concplan folds gba-apu inline (*gba-apu-thread* = 0)
  (sched:sched-conc-set-deterministic 1)
  (gba-apu-thread-start)
  (gcr-check (= *gba-apu-thread* 0) 201)
  (dotimes (i 16)
    (gba-apu-push 0 0))
  (units-rest)
  (gcr-check (= *gba-apu-submitted* 48) 202)
  (gcr-check (= *gba-apu-completed* 48) 203)

  (host-write-string "ok")
  (host-newline)
  0)
