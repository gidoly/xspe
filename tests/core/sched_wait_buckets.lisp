;;;; sched_wait_buckets.lisp - unit test for 64-bucket wait-object bitmap index in src/core/sched.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sched)

(defun swb-check (ok label)
  (unless ok
    (princ "FAIL ")
    (princ label)
    (terpri)
    (error "sched_wait_buckets check failed")))

(defun swb-all-zero-p ()
  (dotimes (i (length *thr-wait-buckets*) t)
    (when (/= (aref *thr-wait-buckets* i) 0)
      (return nil))))

(defun swb-bit-set-p (slot kind obj)
  (let ((idx (+ (ash (sched-wait-bucket kind obj) 2) (ash slot -6)))
        (bit (ash 1 (logand slot 63))))
    (/= (logand (aref *thr-wait-buckets* idx) bit) 0)))

(defun swb-run ()
  ;; 1. Reset clears entire 64x4 wait-bucket index
  (sched-threads-reset)
  (sched-reset)
  (swb-check (swb-all-zero-p) "101-reset-buckets-zero")
  (princ "1-reset: PASS") (terpri)

  ;; 2. 32+ threads across distinct (kind, obj) addresses + hash collisions in one bucket
  (dotimes (k 32)
    (let ((slot (+ (floor k 4) (* (mod k 4) 64)))
          (obj (+ #x10000 (* k 64))))
      (sched-block slot 4 obj 0)
      (swb-check (swb-bit-set-p slot 4 obj) "201-dist-bit-set")))
  (dotimes (k 32)
    (let ((slot (+ (floor k 4) (* (mod k 4) 64)))
          (obj (+ #x10000 (* k 64))))
      (swb-check (= (sched-waiters 4 obj) 1) "202-dist-count-1")
      (swb-check (= (sched-waiter 4 obj 0) slot) "203-dist-waiter-exact")))

  ;; Collide on same bucket as (4, #x10000)
  (let ((b0 (sched-wait-bucket 4 #x10000)))
    (swb-check (= (sched-wait-bucket 4 #x11040) b0) "204-collide-obj-same-bucket")
    (swb-check (= (sched-wait-bucket 5 #x10001) b0) "205-collide-kind-same-bucket"))
  (sched-block 40 4 #x10000 0)
  (sched-block 104 4 #x11040 0)
  (sched-block 168 5 #x10001 0)
  (sched-block 232 4 #x10000 0)
  (swb-check (= (sched-waiters 4 #x10000) 3) "206-collide-count-base")
  (swb-check (= (sched-waiters 4 #x11040) 1) "207-collide-count-obj")
  (swb-check (= (sched-waiters 5 #x10001) 1) "208-collide-count-kind")
  (swb-check (= (sched-waiter 4 #x11040 0) 104) "209-collide-waiter-obj")
  (swb-check (= (sched-waiter 5 #x10001 0) 168) "210-collide-waiter-kind")
  (princ "2-spread-and-collisions: PASS") (terpri)

  ;; 3. FIFO vs priority wake order and accurate counts
  (sched-threads-reset)
  (setf (aref *thr-prio* 10) 50
        (aref *thr-prio* 75) 10
        (aref *thr-prio* 140) 20
        (aref *thr-prio* 205) 10)
  (sched-block 10 4 #x20000 0)
  (sched-block 75 4 #x20000 0)
  (sched-block 140 4 #x20000 0)
  (sched-block 205 4 #x20000 0)
  (swb-check (= (sched-waiters 4 #x20000) 4) "301-order-count-4")
  (swb-check (= (sched-waiter 4 #x20000 1) 10) "302-fifo-first-10")
  (swb-check (= (sched-waiter 4 #x20000 0) 75) "303-prio-first-75")
  (sched-mark-set 75)
  (swb-check (= (sched-waiter 4 #x20000 0) 205) "304-prio-skip-marked-205")
  (sched-clear-marks)
  (princ "3-fifo-and-priority: PASS") (terpri)

  ;; 4. sched-requeue moves waiter cleanly across buckets + lazy stale clear
  (swb-check (/= (sched-wait-bucket 4 #x20000) (sched-wait-bucket 7 #x30040)) "401-requeue-distinct-buckets")
  (sched-requeue 10 7 #x30040)
  (swb-check (not (swb-bit-set-p 10 4 #x20000)) "402-requeue-old-cleared")
  (swb-check (swb-bit-set-p 10 7 #x30040) "403-requeue-new-set")
  (swb-check (= (sched-waiters 4 #x20000) 3) "404-requeue-old-count-3")
  (swb-check (= (sched-waiters 7 #x30040) 1) "405-requeue-new-count-1")
  (swb-check (= (sched-waiter 7 #x30040 0) 10) "406-requeue-new-waiter-10")
  ;; Direct state exit leaves stale bit cleared lazily on scan
  (setf (aref *thr-state* 140) thread-free)
  (swb-check (= (sched-waiters 4 #x20000) 2) "407-lazy-stale-count-2")
  (swb-check (not (swb-bit-set-p 140 4 #x20000)) "408-lazy-stale-bit-cleared")
  (princ "4-requeue-and-stale: PASS") (terpri)

  ;; 5. sched-wake, sched-resume, sched-kill-all, and sched-threads-reset clear all bits
  (sched-wake 75 0)
  (swb-check (not (swb-bit-set-p 75 4 #x20000)) "501-wake-cleared-75")
  (swb-check (= (sched-waiters 4 #x20000) 1) "502-after-wake-count-1")
  (sched-resume 205)
  (swb-check (not (swb-bit-set-p 205 4 #x20000)) "503-resume-cleared-205")
  (swb-check (= (sched-waiters 4 #x20000) 0) "504-after-resume-count-0")
  (sched-wake 10 0)
  (swb-check (not (swb-bit-set-p 10 7 #x30040)) "505-wake-cleared-requeued-10")
  (swb-check (swb-all-zero-p) "506-all-buckets-zero-after-wakes")

  (sched-block 1 3 #x40000 0)
  (sched-block 129 6 #x50080 0)
  (swb-check (not (swb-all-zero-p)) "507-nonzero-before-kill")
  (sched-kill-all)
  (swb-check (swb-all-zero-p) "508-kill-all-buckets-zero")

  (sched-block 2 3 #x60000 0)
  (sched-block 193 8 #x70100 0)
  (swb-check (not (swb-all-zero-p)) "509-nonzero-before-reset")
  (sched-threads-reset)
  (swb-check (swb-all-zero-p) "510-reset-buckets-zero")
  (princ "5-clear-paths: PASS") (terpri)
  (princ "PASS core_sched_wait_buckets") (terpri))

(swb-run)
