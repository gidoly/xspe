;;;; progs_async.lisp - unit tests for backend-neutral async shader/PSO compile ring (src/core/gfx/progs.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun progs-async-main ()
  (progs-async-reset)

  ;; 1. Deterministic mode default: synchronous bypass
  (setf *progs-async-enabled* 0)
  (check "default disabled returns cap" (progs-async-enqueue #x1111 #x2222 0) (+progs-async-cap+))
  (check "sync bypass counter" (paq-sync-bypasses *progs-async*) 1)
  (check "bypassed key polls idle" (progs-async-poll #x1111 #x2222 0) (+progs-async-state-idle+))
  (check "pending zero after bypass" (progs-async-pending-count) 0)

  ;; 2. Enable async mode: enqueue and 128-bit key + stage deduplication
  (setf *progs-async-enabled* 1)
  (let* ((s0 (progs-async-enqueue #xAAAABBBBCCCCDDDD #x1111222233334444 0))
         (s0-dup (progs-async-enqueue #xAAAABBBBCCCCDDDD #x1111222233334444 0))
         (s1 (progs-async-enqueue #xAAAABBBBCCCCDDDD #x1111222233334445 0))
         (s2 (progs-async-enqueue #xAAAABBBBCCCCDDDD #x1111222233334444 1)))
    (check "first enqueue slot 0" s0 0)
    (check "duplicate returns same slot" s0-dup s0)
    (check "dedup counter incremented" (paq-dedup-hits *progs-async*) 1)
    (check "different key-hi gets new slot" s1 1)
    (check "different stage gets new slot" s2 2)
    (check "pending count is 3" (progs-async-pending-count) 3)
    (check "enqueued count is 3" (paq-enqueued *progs-async*) 3)
    (check "poll queued" (progs-async-poll #xAAAABBBBCCCCDDDD #x1111222233334444 0) (+progs-async-state-queued+))

    ;; 3. Worker take -> complete / fail transitions
    (let ((w0 (progs-async-take-next)))
      (check "take-next fifo slot 0" w0 s0)
      (check "slot 0 compiling" (progs-async-poll #xAAAABBBBCCCCDDDD #x1111222233334444 0) (+progs-async-state-compiling+))
      (check "pending still 3 while compiling" (progs-async-pending-count) 3)
      (check "complete slot 0 ok" (progs-async-complete w0 #xDEAD01) 1)
      (check "slot 0 ready" (progs-async-poll #xAAAABBBBCCCCDDDD #x1111222233334444 0) (+progs-async-state-ready+))
      (check "slot 0 handle" (progs-async-handle w0) #xDEAD01)
      (check "slot 0 error 0" (progs-async-error w0) 0)
      (check "double complete rejected" (progs-async-complete w0 #xBEEF) 0)
      (check "pending decremented to 2" (progs-async-pending-count) 2))

    (let ((w1 (progs-async-take-next)))
      (check "take-next fifo slot 1" w1 s1)
      (check "fail slot 1 ok" (progs-async-fail w1 42) 1)
      (check "slot 1 failed" (progs-async-poll #xAAAABBBBCCCCDDDD #x1111222233334445 0) (+progs-async-state-failed+))
      (check "slot 1 handle cleared" (progs-async-handle w1) 0)
      (check "slot 1 error code" (progs-async-error w1) 42)
      (check "double fail rejected" (progs-async-fail w1 99) 0)
      (check "invalid slot complete rejected" (progs-async-complete (+progs-async-cap+) 1) 0)
      (check "invalid slot fail rejected" (progs-async-fail (+progs-async-cap+) 1) 0)
      (check "pending decremented to 1" (progs-async-pending-count) 1))

    (let ((w2 (progs-async-take-next)))
      (check "take-next fifo slot 2" w2 s2)
      (check "complete slot 2 ok" (progs-async-complete w2 #xCAFE02) 1)
      (check "pending now 0" (progs-async-pending-count) 0))

    (check "take-next empty returns cap" (progs-async-take-next) (+progs-async-cap+))
    (check "completed counter is 2" (paq-completed *progs-async*) 2)
    (check "failed counter is 1" (paq-failed *progs-async*) 1))

  ;; 4. Capacity saturation and wraparound eviction of completed entries
  (progs-async-reset)
  (setf *progs-async-enabled* 1)
  (let ((all-ok t))
    (dotimes (i (+progs-async-cap+))
      (when (/= (progs-async-enqueue (+ #x10000 i) (+ #x20000 i) (logand i 3)) i)
        (setq all-ok nil)))
    (check "fill all 256 slots" all-ok t))
  (check "full pending count is 256" (progs-async-pending-count) (+progs-async-cap+))
  (check "enqueue when saturated returns cap" (progs-async-enqueue #x99999 #x88888 0) (+progs-async-cap+))
  (check "full counter incremented" (paq-full *progs-async*) 1)

  (let ((w (progs-async-take-next)))
    (check "drain oldest active slot 0" w 0)
    (check "complete drained slot 0" (progs-async-complete w #x55AA) 1)
    (let ((reused (progs-async-enqueue #x99999 #x88888 0)))
      (check "wraparound reclaims completed slot 0" reused 0)
      (check "evicted counter incremented" (paq-evicted *progs-async*) 1)
      (check "evicted key polls idle" (progs-async-poll #x10000 #x20000 0) (+progs-async-state-idle+))
      (check "new key polls queued" (progs-async-poll #x99999 #x88888 0) (+progs-async-state-queued+))))

  ;; 5. Reset clears state and counters
  (progs-async-reset)
  (check "reset clears pending" (progs-async-pending-count) 0)
  (check "reset clears enqueued" (paq-enqueued *progs-async*) 0)
  (check "reset clears dedup" (paq-dedup-hits *progs-async*) 0)
  (check "reset clears completed" (paq-completed *progs-async*) 0)
  (check "reset clears failed" (paq-failed *progs-async*) 0)
  (check "reset clears evicted" (paq-evicted *progs-async*) 0)
  (check "reset clears full" (paq-full *progs-async*) 0)
  (check "reset clears sync bypass" (paq-sync-bypasses *progs-async*) 0)
  (check "reset clears lookup" (progs-async-poll #x99999 #x88888 0) (+progs-async-state-idle+)))

(progs-async-main)
