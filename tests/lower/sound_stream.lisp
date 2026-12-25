;;;; sound_stream.lisp - lowered C99 test for LIB:LIB-SOUND-OUT (:STREAM unit) over real OS worker threads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises:
;;;;   1. Multi-core real OS worker thread for LIB:LIB-SOUND-OUT (16 x 2048-byte staging pool, batch 4,
;;;;      :role :io-wait): pushes 40 blocks (10240 frames = 2.5x ring wrap-around), verifies ring-reuse
;;;;      backpressure syncs, exact staging-memory contents of the last 16 blocks, and completion counts.
;;;;   2. UNITS-REST drain across a second burst of 6 blocks.
;;;;   3. LIB:SOUND-FRAMES-RESTART drain + counter reset across a burst of 4 blocks.
;;;;   4. Deterministic override (SCHED-CONC-SET-DETERMINISTIC 1) -> inline (*LIB-SOUND-OUT-THREAD* = 0).
;;;;   5. 1-core host topology -> inline (*LIB-SOUND-OUT-THREAD* = 0).

(in-package :sched)

(lib:define-sound-stream)
(define-unit-runs)

(defun ss-fail (code)
  (declare (type (unsigned-byte 32) code))
  (host-write-string "FAIL ")
  (host-write-udec code)
  (host-newline)
  nil)

(defun ss-check (ok code)
  (declare (type (unsigned-byte 32) code))
  (unless ok (ss-fail code))
  nil)

(defun ss-push-blocks (start-block nblocks)
  (declare (type (unsigned-byte 32) start-block nblocks))
  (let ((b 0))
    (declare (type (unsigned-byte 32) b))
    (loop while (< b nblocks) do
      (let ((i 0))
        (declare (type (unsigned-byte 32) i))
        (loop while (< i 256) do
          (let* ((idx (+ (* (+ start-block b) 256) i))
                 (lv (/ (float (- (the (signed-byte 32) (mod idx 257)) 128) 1.0) 256.0))
                 (rv (/ (float (- 128 (the (signed-byte 32) (mod (* idx 3) 257))) 1.0) 256.0)))
            (declare (type (unsigned-byte 32) idx) (type single-float lv rv))
            (lib:sound-frame lv rv))
          (setq i (+ i 1))))
      (setq b (+ b 1))))
  nil)

(defun ss-verify-tail-slots (first-block)
  "verify the 16 staging slots hold exact f32-bits for blocks FIRST-BLOCK..FIRST-BLOCK+15"
  (declare (type (unsigned-byte 32) first-block))
  (let ((bad 0) (k 0))
    (declare (type (unsigned-byte 32) bad k))
    (loop while (< k 16) do
      (let* ((blk (+ first-block k))
             (slot (logand blk 15))
             (base (+ lib::*sound-block* (* slot lib:+sound-block-bytes+)))
             (i 0))
        (declare (type (unsigned-byte 32) blk slot base i))
        (loop while (< i 256) do
          (let* ((idx (+ (* blk 256) i))
                 (lv (/ (float (- (the (signed-byte 32) (mod idx 257)) 128) 1.0) 256.0))
                 (rv (/ (float (- 128 (the (signed-byte 32) (mod (* idx 3) 257))) 1.0) 256.0))
                 (ea (+ base (* 8 i))))
            (declare (type (unsigned-byte 32) idx ea) (type single-float lv rv))
            (unless (and (= (mem-read 32 ea) (f32-bits lv))
                         (= (mem-read 32 (+ ea 4)) (f32-bits rv)))
              (setq bad (+ bad 1))))
          (setq i (+ i 1))))
      (setq k (+ k 1)))
    bad))

(define-entry main "main" ()
  (sched-threads-reset)
  (sched-reset)

  ;; Ensure multi-core table (4 cores) so concplan selects threaded execution even on 1-core CI runners
  (setf (ccrt-nclusters *sched-conc-table*) 1
        (ccrt-total-cores *sched-conc-table*) 4)
  (sched-conc-set-cluster 0 0 4 4000 15 0)

  ;; 1. Multi-core real OS worker thread: 40 blocks (2.5x 16-block pool wrap-around)
  (lib:lib-sound-out-stream-reset)
  (lib:sound-frames-restart)
  (lib:lib-sound-out-thread-start)
  (ss-check (= lib:*lib-sound-out-thread* 1) 101)
  (ss-check (= (os-unit-role 0) +cc-role-io-wait+) 102)
  (ss-push-blocks 0 40)
  (lib:sound-stream-sync)
  (ss-check (> lib::*sound-block* 1) 103)
  (ss-check (= lib:*sound-periods* 40) 104)
  (ss-check (= lib:*lib-sound-out-submitted* 40) 105)
  (ss-check (= lib:*lib-sound-out-completed* 40) 106)
  (ss-check (>= lib:*lib-sound-out-syncs* 3) 107)
  (ss-check (= lib:*lib-sound-out-in-flight* 0) 108)
  (ss-check (= (ss-verify-tail-slots 24) 0) 109)

  ;; 2. Second burst drained by UNITS-REST
  (ss-push-blocks 40 6)
  (units-rest)
  (ss-check (= lib:*lib-sound-out-submitted* 46) 201)
  (ss-check (= lib:*lib-sound-out-completed* 46) 202)
  (ss-check (= lib:*lib-sound-out-in-flight* 0) 203)

  ;; 3. Third burst drained & reset by SOUND-FRAMES-RESTART
  (ss-push-blocks 46 4)
  (lib:sound-frames-restart)
  (ss-check (= lib:*lib-sound-out-submitted* 50) 301)
  (ss-check (= lib:*lib-sound-out-completed* 50) 302)
  (ss-check (= lib:*lib-sound-out-in-flight* 0) 303)
  (ss-check (= lib:*sound-periods* 0) 304)
  (ss-check (= lib:*sound-slot* 0) 305)
  (ss-check (= lib:*sound-queued* 0) 306)

  ;; 4. Deterministic override -> inline (thread=0, zero sync waits)
  (sched-conc-set-deterministic 1)
  (sched-conc-reset)
  (lib:lib-sound-out-stream-reset)
  (lib:sound-frames-restart)
  (lib:lib-sound-out-thread-start)
  (ss-check (= lib:*lib-sound-out-thread* 0) 401)
  (ss-push-blocks 0 20)
  (lib:sound-stream-sync)
  (ss-check (= lib:*lib-sound-out-submitted* 20) 402)
  (ss-check (= lib:*lib-sound-out-completed* 20) 403)
  (ss-check (= lib:*lib-sound-out-syncs* 0) 404)

  ;; 5. 1-core host -> inline (thread=0)
  (sched-conc-set-deterministic 0)
  (setf (ccrt-nclusters *sched-conc-table*) 1
        (ccrt-total-cores *sched-conc-table*) 1)
  (sched-conc-set-cluster 0 0 1 3200 1 0)
  (lib:lib-sound-out-stream-reset)
  (lib:sound-frames-restart)
  (lib:lib-sound-out-thread-start)
  (ss-check (= lib:*lib-sound-out-thread* 0) 501)
  (ss-push-blocks 0 20)
  (lib:sound-stream-sync)
  (ss-check (= lib:*lib-sound-out-submitted* 20) 502)
  (ss-check (= lib:*lib-sound-out-completed* 20) 503)

  ;; Cleanly park worker thread before process exit
  (sched-lock-enter +sched-lc-loop+)
  (setq *sched-stop* sched-stop-exit)
  (sched-lock-broadcast)
  (loop while (= (aref *unit-parked* 0) 0) do
    (sched-lock-wait thread-max 1000 +sched-lc-loop+))
  (sched-lock-leave)

  (host-write-string "lower_sound_stream: PASS")
  (host-newline)
  nil)

#-ctil (main)
