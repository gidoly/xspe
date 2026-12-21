;;;; sched_bits.lisp - unit test for O(active) ready/waiting/marked bitmasks in src/core/sched.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sched)

(defun sb-check (ok label)
  (unless ok
    (princ "FAIL ")
    (princ label)
    (terpri)
    (error "sched_bits check failed")))

(defun sb-bits-zero-p (arr)
  (and (= (aref arr 0) 0) (= (aref arr 1) 0)
       (= (aref arr 2) 0) (= (aref arr 3) 0)))

(defun sb-run ()
  ;; 1. Reset clears all bitmasks and dirty flag
  (sched-threads-reset)
  (sched-reset)
  (sb-check (sb-bits-zero-p *thr-waiting-bits*) "101-waiting-zero")
  (sb-check (sb-bits-zero-p *thr-ready-bits*) "102-ready-zero")
  (sb-check (sb-bits-zero-p *thr-marked-bits*) "103-marked-zero")
  (sb-check (not (sched-waiting-bits-any-p)) "104-waiting-any-nil")
  (sb-check (not (sched-ready-p)) "105-ready-nil")
  (sb-check (not (sched-host-start-needed-p)) "106-start-needed-nil")
  (sb-check (= *thr-ready-dirty* 0) "107-dirty-cleared")
  (princ "1-reset: PASS") (terpri)

  ;; 2. Waiting -> ready transitions via sched-block / sched-wake / sched-resume
  (sched-block 3 4 #x1000 5000)
  (sched-block 68 4 #x1000 2000)
  (sched-block 194 4 #x1000 0)
  (sb-check (sched-waiting-bits-any-p) "201-waiting-any")
  (sb-check (not (sched-ready-p)) "202-ready-nil-while-blocked")
  (sb-check (sb-bits-zero-p *thr-ready-bits*) "203-ready-bits-zero")

  (sched-wake 3 0)
  (sb-check (= (logand (aref *thr-waiting-bits* 0) (ash 1 3)) 0) "204-wait-bit-3-cleared")
  (sb-check (/= (logand (aref *thr-ready-bits* 0) (ash 1 3)) 0) "205-ready-bit-3-set")
  (sb-check (sched-ready-p) "206-ready-p-true")
  (sb-check (sched-host-start-needed-p) "207-start-needed-slot-3")

  (setf (aref *thr-host* 3) 1)
  (sb-check (not (sched-host-start-needed-p)) "208-start-needed-hosted")

  (sched-resume 194)
  (sb-check (/= (logand (aref *thr-ready-bits* 3) (ash 1 2)) 0) "209-ready-bit-194-set")
  (sb-check (sched-host-start-needed-p) "210-start-needed-slot-194")

  ;; Lazy stale-bit clear when slot exits directly without sched-block/kill
  (setf (aref *thr-state* 194) thread-free)
  (sb-check (not (sched-host-start-needed-p)) "211-stale-ready-cleared-needed")
  (sb-check (= (logand (aref *thr-ready-bits* 3) (ash 1 2)) 0) "212-ready-bit-194-cleared")
  (princ "2-ready-bits: PASS") (terpri)

  ;; 3. External direct THREAD-READY write paired with sched-spawn-arm
  (setf (aref *thr-state* 130) thread-ready (aref *thr-host* 130) 0)
  (sched-spawn-arm)
  (sb-check (= *thr-ready-dirty* 1) "301-dirty-armed")
  (sb-check (sched-host-start-needed-p) "302-sync-detects-130")
  (sb-check (= *thr-ready-dirty* 0) "303-dirty-cleared-after-sync")
  (sb-check (/= (logand (aref *thr-ready-bits* 2) (ash 1 2)) 0) "304-ready-bit-130-set")
  (setf (aref *thr-host* 130) 1)
  (sb-check (not (sched-host-start-needed-p)) "305-no-unhosted-after-130")
  (princ "3-spawn-arm-sync: PASS") (terpri)

  ;; 4. Marked bitmask & O(marked) sched-clear-marks (direct helper + conservative sched-waiter)
  (sched-mark-set 5)
  (sched-mark-set 199)
  (sb-check (= (aref *thr-mark* 5) 1) "401-mark-5")
  (sb-check (= (aref *thr-mark* 199) 1) "402-mark-199")
  (sb-check (/= (logand (aref *thr-marked-bits* 0) (ash 1 5)) 0) "403-mark-bit-5")
  (sb-check (/= (logand (aref *thr-marked-bits* 3) (ash 1 7)) 0) "404-mark-bit-199")
  (sched-clear-marks)
  (sb-check (= (aref *thr-mark* 5) 0) "405-mark-5-cleared")
  (sb-check (= (aref *thr-mark* 199) 0) "406-mark-199-cleared")
  (sb-check (sb-bits-zero-p *thr-marked-bits*) "407-marked-bits-zero")

  ;; Conservative path matching sys_event_flag_set: sched-waiter returns slot, caller sets *thr-mark*
  (sched-block 70 4 #xBEEF 0)
  (let ((w (sched-waiter 4 #xBEEF 1)))
    (sb-check (= w 70) "408-waiter-returns-70")
    (sb-check (/= (logand (aref *thr-marked-bits* 1) (ash 1 6)) 0) "409-waiter-sets-mark-bit")
    (setf (aref *thr-mark* w) 1))
  (sched-clear-marks)
  (sb-check (= (aref *thr-mark* 70) 0) "410-direct-mark-cleared")
  (sb-check (sb-bits-zero-p *thr-marked-bits*) "411-marked-bits-zero-after-direct")
  (princ "4-marked-bits: PASS") (terpri)

  ;; 5. sched-kill-all clears every bitmask and dirty flag
  (sched-block 2 4 #x2000 0)
  (sched-mark-set 2)
  (sched-spawn-arm)
  (sched-kill-all)
  (sb-check (sb-bits-zero-p *thr-waiting-bits*) "501-kill-waiting-zero")
  (sb-check (sb-bits-zero-p *thr-ready-bits*) "502-kill-ready-zero")
  (sb-check (sb-bits-zero-p *thr-marked-bits*) "503-kill-marked-zero")
  (sb-check (= (aref *thr-mark* 2) 0) "504-kill-mark-2-zero")
  (sb-check (= *thr-ready-dirty* 0) "505-kill-dirty-zero")
  (princ "5-kill-all: PASS") (terpri)
  (princ "PASS core_sched_bits") (terpri))

(sb-run)
