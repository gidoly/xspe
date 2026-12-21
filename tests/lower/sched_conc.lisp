;;;; sched_conc.lisp - lowered C99 test for live core:concplan wiring in src/core/sched.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered with hostweak.lisp (:threads-host, :weak-locks) and spinpriced.lisp (5240 MHz spin/mwaitx
;;;; prices) so the real SCHED C99 runtime exercises:
;;;;   1. Build-time spin/mwaitx table population + lazy HOST-WAIT-LATE calibration.
;;;;   2. Per-wait-kind syncpoint hints (PS3 LV2 / Horizon wait kinds), EWMA wait observation,
;;;;      bounded spin-before-futex budgets, heavy-tail spin-then-futex, long futex, and multi-waiter mux.
;;;;   3. Adaptive weak-CAS vs strong-futex lock-strategy switching under heavy contention, periodic
;;;;      re-probing (64-turn window), and automatic recovery back to weak-CAS when contention drops.
;;;;   4. Execution-mode resolution (hybrid M:N vs thread vs deterministic fiber invariant) and
;;;;      3-tier heterogeneous cluster affinity placement.
;;;;   5. The running CPU's tiers (SCHED-CONC-TIER-ADD) from clusters in sysfs's order, and the clusters a
;;;;      thread keeps to as the run's host threads grow.

(in-package :sched)

(defun sc-fail (code)
  (declare (type (unsigned-byte 32) code))
  (host-write-string "FAIL ")
  (host-write-udec code)
  (host-newline)
  nil)

(defun sc-check (cond-p code)
  (declare (type (unsigned-byte 32) code))
  (unless cond-p (sc-fail code))
  nil)

(define-entry main "main" ()
  (sched-threads-reset)
  (sched-reset)

  ;; 1. Build-time priced spin/mwaitx + lazy calibration + initial weak-CAS mode
  (sc-check (> (ccrt-spin-turn-ns *sched-conc-table*) 0) 101)
  (sc-check (> (ccrt-mwait-turn-ns *sched-conc-table*) 0) 102)
  (sc-check (= *sched-conc-lock-mode* +cc-lock-weak-cas+) 103)
  (sc-check (= (sched-conc-try-weak-p 0) 1) 104)
  (sc-check (= (sched-conc-lock-mode 0) +cc-lock-weak-cas+) 106)
  (sched-conc-calibrate)
  (sc-check (= *sched-conc-calibrated* 1) 105)

  ;; 1b. O(1) *sched-spawn-pending*: starts armed, clears on sched-host-spawn, re-arms on sched-spawn-arm/sched-resume
  (host-sched-lock)
  (sc-check (= *sched-spawn-pending* 1) 110)
  (sched-host-spawn)
  (sc-check (= *sched-spawn-pending* 0) 111)
  (sched-spawn-arm)
  (sc-check (= *sched-spawn-pending* 1) 112)
  (sched-host-spawn)
  (sc-check (= *sched-spawn-pending* 0) 113)
  (setf (aref *thr-state* 0) thread-waiting (aref *thr-host* 0) 0)
  (sched-resume 0)
  (sc-check (= *sched-spawn-pending* 1) 114)
  (setf (aref *thr-state* 0) thread-free)
  (sched-host-spawn)
  (sc-check (= *sched-spawn-pending* 0) 115)
  (host-sched-unlock)

  ;; Pin deterministic desktop-like kernel/handoff prices after calibration check so policy assertions
  ;; are host-jitter-independent across machines
  (setf (ccrt-handoff-ns *sched-conc-table*) 2700
        (ccrt-handoff-p99-ns *sched-conc-table*) 11600
        (ccrt-kernel-wait-ns *sched-conc-table*) 1500
        (ccrt-mux-late-ns *sched-conc-table*) 5600
        (ccrt-mux-p99-ns *sched-conc-table*) 31100
        (ccrt-fiber-switch-ns *sched-conc-table*) 15
        (ccrt-weak-cas-ns *sched-conc-table*) 15
        (ccrt-futex-wake-ns *sched-conc-table*) 1500)

  ;; 2. Register OS syncpoint hints (mirroring LV2 / Horizon kinds):
  ;;    kind 4 = tight user-space mutex/futex (lw=4, non-mux)
  ;;    kind 5 = long condvar wait (lw=2, non-mux)
  ;;    kind 11 = multi-object event/handle mux (lw=2, fd-mux=1)
  (sched-conc-set-kind-hint 4 4 0)
  (sched-conc-set-kind-hint 5 2 0)
  (sched-conc-set-kind-hint 11 2 1)

  ;; Before any samples, untimed syncpoint spin budget is 0 (safe default: sleep until observed)
  (sc-check (= (sched-conc-sync-spin-budget 4) 0) 201)

  ;; Observe fast 400 ns syncpoint handovers on kind 4 -> selects spin or timed-wait with >0 bounded budget
  (let ((m4 0))
    (declare (type (unsigned-byte 32) m4))
    (dotimes (_ 8)
      (setq m4 (sched-conc-observe-wait 4 400 1)))
    (sc-check (or (= m4 +cc-sync-spin+) (= m4 +cc-sync-timed-wait+)) 202)
    (let ((b4 (sched-conc-sync-spin-budget 4)))
      (declare (type (unsigned-byte 64) b4))
      (sc-check (and (> b4 0) (<= b4 4000)) 203)))

  ;; Observe long 500 us waits on kind 5 -> selects futex and spin budget = 0
  (let ((m5 0))
    (declare (type (unsigned-byte 32) m5))
    (dotimes (_ 6)
      (setq m5 (sched-conc-observe-wait 5 500000 1)))
    (sc-check (= m5 +cc-sync-futex+) 204)
    (sc-check (= (sched-conc-sync-spin-budget 5) 0) 205))

  ;; Observe multi-waiter mux waits on kind 11 -> selects mux-wait
  (let ((m11 0))
    (declare (type (unsigned-byte 32) m11))
    (dotimes (_ 4)
      (setq m11 (sched-conc-observe-wait 11 500000 4)))
    (sc-check (= m11 +cc-sync-mux-wait+) 206)
    (sc-check (= (sched-conc-sync-spin-budget 11) 0) 207))

  ;; Heavy-tail workload on kind 3 (without mwaitx): 2 us median + 250 us tail spike -> spin-then-futex
  (let ((saved-mwait (ccrt-mwait-turn-ns *sched-conc-table*))
        (m3 0))
    (declare (type (unsigned-byte 32) saved-mwait m3))
    (setf (ccrt-mwait-turn-ns *sched-conc-table*) 0)
    (sched-conc-set-kind-hint 3 2 0)
    (dotimes (_ 6) (setq m3 (sched-conc-observe-wait 3 2000 1)))
    (setq m3 (sched-conc-observe-wait 3 250000 1))
    (dotimes (_ 10) (setq m3 (sched-conc-observe-wait 3 2000 1)))
    (sc-check (= m3 +cc-sync-spin-then-futex+) 208)
    (sc-check (> (sched-conc-sync-spin-budget 3) 0) 209)
    (setf (ccrt-mwait-turn-ns *sched-conc-table*) saved-mwait))

  ;; 3. Adaptive weak-CAS -> strong-futex under heavy contention + periodic re-probe + recovery + per-slot isolation
  (dotimes (_ 6)
    (sched-conc-observe-lock-turn 0 4 0 2))
  (sc-check (= (sched-conc-lock-mode 0) +cc-lock-weak-cas+) 301)
  (sc-check (= *sched-conc-weak-hits* 24) 302)

  ;; Heavy contention storm on slot 0 (32 waiters upgrading every turn) flips slot 0 to strong-futex
  ;; while uncontended slot 1 stays on weak-CAS
  (dotimes (_ 16)
    (sched-conc-observe-lock-turn 0 0 1 32))
  (sc-check (= (sched-conc-lock-mode 0) +cc-lock-futex-strong+) 303)
  (sc-check (= *sched-conc-weak-upgrades* 16) 304)
  (sc-check (= (sched-conc-lock-mode 1) +cc-lock-weak-cas+) 310)
  (sc-check (= (sched-conc-try-weak-p 1) 1) 311)

  ;; Under strong-futex, slot 0 bypasses 63 turns directly to the lock, 64th turn re-probes
  (let ((bypasses 0) (reprobed 0))
    (declare (type (unsigned-byte 32) bypasses reprobed))
    (dotimes (_ 64)
      (if (= (sched-conc-try-weak-p 0) 0)
          (setq bypasses (+ bypasses 1))
          (setq reprobed (+ reprobed 1))))
    (sc-check (= bypasses 63) 305)
    (sc-check (= reprobed 1) 306)
    (sc-check (= *sched-conc-weak-bypasses* 63) 307))

  ;; Contention subsides on slot 0 -> re-probe observes uncontended weak hits and recovers back to weak-CAS
  (dotimes (_ 24)
    (sched-conc-observe-lock-turn 0 4 0 2))
  (sc-check (= (sched-conc-lock-mode 0) +cc-lock-weak-cas+) 308)
  (sc-check (= (sched-conc-try-weak-p 0) 1) 309)

  ;; 4. Heterogeneous 3-tier cluster placement & M:N hybrid execution resolution + deterministic invariant
  (setf (ccrt-nclusters *sched-conc-table*) 0
        (ccrt-affinity *sched-conc-table*) 1
        (ccrt-handoff-ns *sched-conc-table*) 37900
        (ccrt-handoff-p99-ns *sched-conc-table*) 120000)
  (sched-conc-set-cluster 0 2 1 3100 #x80 0)  ; prime core (CPU 7)
  (sched-conc-set-cluster 1 1 3 2600 #x70 0)  ; perf cores (CPUs 4..6)
  (sched-conc-set-cluster 2 0 4 1950 #x0F 0)  ; little cores (CPUs 0..3)
  (sc-check (= (ccrt-total-cores *sched-conc-table*) 8) 401)
  (sc-check (= (cc-rt-pick-cluster *sched-conc-table* +cc-role-latency+) 2) 402)
  (sc-check (= (cc-rt-pick-cluster *sched-conc-table* +cc-role-compute+) 1) 403)
  (sc-check (= (cc-rt-pick-cluster *sched-conc-table* +cc-role-io-wait+) 0) 404)

  ;; High-handoff 4 x 30 us workload -> M:N hybrid (2 workers x 2 fibers)
  (let ((hyb (sched-conc-select-exec 4 30000 4 0)))
    (declare (type (unsigned-byte 32) hyb))
    (sc-check (= (cc-rt-exec-mode hyb) +cc-exec-hybrid+) 405)
    (sc-check (= (cc-rt-exec-workers hyb) 2) 406)
    (sc-check (= (cc-rt-exec-fpw hyb) 2) 407))

  ;; Deterministic mode ALWAYS resolves to cooperative fiber execution (1 worker x 4 fibers)
  (let ((det (sched-conc-select-exec 4 30000 4 1)))
    (declare (type (unsigned-byte 32) det))
    (sc-check (= (cc-rt-exec-mode det) +cc-exec-fiber+) 408)
    (sc-check (= (cc-rt-exec-workers det) 1) 409)
    (sc-check (= (cc-rt-exec-fpw det) 4) 410))

  ;; 5. The running CPU's tiers, its clusters in the order sysfs lists them (slowest first): a 3-tier CPU
  (setf (ccrt-nclusters *sched-conc-table*) 0)
  (sched-conc-tier-add 191 1950 4 #x0F 0)
  (sched-conc-tier-add 741 2600 3 #x70 0)
  (sched-conc-tier-add 1024 3105 1 #x80 0)
  (sc-check (= (ccrt-nclusters *sched-conc-table*) 3) 501)
  (sc-check (= (ccrt-total-cores *sched-conc-table*) 8) 502)
  (sc-check (and (= (aref (ccrt-cl-id *sched-conc-table*) 0) 1024) (= (aref *sched-conc-cl-mask-lo* 0) #x80)
                 (= (aref (ccrt-cl-speed *sched-conc-table*) 0) 3105)) 503)
  (sc-check (and (= (aref (ccrt-cl-id *sched-conc-table*) 1) 741) (= (aref *sched-conc-cl-mask-lo* 1) #x70)) 504)
  (sc-check (and (= (aref (ccrt-cl-id *sched-conc-table*) 2) 191) (= (aref *sched-conc-cl-mask-lo* 2) #x0F)) 505)
  ;; a latency thread starts at the prime core, a compute unit at the next tier
  (sc-check (= (sched-conc-role-first +cc-role-latency+) 0) 511)
  (sc-check (= (sched-conc-role-first +cc-role-compute+) 1) 512)
  (sc-check (= (sched-conc-role-first +cc-role-io-wait+) 2) 513)
  ;; the first guest thread and the run loop: two threads take the prime and the middle tier, never the prime alone
  (sc-check (= (sched-conc-role-end 0 1) 1) 521)
  (sc-check (= (sched-conc-role-end 0 2) 2) 522)
  (sc-check (= (sched-conc-role-end 0 4) 2) 523)
  ;; more threads than the fast tiers have cores: every CPU, so the system places them
  (sc-check (= (sched-conc-role-end 0 5) 0) 524)
  (sc-check (= (sched-conc-role-end 1 3) 2) 525)
  (sc-check (= (sched-conc-role-end 1 7) 3) 526)
  (sc-check (= (sched-conc-role-end 1 8) 1) 527)
  (sc-check (= (sched-conc-host-threads) 1) 528)
  (setf (aref *thr-host* 0) 1 (aref *unit-host* 0) 1)
  (sc-check (= (sched-conc-host-threads) 3) 529)
  (setf (aref *thr-host* 0) 0 (aref *unit-host* 0) 0)
  ;; two clusters of one capacity are one tier; a ninth capacity joins the slowest tier
  (setf (ccrt-nclusters *sched-conc-table*) 0)
  (sched-conc-tier-add 1024 2000 4 #x0F 0)
  (sched-conc-tier-add 1024 2100 4 #xF0 1)
  (sc-check (and (= (ccrt-nclusters *sched-conc-table*) 1) (= (ccrt-total-cores *sched-conc-table*) 8)) 531)
  (sc-check (and (= (aref *sched-conc-cl-mask-lo* 0) #xFF) (= (aref *sched-conc-cl-mask-hi* 0) 1)
                 (= (aref (ccrt-cl-speed *sched-conc-table*) 0) 2100)) 532)
  (setf (ccrt-nclusters *sched-conc-table*) 0)
  (dotimes (i 9) (sched-conc-tier-add (+ 100 i) 1024 1 (ash 1 i) 0))
  (sc-check (and (= (ccrt-nclusters *sched-conc-table*) 8) (= (ccrt-total-cores *sched-conc-table*) 9)) 533)
  (sc-check (= (aref *sched-conc-cl-mask-lo* 7) #x101) 534)

  ;; 6. Waiting-thread bitmap (*thr-waiting-bits*) & virtual-core fast-keep helpers
  (sched-threads-reset)
  (sched-reset)
  (sc-check (not (sched-waiting-p)) 601)
  (sc-check (= (sched-waiters 4 #x1234) 0) 602)
  (sc-check (= (sched-waiter 4 #x1234 1) thread-max) 603)
  (sc-check (= (sched-next-deadline) no-deadline) 604)
  (sc-check (and (= (aref *thr-waiting-bits* 0) 0) (= (aref *thr-waiting-bits* 1) 0)
                 (= (aref *thr-waiting-bits* 2) 0) (= (aref *thr-waiting-bits* 3) 0)) 605)

  ;; Block slots across words 0, 1, and 3 on the same sync object; verify FIFO and deadline tracking
  (sched-block 1 4 #x1234 5000)
  (sched-block 65 4 #x1234 2000)
  (sched-block 195 4 #x1234 0)
  (sc-check (sched-waiting-p) 610)
  (sc-check (= (sched-waiters 4 #x1234) 3) 611)
  (sc-check (= (sched-waiter 4 #x1234 1) 1) 612)
  (sc-check (= (sched-next-deadline) (aref *thr-deadline* 65)) 613)

  ;; Stale bit on slot 1 (direct exit without sched-wake) is lazily cleared without losing slot 65 or 195
  (setf (aref *thr-state* 1) thread-zombie)
  (sc-check (= (sched-waiters 4 #x1234) 2) 614)
  (sc-check (= (logand (aref *thr-waiting-bits* 0) (ash 1 1)) 0) 615)
  (sc-check (= (sched-waiter 4 #x1234 1) 65) 616)

  ;; Wake slot 65 and resume slot 195 -> bitmap returns to all zero
  (sched-wake 65 0)
  (sc-check (= (sched-waiters 4 #x1234) 1) 617)
  (sc-check (= (aref *thr-waiting-bits* 1) 0) 618)
  (sched-resume 195)
  (sc-check (not (sched-waiting-p)) 619)
  (sc-check (= (aref *thr-waiting-bits* 3) 0) 620)

  ;; sched-kill-all clears all waiting bits
  (sched-block 2 4 #x5678 0)
  (sched-block 130 4 #x5678 0)
  (sched-kill-all)
  (sc-check (and (= (aref *thr-waiting-bits* 0) 0) (= (aref *thr-waiting-bits* 1) 0)
                 (= (aref *thr-waiting-bits* 2) 0) (= (aref *thr-waiting-bits* 3) 0)) 621)

  ;; Virtual-core fast-keep: allowed only when ready, running, no world-stop, and no parked core waiters
  (setq *sched-stop* sched-stop-running *sched-world-stop* 0)
  (setf (aref *thr-state* 0) thread-ready)
  (sc-check (not (sched-host-core-waiters-p)) 630)
  (sc-check (sched-host-core-keep-p 0 0) 631)
  (sc-check (not (sched-host-core-keep-p 0 -1)) 632)
  (setf (aref *thr-core-wait* 2) (ash 1 5))
  (sc-check (sched-host-core-waiters-p) 633)
  (sc-check (not (sched-host-core-keep-p 0 0)) 634)
  (setf (aref *thr-core-wait* 2) 0)
  (setq *sched-world-stop* 1)
  (sc-check (not (sched-host-core-keep-p 0 0)) 635)
  (setq *sched-world-stop* 0 *sched-stop* sched-stop-exit)
  (sc-check (not (sched-host-core-keep-p 0 0)) 636)
  (setq *sched-stop* sched-stop-running)
  (setf (aref *thr-state* 0) thread-waiting)
  (sc-check (not (sched-host-core-keep-p 0 0)) 637)

  (host-write-string "lower_sched_conc: PASS")
  (host-newline)
  nil)

#-ctil (main)
