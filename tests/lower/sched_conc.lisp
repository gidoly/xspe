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

(declaim (type (unsigned-byte 32) *sc-nt-stage*)
         (type (signed-byte 32) *sc-nt-h0* *sc-nt-h1*))
(defparameter *sc-nt-stage* 0)
(defparameter *sc-nt-h0* -1)
(defparameter *sc-nt-h1* -1)

(defun os-call-p (slot)
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  t)

(defun os-call (slot)
  (declare (type (unsigned-byte 32) slot))
  (cond
    ((= *sc-nt-stage* 1)
     (setq *sc-nt-stage* 2)
     (host-ntsync-event-set *sc-nt-h1*)
     (sched-block slot 12 #xAA55 0))
    ((= *sc-nt-stage* 3)
     (setq *sc-nt-stage* 4)
     (host-ntsync-event-set *sc-nt-h0*)
     (host-ntsync-event-set *sc-nt-h1*)
     (setf (aref *thr-state* slot) thread-free))
    (t
     (setf (aref *thr-state* slot) thread-free)))
  0)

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
  ;; Live sched-conc-calibrate runs one shared two-thread real-wake probe for pthread_cond and
  ;; (when built with :sync-ntsync and /dev/ntsync is available) /dev/ntsync, preserving
  ;; ccrt-kernel-wait-ns and keeping *sched-conc-table*'s ntsync fields at 0 so single-object
  ;; waits keep their futex spin budgets intact.
  (let ((kw-before (ccrt-kernel-wait-ns *sched-conc-table*)))
    (declare (type (unsigned-byte 64) kw-before))
    (sched-conc-calibrate)
    (sc-check (= *sched-conc-calibrated* 1) 105)
    (sc-check (and (= (ccrt-kernel-wait-ns *sched-conc-table*) kw-before)
                   (= (ccrt-ntsync-nosleep-ns *sched-conc-table*) 0)
                   (= (ccrt-ntsync-wait-ns *sched-conc-table*) 0)
                   (= (ccrt-ntsync-p99-ns *sched-conc-table*) 0)
                   (> (ccrt-handoff-ns *sched-conc-table*) 0)
                   (>= (ccrt-handoff-p99-ns *sched-conc-table*) (ccrt-handoff-ns *sched-conc-table*)))
              107))
  (sc-check (if (/= (host-ntsync-avail) 0)
                (and (> *sched-conc-ntsync-nosleep-ns* 0)
                     (> *sched-conc-ntsync-wait-ns* 0)
                     (>= *sched-conc-ntsync-p99-ns* *sched-conc-ntsync-wait-ns*))
                (= *sched-conc-ntsync-wait-ns* 0))
            108)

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
  ;; are host-jitter-independent across machines (and disable ntsync for checks 201..209)
  (setf (ccrt-handoff-ns *sched-conc-table*) 2700
        (ccrt-handoff-p99-ns *sched-conc-table*) 11600
        (ccrt-kernel-wait-ns *sched-conc-table*) 1500
        (ccrt-mux-late-ns *sched-conc-table*) 5600
        (ccrt-mux-p99-ns *sched-conc-table*) 31100
        (ccrt-ntsync-nosleep-ns *sched-conc-table*) 0
        (ccrt-ntsync-wait-ns *sched-conc-table*) 0
        (ccrt-ntsync-p99-ns *sched-conc-table*) 0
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

  ;; Virtual-core mid-quantum keep-turn policy
  (setq *sched-stop* sched-stop-running *sched-world-stop* 0 *sched-switch* 0)
  (setf (aref *thr-state* 0) thread-ready
        (aref *thr-prio* 0) 44
        (aref *thr-mask* 0) 1
        (aref *thr-core* 0) 0
        (aref *thr-core-wait* 0) 0)
  (sc-check (sched-host-core-keep-turn-p 0 0 nil 100) 638)
  (setq *sched-switch* 1)
  (sc-check (not (sched-host-core-keep-turn-p 0 0 nil 100)) 639)
  (setq *sched-switch* 0)
  (setf (aref *thr-state* 1) thread-ready
        (aref *thr-mask* 1) 1
        (aref *thr-prio* 1) 44
        (aref *thr-core-wait* 0) (ash 1 1))
  (sc-check (sched-host-core-keep-turn-p 0 0 nil 100) 640)
  (sc-check (not (sched-host-core-keep-turn-p 0 0 nil (sched-host-quantum))) 641)
  (sc-check (not (sched-host-core-keep-turn-p 0 0 t 100)) 642)
  (sc-check (not (sched-host-core-higher-prio-waiter-p 0 0 3)) 643)
  (setf (aref *thr-prio* 1) 20)
  (sc-check (sched-host-core-higher-prio-waiter-p 0 0 3) 644)
  (setf (aref *thr-core-wait* 0) 0
        (aref *thr-state* 1) thread-free
        (aref *thr-state* 0) thread-waiting)

  ;; 7. /dev/ntsync syncpoint pricing & live kernel primitive checks
  (setf (ccrt-handoff-ns *sched-conc-table*) 2714
        (ccrt-handoff-p99-ns *sched-conc-table*) 6351
        (ccrt-kernel-wait-ns *sched-conc-table*) 1352
        (ccrt-mux-late-ns *sched-conc-table*) 29000
        (ccrt-mux-p99-ns *sched-conc-table*) 108000
        (ccrt-ntsync-nosleep-ns *sched-conc-table*) 490
        (ccrt-ntsync-wait-ns *sched-conc-table*) 1510
        (ccrt-ntsync-p99-ns *sched-conc-table*) 2610
        (ccrt-mwait-turn-ns *sched-conc-table*) 0)
  (sched-conc-set-kind-hint 11 2 1)
  (sched-conc-set-kind-hint 12 1 0)
  (sched-conc-set-kind-hint 13 4 0)
  (let ((m12 0))
    (declare (type (unsigned-byte 32) m12))
    (dotimes (_ 4)
      (setq m12 (sched-conc-observe-wait 12 500000 4)))
    (sc-check (= m12 +cc-sync-ntsync+) 701)
    (sc-check (= (sched-conc-sync-spin-budget 12) 0) 702))

  ;; sched-conc-use-ntsync-multi-p keeps single-object waits (nobj <= 1) on futex always,
  ;; and compares measured *sched-conc-ntsync-wait-ns* / p99 against handoff for multi-object waits.
  (setq *sched-conc-ntsync-nosleep-ns* 490
        *sched-conc-ntsync-wait-ns* 1510
        *sched-conc-ntsync-p99-ns* 2610)
  (let ((want (if (/= (host-ntsync-avail) 0) 1 0)))
    (declare (type (unsigned-byte 32) want))
    (sc-check (= (sched-conc-use-ntsync-multi-p 12 1) 0) 703)
    (sc-check (= (sched-conc-use-ntsync-multi-p 12 2) want) 704)
    (sc-check (= (sched-conc-use-ntsync-multi-p 9 4) want) 705)
    (sc-check (= (sched-conc-use-ntsync-multi-p 11 4) 0) 706))
  (setq *sched-conc-ntsync-wait-ns* 50000
        *sched-conc-ntsync-p99-ns* 100000)
  (sc-check (= (sched-conc-use-ntsync-multi-p 12 2) 0) 707)
  (setq *sched-conc-ntsync-wait-ns* 1510
        *sched-conc-ntsync-p99-ns* 2610)

  ;; Short waits (400 ns) still select spin with a positive budget even with ntsync priced
  (let ((m13 0))
    (declare (type (unsigned-byte 32) m13))
    (dotimes (_ 8)
      (setq m13 (sched-conc-observe-wait 13 400 1)))
    (sc-check (or (= m13 +cc-sync-spin+) (= m13 +cc-sync-timed-wait+)) 708)
    (let ((b13 (sched-conc-sync-spin-budget 13)))
      (declare (type (unsigned-byte 64) b13))
      (sc-check (and (> b13 0) (<= b13 4000)) 709)))

  (when (= (host-ntsync-avail) 1)
    (let ((e0 (host-ntsync-event-create 0 0))
          (e1 (host-ntsync-event-create 0 0))
          (e2 (host-ntsync-event-create 0 0))
          (e3 (host-ntsync-event-create 0 0))
          (s0 (host-ntsync-sem-create 0 4)))
      (declare (type (signed-byte 32) e0 e1 e2 e3 s0))
      (sc-check (and (>= e0 0) (>= e1 0) (>= e2 0) (>= e3 0) (>= s0 0)) 710)
      ;; Unsignaled non-blocking poll returns -1 (timeout)
      (sc-check (= (host-ntsync-wait 0 e0 0 0 0 1 0) -1) 711)
      ;; Event set + 1-object wait returns index 0; auto-reset clears it
      (sc-check (= (host-ntsync-event-set e0) 0) 712)
      (sc-check (= (host-ntsync-wait 0 e0 0 0 0 1 0) 0) 713)
      (sc-check (= (host-ntsync-wait 0 e0 0 0 0 1 0) -1) 714)
      ;; Semaphore release + acquire + empty poll timeout
      (sc-check (= (host-ntsync-sem-release s0 2) 0) 715)
      (sc-check (= (host-ntsync-wait 0 s0 0 0 0 1 0) 0) 716)
      (sc-check (= (host-ntsync-wait 0 s0 0 0 0 1 0) 0) 717)
      (sc-check (= (host-ntsync-wait 0 s0 0 0 0 1 0) -1) 718)
      ;; 4-object WAIT_ANY returns ready index 2
      (sc-check (= (host-ntsync-event-set e2) 0) 719)
      (sc-check (= (host-ntsync-wait 0 e0 e1 e2 e3 4 0) 2) 720)
      (sc-check (= (host-ntsync-wait 0 e0 e1 e2 e3 4 0) -1) 721)
      ;; 4-object WAIT_ALL: partial set times out atomically; full set succeeds and consumes all 4
      (sc-check (= (host-ntsync-event-set e0) 0) 722)
      (sc-check (= (host-ntsync-event-set e1) 0) 723)
      (sc-check (= (host-ntsync-event-set e2) 0) 724)
      (sc-check (= (host-ntsync-wait 1 e0 e1 e2 e3 4 0) -1) 725)
      (sc-check (= (host-ntsync-event-set e3) 0) 726)
      (sc-check (= (host-ntsync-wait 1 e0 e1 e2 e3 4 0) 0) 727)
      (sc-check (= (host-ntsync-wait 0 e0 e1 e2 e3 4 0) -1) 728)
      ;; Clean close
      (sc-check (= (host-ntsync-close e0) 0) 729)
      (sc-check (= (host-ntsync-close e1) 0) 730)
      (sc-check (= (host-ntsync-close e2) 0) 731)
      (sc-check (= (host-ntsync-close e3) 0) 732)
      (sc-check (= (host-ntsync-close s0) 0) 733))

    ;; Live two-thread multi-object WAIT_ANY and WAIT_ALL through sched-host-wait-multi
    (sched-threads-reset)
    (let ((before-sleeps *sched-conc-ntsync-sleeps*)
          (h0 (host-ntsync-event-create 0 0))
          (h1 (host-ntsync-event-create 0 0)))
      (declare (type (unsigned-byte 64) before-sleeps)
               (type (signed-byte 32) h0 h1))
      (sc-check (and (>= h0 0) (>= h1 0)) 740)
      (when (and (>= h0 0) (>= h1 0))
        (host-sched-lock)
        ;; Single-object call (count < 2) is refused (-2) so single-object waits stay on futex
        (sc-check (= (sched-host-wait-multi 0 0 h0 -1 -1 -1 1 0) -2) 741)
        ;; Timed multi-object wait takes microseconds (1000 us = 1 ms), timing out well under 100 ms
        (let* ((t0 (host-sched-usec))
               (r-to (sched-host-wait-multi 0 0 h0 h1 -1 -1 2 1000))
               (t1 (host-sched-usec))
               (dt (if (> t1 t0) (- t1 t0) 0)))
          (declare (type (unsigned-byte 64) t0 t1 dt) (type (signed-byte 32) r-to))
          (sc-check (and (= r-to -1) (< dt 100000)) 749))
        (setq *sched-stop* sched-stop-running
              *sched-world-stop* 0
              *sc-nt-h0* h0
              *sc-nt-h1* h1
              *sc-nt-stage* 1)
        (setf (aref *thr-state* 1) thread-ready)
        (let ((started (host-sched-start 1)))
          (declare (type (signed-byte 32) started))
          (sc-check (= started 0) 742)
          (when (= started 0)
            (setf (aref *thr-host* 1) 1)
            ;; WAIT_ANY over (h0, h1): worker signals h1 -> returns ready index 1
            (let ((r-any (sched-host-wait-multi 0 0 h0 h1 -1 -1 2 #xFFFFFFFFFFFFFFFF)))
              (declare (type (signed-byte 32) r-any))
              (sc-check (= r-any 1) 743))
            ;; Wake worker (parked via single-object futex sched-block!) for stage 3 WAIT_ALL
            (loop while (/= (aref *thr-state* 1) thread-waiting) do
              (host-sched-wait thread-max 100))
            (setq *sc-nt-stage* 3)
            (sched-wake 1 0)
            ;; WAIT_ALL over (h0, h1): worker signals both h0 and h1 -> returns 0
            (let ((r-all (sched-host-wait-multi 0 1 h0 h1 -1 -1 2 #xFFFFFFFFFFFFFFFF)))
              (declare (type (signed-byte 32) r-all))
              (sc-check (= r-all 0) 744))
            (loop while (/= (aref *thr-host* 1) 0) do
              (host-sched-wait thread-max 100))
            (sc-check (= *sc-nt-stage* 4) 745)
            (sc-check (= (- *sched-conc-ntsync-sleeps* before-sleeps) 3) 746)))
        (host-sched-unlock)
        (sc-check (= (host-ntsync-close h0) 0) 747)
        (sc-check (= (host-ntsync-close h1) 0) 748))))

  ;; 8. Per-caller sched_lock hold/wait profiling (#3414)
  ;; Off by default: zero calls and zero hold-us recorded
  (sched-lock-prof-reset)
  (sched-lock-prof-set 0)
  (sched-lock-enter +sched-lc-ext+)
  (sched-lock-leave)
  (sc-check (= (aref *sched-lock-calls* +sched-lc-ext+) 0) 801)
  (sc-check (= (aref *sched-lock-hold-us* +sched-lc-ext+) 0) 802)

  ;; Enabled: measures a single held interval accurately (busy-wait ~200 us under lock)
  (sched-lock-prof-reset)
  (sched-lock-prof-set 1)
  (sched-lock-enter +sched-lc-ext+)
  (let ((t0 (host-sched-usec)))
    (declare (type (unsigned-byte 64) t0))
    (loop (when (>= (- (host-sched-usec) t0) 200) (return))))
  (sched-lock-leave)
  (sc-check (= (aref *sched-lock-calls* +sched-lc-ext+) 1) 803)
  (sc-check (>= (aref *sched-lock-hold-us* +sched-lc-ext+) 150) 804)
  (sc-check (= (aref *sched-lock-max-us* +sched-lc-ext+)
               (aref *sched-lock-hold-us* +sched-lc-ext+)) 805)

  ;; Sleep exclusion: sched-lock-wait closes the hold interval before sleeping 100 ms,
  ;; so the sleep duration is never misattributed as lock hold time (bound < 80 ms for busy hosts).
  (sched-lock-enter +sched-lc-loop+)
  (sched-lock-wait thread-max 100000 +sched-lc-loop+)
  (sched-lock-leave)
  (sc-check (= (aref *sched-lock-calls* +sched-lc-loop+) 2) 806)
  (sc-check (< (aref *sched-lock-hold-us* +sched-lc-loop+) 80000) 807)

  ;; Live two-thread contention: hold lock for 50 ms while slot 2 starts and blocks
  ;; in sched-lock-enter (+sched-lc-thread+), verifying both hold_us and wait_us.
  (sched-lock-prof-reset)
  (setq *sched-stop* sched-stop-running *sched-world-stop* 0 *sc-nt-stage* 0)
  (setf (aref *thr-state* 2) thread-zombie)
  (sched-lock-enter +sched-lc-loop+)
  (let ((started (host-sched-start 2)))
    (declare (type (signed-byte 32) started))
    (sc-check (= started 0) 808)
    (if (= started 0)
        (progn
          (setf (aref *thr-host* 2) 1)
          (let ((t0 (host-sched-usec)))
            (declare (type (unsigned-byte 64) t0))
            (loop (when (>= (- (host-sched-usec) t0) 50000) (return))))
          (sched-lock-leave)
          ;; Wait for slot 2 to acquire, exit immediately (zombie), and clear *thr-host*
          (sched-lock-enter +sched-lc-loop+)
          (loop while (/= (aref *thr-host* 2) 0) do
            (sched-lock-wait thread-max 100 +sched-lc-loop+))
          (sched-lock-leave)
          (sc-check (>= (aref *sched-lock-calls* +sched-lc-loop+) 2) 809)
          (sc-check (>= (aref *sched-lock-hold-us* +sched-lc-loop+) 25000) 810)
          (sc-check (>= (aref *sched-lock-max-us* +sched-lc-loop+) 25000) 811)
          (sc-check (>= (aref *sched-lock-calls* +sched-lc-thread+) 1) 812)
          (sc-check (>= (aref *sched-lock-wait-us* +sched-lc-thread+) 1000) 813))
        (sched-lock-leave)))

  ;; Signal-to-reacquire wake_us: timed-out sleep (no signal) records 0 wake_us,
  ;; while a signaler holding sched_lock for 50 ms after sched-lock-signal produces
  ;; measurable wake_us (>= 25 ms) on the woken waiter (+sched-lc-wait-sync+).
  (sched-lock-prof-reset)
  (sched-lock-enter +sched-lc-loop+)
  (sched-lock-wait thread-max 5000 +sched-lc-loop+)
  (sched-lock-leave)
  (sc-check (= (aref *sched-lock-wake-us* +sched-lc-loop+) 0) 814)
  (let ((before-futex *sched-conc-futex-sleeps*))
    (declare (type (unsigned-byte 64) before-futex))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 3) thread-waiting
          (aref *thr-wait* 3) 12
          (aref *thr-deadline* 3) no-deadline)
    (let ((started (host-sched-start 3)))
      (declare (type (signed-byte 32) started))
      (sc-check (= started 0) 815)
      (if (= started 0)
          (progn
            (setf (aref *thr-host* 3) 1)
            (loop while (= *sched-conc-futex-sleeps* before-futex) do
              (sched-lock-wait thread-max 1000 +sched-lc-loop+))
            ;; Signal slot 3 while holding sched_lock for 50 ms, then send a late second signal
            ;; at 45 ms so check 816 verifies the earliest signal timestamp is preserved (not overwritten).
            (setf (aref *thr-state* 3) thread-zombie)
            (sched-lock-signal 3)
            (let ((t0 (host-sched-usec)))
              (declare (type (unsigned-byte 64) t0))
              (loop (when (>= (- (host-sched-usec) t0) 45000) (return)))
              (sched-lock-signal 3)
              (loop (when (>= (- (host-sched-usec) t0) 50000) (return))))
            (sched-lock-leave)
            (sched-lock-enter +sched-lc-loop+)
            (loop while (/= (aref *thr-host* 3) 0) do
              (sched-lock-wait thread-max 1000 +sched-lc-loop+))
            (sched-lock-leave)
            (sc-check (>= (aref *sched-lock-wake-us* +sched-lc-wait-sync+) 25000) 816))
          (sched-lock-leave))))
  (sched-lock-prof-set 0)
  (sched-lock-prof-reset)

  (host-write-string "lower_sched_conc: PASS")
  (host-newline)
  nil)

#-ctil (main)
