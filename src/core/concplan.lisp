;;;; concplan.lisp - declarative, cost-driven concurrency, fibering & syncpoint diversification solver.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine or host does not hardcode cooperative fibers vs OS threads vs M:N hybrid fibering, nor does it
;;;; hardcode spin vs timed-wait vs automatic fiber yield vs kernel futex vs batched mux-wait, nor weak-CAS vs
;;;; strong-futex locking. It declares measured facts:
;;;;   - CPU clusters (from core:*cpu-clusters* / defcpucluster: physical cores, SMT, MHz, L3 KiB, relative
;;;;     capacity, and host affinity support);
;;;;   - platform & wait primitives (from core:*api-calls* / src/hostisa/platform/*.lisp & wait/*.lisp:
;;;;     helper-handoff median/p99, kernel-wait CPU, mux-wait lateness/p99, weak-cas, futex-wake);
;;;;   - user-space fiber context-switch cost and optional hardware timed-wait/spin turn costs.
;;;;
;;;; From those declarative facts and an abstract workload (tasks + syncpoints), the solver supports:
;;;;   :static   Ahead-of-time exact policy resolution when workload/wait bounds stay inside one winning regime.
;;;;   :dynamic  Zero-allocation Data-Oriented static-subset runtime evaluator (CONC-RT-TABLE, CONC-RT-STATE,
;;;;             CC-RT-PICK-EXEC, CC-RT-PICK-CLUSTER, CC-RT-PICK-SYNC, CC-RT-SPIN-BUDGET, CC-RT-PICK-LOCK,
;;;;             CC-RT-OBSERVE-SYNC, CC-RT-OBSERVE-LOCK, lowered directly to C99 by ctil).
;;;;   :hybrid   Partitions tasks and syncpoints into :static (provably invariant across declared bounds) vs
;;;;             :dynamic (regime boundary crossed at runtime, requiring cost-gated runtime dispatch).
;;;;
;;;; CONCPLAN-VERIFY independently checks every generated plan for determinism safety, physical core bounds,
;;;; fiber coverage, primitive legality, cost optimality against fixed baselines, and static-regime soundness.
;;;;
;;;; Arch-neutral: names no ISA, vendor, or console. All hardware and OS differences enter strictly as numbers.

(in-package :core)

;;; ---- Runtime constants (shared by static solver and C99-lowered runtime) ------------------------------------

(defconstant +cc-max-clusters+ 8 "maximum CPU clusters stored in a CONC-RT-TABLE")
(defconstant +cc-max-slots+ 64 "maximum adaptive runtime telemetry slots in a CONC-RT-STATE")

;; Execution models (0 = invalid/unplanned)
(defconstant +cc-exec-fiber+ 1 "cooperative user-space fibers on one OS thread")
(defconstant +cc-exec-thread+ 2 "1:1 dedicated OS threads pinned across clusters")
(defconstant +cc-exec-hybrid+ 3 "M:N hybrid fibering: W OS worker threads multiplexing M fibers")

;; Sync / wait diversification mechanisms (0 = invalid/unplanned)
(defconstant +cc-sync-spin+ 1 "bounded busy spin loop (pause / yield)")
(defconstant +cc-sync-timed-wait+ 2 "low-power hardware timed monitor wait")
(defconstant +cc-sync-fiber-yield+ 3 "automatic cooperative context switch to a ready fiber")
(defconstant +cc-sync-futex+ 4 "kernel futex / condvar sleep and wake")
(defconstant +cc-sync-spin-then-futex+ 5 "adaptive short spin up to spin-budget before futex sleep")
(defconstant +cc-sync-mux-wait+ 6 "batched kernel multiplexer wait (fd + timer / multi-waiter)")
(defconstant +cc-sync-ntsync+ 7 "in-kernel multi-object syncpoint wait (wait-any / wait-all)")

;; Lock diversification mechanisms
(defconstant +cc-lock-none+ 0 "lockless single-thread cooperative execution")
(defconstant +cc-lock-weak-cas+ 1 "weak-lock user-space CAS fast path with strong fallback")
(defconstant +cc-lock-futex-strong+ 2 "direct kernel mutex / futex under high contention")

;; Task roles for heterogeneous cluster placement
(defconstant +cc-role-latency+ 0 "latency-critical task (fastest cluster, largest L3)")
(defconstant +cc-role-compute+ 1 "throughput compute worker (performance clusters)")
(defconstant +cc-role-io-wait+ 2 "blocking / I/O wait helper (efficiency / slowest cluster)")

;; Resolution modes
(defconstant +cc-res-static+ 1 "statically resolved ahead-of-time")
(defconstant +cc-res-dynamic+ 2 "runtime cost-gated dispatch required")

;;; ---- Data-Oriented C99-lowerable runtime structs ------------------------------------------------------------

(defstruct (conc-rt-table (:conc-name ccrt-))
  "Zero-allocation host concurrency & sync cost table (C99-lowerable via DEFINE-CONCPLAN-RT-TABLE)."
  (nclusters 0 :type u32)
  (total-cores 1 :type u32)
  (affinity 0 :type u8)
  ;; Cluster indices sorted fastest-first (0..nclusters-1)
  (cl-id (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
         :type (simple-array (unsigned-byte 32) (8)))
  (cl-cores (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (8)))
  (cl-speed (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
            :type (simple-array (unsigned-byte 64) (8)))
  ;; Platform & primitive costs in nanoseconds (integer-only, zero floats)
  (handoff-ns 3000 :type u64)
  (handoff-p99-ns 10000 :type u64)
  (kernel-wait-ns 1500 :type u64)
  (mux-late-ns 50000 :type u64)
  (mux-p99-ns 150000 :type u64)
  (ntsync-nosleep-ns 0 :type u64)
  (ntsync-wait-ns 0 :type u64)
  (ntsync-p99-ns 0 :type u64)
  (fiber-switch-ns 25 :type u64)
  (spin-turn-ns 0 :type u32)
  (mwait-turn-ns 0 :type u32)
  (mwait-busy-permille 1000 :type u32)
  (weak-cas-ns 15 :type u64)
  (futex-wake-ns 2000 :type u64)
  (oversub-penalty-ns 12000 :type u64))

(defstruct (conc-rt-state (:conc-name ccrs-))
  "Zero-allocation adaptive per-slot runtime telemetry (integer EWMA, C99-lowerable)."
  (ewma-wait-ns (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
                :type (simple-array (unsigned-byte 64) (64)))
  (ewma-p99-ns (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
               :type (simple-array (unsigned-byte 64) (64)))
  (ewma-contend (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
                :type (simple-array (unsigned-byte 32) (64)))
  (samples (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (64)))
  (last-sync (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
             :type (simple-array (unsigned-byte 8) (64)))
  (last-lock (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
             :type (simple-array (unsigned-byte 8) (64)))
  (adapt-switches 0 :type u32))

;;; ---- Saturating arithmetic & packing helpers (static subset, C99-lowerable) ---------------------------------

(defun cc-rt-sat-add (a b)
  (declare (type u64 a b))
  (if (> a (- #xFFFFFFFFFFFFFFFF b)) #xFFFFFFFFFFFFFFFF (+ a b)))

(defun cc-rt-sat-mul (a b)
  (declare (type u64 a b))
  (if (and (/= b 0) (> a (floor #xFFFFFFFFFFFFFFFF b))) #xFFFFFFFFFFFFFFFF (* a b)))

(defun cc-rt-pack-exec (mode workers fpw)
  "Pack (mode, workers, fibers-per-worker) into one u32: mode[7:0] | workers[15:8] | fpw[23:16]."
  (declare (type u32 mode workers fpw))
  (logior (logand mode #xFF)
          (ash (logand workers #xFF) 8)
          (ash (logand fpw #xFF) 16)))

(defun cc-rt-exec-mode (packed)
  (declare (type u32 packed))
  (logand packed #xFF))

(defun cc-rt-exec-workers (packed)
  (declare (type u32 packed))
  (logand (ash packed -8) #xFF))

(defun cc-rt-exec-fpw (packed)
  (declare (type u32 packed))
  (logand (ash packed -16) #xFF))

;;; ---- Runtime cost evaluators (static subset, C99-lowerable) -------------------------------------------------

(defun cc-rt-fiber-cost (tbl tasks work-ns switches)
  "Expected makespan+overhead cost (ns) of running TASKS cooperatively as fibers on 1 OS thread."
  (declare (type conc-rt-table tbl) (type u32 tasks switches) (type u64 work-ns))
  (let* ((total-work (cc-rt-sat-mul (if (= tasks 0) 1 tasks) work-ns))
         (sw-cost (cc-rt-sat-mul switches (ccrt-fiber-switch-ns tbl))))
    (declare (type u64 total-work sw-cost))
    (cc-rt-sat-add total-work sw-cost)))

(defun cc-rt-thread-cost (tbl tasks work-ns switches contend-permille)
  "Expected cost (ns) of running TASKS on 1:1 dedicated OS threads across available cores."
  (declare (type conc-rt-table tbl) (type u32 tasks switches contend-permille) (type u64 work-ns))
  (let* ((cores (max 1 (ccrt-total-cores tbl)))
         (n (max 1 tasks))
         (handoff (ccrt-handoff-ns tbl)))
    (declare (type u32 cores n) (type u64 handoff))
    ;; Priced out when host has no threads (handoff >= 100ms) or only 1 core
    (when (or (<= cores 1) (>= handoff 100000000))
      (return-from cc-rt-thread-cost #xFFFFFFFFFFFFFFFF))
    (let* ((waves (floor (+ n (1- cores)) cores))
           (par-work (cc-rt-sat-mul waves work-ns))
           (sw-cost (cc-rt-sat-mul switches handoff))
           (oversub (if (> n cores)
                        (cc-rt-sat-mul (- n cores)
                                       (cc-rt-sat-add (ccrt-oversub-penalty-ns tbl) handoff))
                        0))
           ;; Contention cost scales with contend-permille and active thread count
           (cont-base (cc-rt-sat-mul (cc-rt-sat-mul switches contend-permille)
                                     (cc-rt-sat-add (ccrt-kernel-wait-ns tbl) handoff)))
           (cont-cost (floor (cc-rt-sat-mul cont-base (if (> n 1) (1- n) 0)) 1000)))
      (declare (type u32 waves) (type u64 par-work sw-cost oversub cont-base cont-cost))
      (cc-rt-sat-add (cc-rt-sat-add par-work sw-cost)
                     (cc-rt-sat-add oversub cont-cost)))))

(defun cc-rt-hybrid-cost (tbl tasks workers work-ns switches contend-permille)
  "Expected cost (ns) of M:N hybrid fibering: WORKERS OS threads multiplexing TASKS cooperative fibers."
  (declare (type conc-rt-table tbl) (type u32 tasks workers switches contend-permille) (type u64 work-ns))
  (let* ((cores (max 1 (ccrt-total-cores tbl)))
         (handoff (ccrt-handoff-ns tbl)))
    (declare (type u32 cores) (type u64 handoff))
    (when (or (<= cores 1) (<= workers 1) (> workers cores) (<= tasks workers) (>= handoff 100000000))
      (return-from cc-rt-hybrid-cost #xFFFFFFFFFFFFFFFF))
    ;; Fibers per worker execute cooperatively with cheap user-space switches; only cross-worker
    ;; wakeups (~switches / fpw, at least 1 if switches > 0) pay kernel handoff.
    (let* ((fpw (floor (+ tasks (1- workers)) workers))
           (par-work (cc-rt-sat-mul fpw work-ns))
           ;; Intra-worker switches stay in user space; cross-worker switches scale with (workers-1)/tasks
           (xsw (if (= switches 0) 0
                    (max 1 (floor (* switches (1- workers)) (max 1 tasks)))))
           (isw (if (>= switches xsw) (- switches xsw) 0))
           (sw-cost (cc-rt-sat-add (cc-rt-sat-mul isw (ccrt-fiber-switch-ns tbl))
                                   (cc-rt-sat-mul xsw handoff)))
           ;; Contention only among the W active OS workers (not all M fibers!)
           (cont-base (cc-rt-sat-mul (cc-rt-sat-mul xsw contend-permille)
                                     (cc-rt-sat-add (ccrt-kernel-wait-ns tbl) handoff)))
           (cont-cost (floor (cc-rt-sat-mul cont-base (1- workers)) 1000)))
      (declare (type u32 fpw xsw isw) (type u64 par-work sw-cost cont-base cont-cost))
      (cc-rt-sat-add (cc-rt-sat-add par-work sw-cost) cont-cost))))

(defun cc-rt-pick-exec (tbl tasks work-ns switches contend-permille deterministic-p)
  "Choose minimum-cost execution model (fiber vs 1:1 thread vs M:N hybrid) -> packed u32."
  (declare (type conc-rt-table tbl)
           (type u32 tasks switches contend-permille deterministic-p)
           (type u64 work-ns))
  (let ((n (max 1 tasks)))
    (declare (type u32 n))
    (when (or (/= deterministic-p 0) (<= n 1))
      (return-from cc-rt-pick-exec (cc-rt-pack-exec +cc-exec-fiber+ 1 n)))
    (let* ((best-mode +cc-exec-fiber+)
           (best-w 1)
           (best-fpw n)
           (best-cost (cc-rt-fiber-cost tbl n work-ns switches))
           (tcost (cc-rt-thread-cost tbl n work-ns switches contend-permille))
           (cores (max 1 (ccrt-total-cores tbl))))
      (declare (type u32 best-mode best-w best-fpw cores) (type u64 best-cost tcost))
      (when (< tcost best-cost)
        (setq best-mode +cc-exec-thread+ best-w n best-fpw 1 best-cost tcost))
      ;; Search all legal M:N hybrid worker counts W in [2 .. min(n-1, cores)]
      (let ((w-max (min (1- n) cores)))
        (declare (type u32 w-max))
        (when (>= w-max 2)
          (let ((w 2))
            (declare (type u32 w))
            (loop while (<= w w-max) do
              (let ((hcost (cc-rt-hybrid-cost tbl n w work-ns switches contend-permille)))
                (declare (type u64 hcost))
                (when (< hcost best-cost)
                  (setq best-mode +cc-exec-hybrid+
                        best-w w
                        best-fpw (floor (+ n (1- w)) w)
                        best-cost hcost)))
              (setq w (1+ w))))))
      (cc-rt-pack-exec best-mode best-w best-fpw))))

(defun cc-rt-pick-cluster (tbl role)
  "Pick best cluster ID from TBL (already sorted fastest-first) for task ROLE (+CC-ROLE-*+)."
  (declare (type conc-rt-table tbl) (type u32 role))
  (let ((nc (ccrt-nclusters tbl)))
    (declare (type u32 nc))
    (when (= nc 0)
      (return-from cc-rt-pick-cluster 0))
    (cond
      ((= role +cc-role-latency+) (aref (ccrt-cl-id tbl) 0))
      ((= role +cc-role-io-wait+) (aref (ccrt-cl-id tbl) (1- nc)))
      ;; Compute workers prefer performance cluster (cluster 1 if 3+ heterogeneous tiers with a 1-core prime,
      ;; else cluster 0)
      ((and (>= nc 3) (<= (aref (ccrt-cl-cores tbl) 0) 1))
       (aref (ccrt-cl-id tbl) 1))
      (t (aref (ccrt-cl-id tbl) 0)))))

(defun cc-rt-spin-budget (tbl wait-ns wait-p99-ns late-weight)
  "Compute optimal spin budget (ns) before sleeping via futex; 0 when spinning is never cheaper."
  (declare (type conc-rt-table tbl) (type u64 wait-ns wait-p99-ns) (type u32 late-weight))
  (let* ((lw (max 1 late-weight))
         (sleep-entry (cc-rt-sat-add (ccrt-kernel-wait-ns tbl) (ccrt-handoff-ns tbl)))
         (sleep-jitter (cc-rt-sat-mul lw (floor (ccrt-handoff-p99-ns tbl) 4)))
         (break-even (cc-rt-sat-add sleep-entry sleep-jitter)))
    (declare (type u32 lw) (type u64 sleep-entry sleep-jitter break-even))
    (cond
      ((= (ccrt-spin-turn-ns tbl) 0) 0)
      ((<= wait-ns 0) 0)
      ((>= wait-p99-ns (* 2 break-even))
       ;; Heavy tail: cap spin at min(break-even, 2 * median wait) so median hits spin and tail sleeps
       (min break-even (cc-rt-sat-mul 2 wait-ns)))
      ((<= wait-ns break-even) (min wait-ns break-even))
      (t 0))))

(defun cc-rt-sync-cost (tbl mech wait-ns wait-p99-ns ready-fibers waiters late-weight fd-mux-p)
  "Expected cost (ns) of sync/wait mechanism MECH (+CC-SYNC-*+), or #xFFFFFFFFFFFFFFFF if illegal."
  (declare (type conc-rt-table tbl)
           (type u32 mech ready-fibers waiters late-weight fd-mux-p)
           (type u64 wait-ns wait-p99-ns))
  (let ((lw (max 1 late-weight))
        (wmax (max wait-ns wait-p99-ns))
        (nw (max 1 waiters)))
    (declare (type u32 lw nw) (type u64 wmax))
    (cond
      ;; 1. Bounded busy spin: pays CPU time + half-turn lateness; penalizes tail CPU burn
      ((= mech +cc-sync-spin+)
       (let ((pt (ccrt-spin-turn-ns tbl)))
         (declare (type u32 pt))
         (when (= pt 0) (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
         ;; Expected CPU burn blends median (75%) and p99 (25%)
         (let ((burn (floor (cc-rt-sat-add (cc-rt-sat-mul 3 wait-ns) wmax) 4))
               (lat (cc-rt-sat-mul lw (floor pt 2))))
           (declare (type u64 burn lat))
           (cc-rt-sat-add burn lat))))
      ;; 2. Hardware timed wait (mwaitx / equivalent): reduced CPU busy share
      ((= mech +cc-sync-timed-wait+)
       (let ((mt (ccrt-mwait-turn-ns tbl)))
         (declare (type u32 mt))
         (when (= mt 0) (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
         (let* ((burn (floor (cc-rt-sat-add (cc-rt-sat-mul 3 wait-ns) wmax) 4))
                (busy (floor (cc-rt-sat-mul burn (ccrt-mwait-busy-permille tbl)) 1000))
                (lat (cc-rt-sat-mul lw (floor mt 2))))
           (declare (type u64 burn busy lat))
           (cc-rt-sat-add busy lat))))
      ;; 3. Automatic cooperative context switch to another ready fiber on the same worker
      ((= mech +cc-sync-fiber-yield+)
       (when (= ready-fibers 0)
         (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
       ;; Pays 2 user-space switches (out + back); core stays 100% productive on another ready fiber!
       ;; Slight latency jitter proportional to one switch round-trip.
       (let ((sw2 (cc-rt-sat-mul 2 (ccrt-fiber-switch-ns tbl))))
         (declare (type u64 sw2))
         (cc-rt-sat-add sw2 (cc-rt-sat-mul lw (ccrt-fiber-switch-ns tbl)))))
      ;; 4. Kernel futex / condvar sleep + wake
      ((= mech +cc-sync-futex+)
       (when (>= (ccrt-handoff-ns tbl) 100000000)
         (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
       (let* ((entry (cc-rt-sat-add (ccrt-kernel-wait-ns tbl) (ccrt-handoff-ns tbl)))
              ;; Wake lateness scales with median handoff + 1/8 p99 tail
              (late (cc-rt-sat-add (floor (ccrt-handoff-ns tbl) 2)
                                   (floor (ccrt-handoff-p99-ns tbl) 8))))
         (declare (type u64 entry late))
         (cc-rt-sat-add entry (cc-rt-sat-mul lw late))))
      ;; 5. Adaptive spin-then-futex: spins up to budget to catch fast median, sleeps on long tail
      ((= mech +cc-sync-spin-then-futex+)
       (when (or (= (ccrt-spin-turn-ns tbl) 0) (>= (ccrt-handoff-ns tbl) 100000000))
         (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
       (let ((budget (cc-rt-spin-budget tbl wait-ns wmax lw)))
         (declare (type u64 budget))
         ;; Only meaningful when median is within budget and tail exceeds budget
         (when (or (= budget 0) (> wait-ns budget) (<= wmax budget))
           (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
         ;; 90% fast-path spin (cost ~ wait-ns) + 10% slow-path (budget + futex cost)
         (let* ((fast-cost (cc-rt-sat-add wait-ns (cc-rt-sat-mul lw (floor (ccrt-spin-turn-ns tbl) 2))))
                (futex-cost (cc-rt-sync-cost tbl +cc-sync-futex+ wait-ns wmax 0 nw lw 0))
                (slow-cost (cc-rt-sat-add budget futex-cost)))
           (declare (type u64 fast-cost futex-cost slow-cost))
           (floor (cc-rt-sat-add (cc-rt-sat-mul 9 fast-cost) slow-cost) 10))))
      ;; 6. Batched kernel mux-wait (io_uring / epoll / kevent / poll): amortizes wait across multiple waiters/fds
      ((= mech +cc-sync-mux-wait+)
       (when (and (= fd-mux-p 0) (< nw 2))
         (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
       (when (>= (ccrt-handoff-ns tbl) 100000000)
         (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
       ;; Amortized per-waiter syscall + mux lateness; wins when fd-mux-p=1 or multi-waiter batching
       ;; beats paying N separate futex wakes.
       (let* ((per-cpu (floor (ccrt-kernel-wait-ns tbl) nw))
              (lat (cc-rt-sat-mul lw (floor (ccrt-mux-late-ns tbl) nw))))
         (declare (type u64 per-cpu lat))
         (cc-rt-sat-add per-cpu lat)))
      ;; 7. In-kernel multi-object syncpoint wait (wait-any / wait-all over sync objects, not fds):
      ;;    each waiting thread pays its own full ioctl entry (nosleep + wake) and wake tail (no / nw).
      ((= mech +cc-sync-ntsync+)
       (when (or (= (ccrt-ntsync-wait-ns tbl) 0)
                 (>= (ccrt-handoff-ns tbl) 100000000)
                 (/= fd-mux-p 0))
         (return-from cc-rt-sync-cost #xFFFFFFFFFFFFFFFF))
       (let* ((nosleep (ccrt-ntsync-nosleep-ns tbl))
              (wake (ccrt-ntsync-wait-ns tbl))
              (p99 (ccrt-ntsync-p99-ns tbl))
              (entry (cc-rt-sat-add nosleep wake))
              (late (cc-rt-sat-add (floor wake 2) (floor p99 8))))
         (declare (type u64 nosleep wake p99 entry late))
         (cc-rt-sat-add entry (cc-rt-sat-mul lw late))))
      (t #xFFFFFFFFFFFFFFFF))))

(defun cc-rt-pick-sync (tbl wait-ns wait-p99-ns ready-fibers waiters late-weight fd-mux-p)
  "Choose minimum-cost sync/wait primitive (+CC-SYNC-*+) from TBL."
  (declare (type conc-rt-table tbl)
           (type u32 ready-fibers waiters late-weight fd-mux-p)
           (type u64 wait-ns wait-p99-ns))
  (let ((best +cc-sync-futex+)
        (best-cost #xFFFFFFFFFFFFFFFF)
        (m 1))
    (declare (type u32 best m) (type u64 best-cost))
    (loop while (<= m 7) do
      (let ((c (cc-rt-sync-cost tbl m wait-ns wait-p99-ns ready-fibers waiters late-weight fd-mux-p)))
        (declare (type u64 c))
        (when (< c best-cost)
          (setq best m best-cost c)))
      (setq m (1+ m)))
    best))

(defun cc-rt-lock-cost (tbl mech contend-permille waiters fiber-only-p)
  "Expected cost (ns) of lock mechanism MECH (+CC-LOCK-*+), or #xFFFFFFFFFFFFFFFF if illegal."
  (declare (type conc-rt-table tbl) (type u32 mech contend-permille waiters fiber-only-p))
  (let ((cp (min 1000 contend-permille))
        (nw (max 1 waiters)))
    (declare (type u32 cp nw))
    (cond
      ((= mech +cc-lock-none+)
       (if (/= fiber-only-p 0) 0 #xFFFFFFFFFFFFFFFF))
      ((= mech +cc-lock-weak-cas+)
       (let* ((cas (ccrt-weak-cas-ns tbl))
              ;; Contended fallback pays CAS retries proportional to waiters + futex wake/handoff
              (retry-cost (cc-rt-sat-mul cas (cc-rt-sat-mul 4 nw)))
              (slow-path (cc-rt-sat-add retry-cost
                                        (cc-rt-sat-add (ccrt-kernel-wait-ns tbl)
                                                       (ccrt-futex-wake-ns tbl)))))
         (declare (type u64 cas retry-cost slow-path))
         (cc-rt-sat-add cas (floor (cc-rt-sat-mul cp slow-path) 1000))))
      ((= mech +cc-lock-futex-strong+)
       (when (>= (ccrt-handoff-ns tbl) 100000000)
         (return-from cc-rt-lock-cost #xFFFFFFFFFFFFFFFF))
       ;; Direct queued kernel lock: higher uncontended floor than weak-CAS, but avoids CAS retry storms
       ;; under heavy contention (waiters * retry-cost).
       (let* ((base (cc-rt-sat-add (floor (ccrt-kernel-wait-ns tbl) 2)
                                   (ccrt-weak-cas-ns tbl)))
              (qcost (cc-rt-sat-add (ccrt-kernel-wait-ns tbl) (ccrt-futex-wake-ns tbl))))
         (declare (type u64 base qcost))
         (cc-rt-sat-add base (floor (cc-rt-sat-mul cp qcost) 1000))))
      (t #xFFFFFFFFFFFFFFFF))))

(defun cc-rt-pick-lock (tbl contend-permille waiters fiber-only-p)
  "Choose minimum-cost locking strategy (+CC-LOCK-*+) from TBL."
  (declare (type conc-rt-table tbl) (type u32 contend-permille waiters fiber-only-p))
  (when (/= fiber-only-p 0)
    (return-from cc-rt-pick-lock +cc-lock-none+))
  (let ((c-weak (cc-rt-lock-cost tbl +cc-lock-weak-cas+ contend-permille waiters 0))
        (c-strong (cc-rt-lock-cost tbl +cc-lock-futex-strong+ contend-permille waiters 0)))
    (declare (type u64 c-weak c-strong))
    (if (<= c-weak c-strong) +cc-lock-weak-cas+ +cc-lock-futex-strong+)))

;;; ---- Adaptive runtime state tracker (static subset, C99-lowerable) ------------------------------------------

(defun cc-rt-state-reset (st)
  (declare (type conc-rt-state st))
  (setf (ccrs-adapt-switches st) 0)
  (dotimes (i +cc-max-slots+)
    (setf (aref (ccrs-ewma-wait-ns st) i) 0
          (aref (ccrs-ewma-p99-ns st) i) 0
          (aref (ccrs-ewma-contend st) i) 0
          (aref (ccrs-samples st) i) 0
          (aref (ccrs-last-sync st) i) 0
          (aref (ccrs-last-lock st) i) 0))
  st)

(defun cc-rt-observe-sync (tbl st slot obs-wait-ns ready-fibers waiters late-weight fd-mux-p)
  "Record observed wait duration OBS-WAIT-NS for SLOT, update integer EWMA + decaying tail peak, and
   return the dynamically chosen +CC-SYNC-*+ mechanism."
  (declare (type conc-rt-table tbl) (type conc-rt-state st)
           (type u32 slot ready-fibers waiters late-weight fd-mux-p)
           (type u64 obs-wait-ns))
  (let* ((s (logand slot 63))
         (cnt (aref (ccrs-samples st) s))
         (ew 0) (ep 0))
    (declare (type u32 s cnt) (type u64 ew ep))
    (if (= cnt 0)
        (setq ew obs-wait-ns ep obs-wait-ns)
        (let ((old-w (aref (ccrs-ewma-wait-ns st) s))
              (old-p (aref (ccrs-ewma-p99-ns st) s)))
          (declare (type u64 old-w old-p))
          ;; EWMA alpha = 1/4 for median wait; fast-rise / slow-decay (15/16) envelope for tail p99
          (setq ew (floor (cc-rt-sat-add (cc-rt-sat-mul 3 old-w) obs-wait-ns) 4))
          (setq ep (if (> obs-wait-ns old-p)
                       obs-wait-ns
                       (floor (cc-rt-sat-add (cc-rt-sat-mul 15 old-p) obs-wait-ns) 16)))))
    (setf (aref (ccrs-ewma-wait-ns st) s) ew
          (aref (ccrs-ewma-p99-ns st) s) ep
          (aref (ccrs-samples st) s) (if (< cnt #xFFFFFFFF) (1+ cnt) cnt))
    (let ((pick (cc-rt-pick-sync tbl ew ep ready-fibers waiters late-weight fd-mux-p))
          (prev (aref (ccrs-last-sync st) s)))
      (declare (type u32 pick prev))
      (when (and (/= prev 0) (/= prev pick))
        (setf (ccrs-adapt-switches st) (+ (ccrs-adapt-switches st) 1)))
      (setf (aref (ccrs-last-sync st) s) pick)
      pick)))

(defun cc-rt-observe-lock (tbl st slot contended-p waiters fiber-only-p)
  "Record whether SLOT contended (CONTENDED-P /= 0), update contention permille EWMA, and return +CC-LOCK-*+."
  (declare (type conc-rt-table tbl) (type conc-rt-state st)
           (type u32 slot contended-p waiters fiber-only-p))
  (let* ((s (logand slot 63))
         (sample (if (/= contended-p 0) 1000 0))
         (cnt (aref (ccrs-samples st) s))
         (ec (if (= cnt 0) sample
                 (floor (+ (* 3 (aref (ccrs-ewma-contend st) s)) sample) 4))))
    (declare (type u32 s sample cnt ec))
    (setf (aref (ccrs-ewma-contend st) s) ec
          (aref (ccrs-samples st) s) (if (< cnt #xFFFFFFFF) (1+ cnt) cnt))
    (let ((pick (cc-rt-pick-lock tbl ec waiters fiber-only-p))
          (prev (aref (ccrs-last-lock st) s)))
      (declare (type u32 pick prev))
      (when (and (/= prev 0) (/= prev pick))
        (setf (ccrs-adapt-switches st) (+ (ccrs-adapt-switches st) 1)))
      (setf (aref (ccrs-last-lock st) s) pick)
      pick)))

;;; ---- Build-time declarative registry, static AOT solver, hybrid partitioner & formal verifier ----------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *concplan-hosts* nil "((host-keyword . plist) ...): registered concurrency host cost models")

  (defstruct (conc-task (:conc-name ct-))
    (id 0)
    (role :compute)       ; :latency | :compute | :io-wait
    (work-ns 10000)       ; median / minimum work per quantum (ns)
    (work-max-ns nil)     ; optional upper bound for static vs dynamic regime test
    (switches 1)          ; expected sync/context switches per quantum
    (contend-permille 0)  ; expected lock contention in permille (0..1000)
    (label ""))

  (defstruct (conc-sync (:conc-name cs-))
    (id 0)
    (wait-ns 1000)        ; expected median wait duration (ns)
    (wait-p99-ns nil)     ; expected 99th-percentile wait duration (ns)
    (wait-max-ns nil)     ; optional upper bound of median wait for static vs dynamic regime test
    (ready-fibers 0)      ; ready sibling fibers available on the same worker
    (waiters 1)           ; concurrent waiters on this syncpoint/mux
    (late-weight 1)       ; cost multiplier per ns of wake lateness
    (fd-mux-p nil)        ; t when waitable via kernel fd multiplexer
    (bounded-p t)         ; nil when runtime duration/contention is unbounded -> :dynamic
    (label ""))

  (defun concplan-host (host)
    (or (cdr (assoc host *concplan-hosts*))
        (error "concplan: no host ~S (define-conc-host)" host)))

  (defun concplan-hosts ()
    (mapcar #'car *concplan-hosts*))

  (defun conc-cluster-speed (cl)
    (* (or (getf cl :capacity) 1024) (or (getf cl :clock-mhz) 1000)))

  (defun conc-sort-clusters (clusters)
    "Sort CLUSTERS ((id :cores N :clock-mhz M :l3-kib L :capacity C ...) ...) fastest-first."
    (sort (copy-list clusters)
          (lambda (a b)
            (let ((sa (conc-cluster-speed (cdr a))) (sb (conc-cluster-speed (cdr b))))
              (or (> sa sb)
                  (and (= sa sb)
                       (> (or (getf (cdr a) :l3-kib) 0) (or (getf (cdr b) :l3-kib) 0))))))))

  (defun register-conc-host (host props)
    (let* ((raw-cl (or (getf props :clusters)
                       '((0 :cores 1 :smt 1 :clock-mhz 2000 :l3-kib 2048 :capacity 1024))))
           (sorted (conc-sort-clusters raw-cl))
           (total-cores (max 1 (reduce #'+ sorted :key (lambda (c) (or (getf (cdr c) :cores) 1)))))
           (aff (if (member :affinity props) (getf props :affinity) t))
           (handoff (or (getf props :handoff-ns) 3000))
           (handoff-p99 (or (getf props :handoff-p99-ns) (* 3 handoff)))
           (kwait (or (getf props :kernel-wait-ns) 1500))
           (mux-late (or (getf props :mux-late-ns) 50000))
           (mux-p99 (or (getf props :mux-p99-ns) (* 3 mux-late)))
           (nt-nosleep (or (getf props :ntsync-nosleep-ns) 0))
           (nt-wait (or (getf props :ntsync-wait-ns) 0))
           (nt-p99 (or (getf props :ntsync-p99-ns) (if (> nt-wait 0) (* 2 nt-wait) 0)))
           (fsw (or (getf props :fiber-switch-ns) 25))
           (spin (if (member :spin-turn-ns props) (getf props :spin-turn-ns) 0))
           (mwait (or (getf props :mwait-turn-ns) 0))
           (mbusy (or (getf props :mwait-busy-permille) 1000))
           (wcas (or (getf props :weak-cas-ns) 15))
           (fwake (or (getf props :futex-wake-ns) (max 500 (floor handoff 2))))
           (oversub (or (getf props :oversub-penalty-ns) (max 4000 (* 2 handoff)))))
      (let ((norm (list :clusters sorted :total-cores total-cores :affinity aff
                        :handoff-ns handoff :handoff-p99-ns handoff-p99
                        :kernel-wait-ns kwait :mux-late-ns mux-late :mux-p99-ns mux-p99
                        :ntsync-nosleep-ns nt-nosleep :ntsync-wait-ns nt-wait :ntsync-p99-ns nt-p99
                        :fiber-switch-ns fsw :spin-turn-ns spin
                        :mwait-turn-ns mwait :mwait-busy-permille mbusy
                        :weak-cas-ns wcas :futex-wake-ns fwake :oversub-penalty-ns oversub)))
        (setq *concplan-hosts*
              (cons (cons host norm) (remove host *concplan-hosts* :key #'car)))
        host)))

  (defun conc-api-cost-field (api cmd key &optional (default 0))
    "Read measured cost field KEY from core:*api-calls* for API command CMD."
    (let ((p (and api (api-call-props api cmd))))
      (cond ((null p) default)
            ((member key '(:late :p99)) (or (getf p key) (getf (getf p :cost) key) default))
            (t (or (getf (getf p :cost) key) (getf p key) default)))))

  (defun concplan-host-from-env (host &key platform-api wait-api ntsync-api clusters (affinity nil aff-p)
                                           (fiber-switch-ns 25) spin-turn-ns mwait-turn-ns
                                           mwait-busy-permille weak-cas-ns)
    "Derive and register concurrency host HOST directly from core:*cpu-clusters* (cputopo.lisp),
     core:*api-calls* (src/hostisa/platform/*.lisp & wait/*.lisp), and core:wait-prices (wait.lisp)."
    (let* ((env-cl (or clusters
                       (and (boundp '*cpu-clusters*) (symbol-value '*cpu-clusters*))
                       '((0 :cores 1 :smt 1 :clock-mhz 2000 :l3-kib 2048 :capacity 1024))))
           (env-aff (cond
                      (aff-p affinity)
                      ((boundp '*cpu-affinity*) (symbol-value '*cpu-affinity*))
                      (t t)))
           (handoff (conc-api-cost-field platform-api "helper-handoff" :cpu 3000))
           (handoff-p99 (conc-api-cost-field platform-api "helper-handoff" :p99 (* 3 handoff)))
           (kwait (conc-api-cost-field platform-api "kernel-wait" :cpu 1500))
           ;; Prefer wait-api's mux-wait lateness over platform-api's fallback mux-wait
           (mux-src (if (and wait-api (api-call-props wait-api "mux-wait")) wait-api platform-api))
           (mux-late (conc-api-cost-field mux-src "mux-wait" :late 50000))
           (mux-p99 (conc-api-cost-field mux-src "mux-wait" :p99 (* 3 mux-late)))
           (nt-nosleep (conc-api-cost-field ntsync-api "nosleep" :cpu 0))
           (nt-wait (conc-api-cost-field ntsync-api "wait-any" :cpu 0))
           (nt-p99 (conc-api-cost-field ntsync-api "wait-any" :p99 0))
           (wp (wait-prices))
           (spin (or spin-turn-ns (first wp)))
           (mwait (or mwait-turn-ns (second wp) 0))
           (mbusy (or mwait-busy-permille (third wp) 1000))
           (wcas (or weak-cas-ns (conc-api-cost-field platform-api "weak-cas" :cpu 15)))
           (fwake (conc-api-cost-field platform-api "futex-wake" :cpu (max 500 (floor handoff 2)))))
      (register-conc-host host
                          (list :clusters env-cl :affinity env-aff
                                :handoff-ns handoff :handoff-p99-ns handoff-p99
                                :kernel-wait-ns kwait :mux-late-ns mux-late :mux-p99-ns mux-p99
                                :ntsync-nosleep-ns nt-nosleep :ntsync-wait-ns nt-wait :ntsync-p99-ns nt-p99
                                :fiber-switch-ns fiber-switch-ns :spin-turn-ns spin
                                :mwait-turn-ns mwait :mwait-busy-permille mbusy
                                :weak-cas-ns wcas :futex-wake-ns fwake))))

  (defun concplan-make-rt-table (host)
    "Build a populated CONC-RT-TABLE in memory from declarative HOST."
    (let* ((h (concplan-host host))
           (tbl (make-conc-rt-table))
           (cls (getf h :clusters))
           (nc (min +cc-max-clusters+ (length cls))))
      (setf (ccrt-nclusters tbl) nc
            (ccrt-total-cores tbl) (getf h :total-cores)
            (ccrt-affinity tbl) (if (getf h :affinity) 1 0)
            (ccrt-handoff-ns tbl) (getf h :handoff-ns)
            (ccrt-handoff-p99-ns tbl) (getf h :handoff-p99-ns)
            (ccrt-kernel-wait-ns tbl) (getf h :kernel-wait-ns)
            (ccrt-mux-late-ns tbl) (getf h :mux-late-ns)
            (ccrt-mux-p99-ns tbl) (getf h :mux-p99-ns)
            (ccrt-ntsync-nosleep-ns tbl) (getf h :ntsync-nosleep-ns)
            (ccrt-ntsync-wait-ns tbl) (getf h :ntsync-wait-ns)
            (ccrt-ntsync-p99-ns tbl) (getf h :ntsync-p99-ns)
            (ccrt-fiber-switch-ns tbl) (getf h :fiber-switch-ns)
            (ccrt-spin-turn-ns tbl) (getf h :spin-turn-ns)
            (ccrt-mwait-turn-ns tbl) (getf h :mwait-turn-ns)
            (ccrt-mwait-busy-permille tbl) (getf h :mwait-busy-permille)
            (ccrt-weak-cas-ns tbl) (getf h :weak-cas-ns)
            (ccrt-futex-wake-ns tbl) (getf h :futex-wake-ns)
            (ccrt-oversub-penalty-ns tbl) (getf h :oversub-penalty-ns))
      (loop for c in cls for i from 0 below nc do
        (setf (aref (ccrt-cl-id tbl) i) (car c)
              (aref (ccrt-cl-cores tbl) i) (or (getf (cdr c) :cores) 1)
              (aref (ccrt-cl-speed tbl) i) (conc-cluster-speed (cdr c))))
      tbl))

  (defun conc-exec-keyword (code)
    (ecase code (1 :fiber) (2 :thread) (3 :hybrid)))

  (defun conc-sync-keyword (code)
    (ecase code (1 :spin) (2 :timed-wait) (3 :fiber-yield) (4 :futex) (5 :spin-then-futex) (6 :mux-wait) (7 :ntsync)))

  (defun conc-lock-keyword (code)
    (ecase code (0 :none) (1 :weak-cas) (2 :strong-futex)))

  (defun conc-role-code (role)
    (ecase role (:latency +cc-role-latency+) (:compute +cc-role-compute+) (:io-wait +cc-role-io-wait+)))

  (defun concplan-place-tasks (host tasks exec-mode workers)
    "Place TASKS across HOST's clusters according to EXEC-MODE and WORKERS."
    (let* ((tbl (concplan-make-rt-table host))
           (h (concplan-host host))
           (cls (getf h :clusters))
           (rem (mapcar (lambda (c) (cons (car c) (or (getf (cdr c) :cores) 1))) cls))
           (out nil))
      (labels ((take-core (pref-id &optional reverse-p)
                 (let ((slot (assoc pref-id rem)))
                   (cond
                     ((and slot (> (cdr slot) 0))
                      (decf (cdr slot))
                      pref-id)
                     (t
                      (let ((order (if reverse-p (reverse rem) rem)))
                        (dolist (c order nil)
                          (when (> (cdr c) 0)
                            (decf (cdr c))
                            (return (car c))))))))))
        (let ((w-idx 0))
          (dolist (tk tasks (nreverse out))
            (let* ((role (ct-role tk))
                   (pref (cc-rt-pick-cluster tbl (conc-role-code role))))
              (case exec-mode
                (:fiber
                 (push (list :id (ct-id tk) :label (ct-label tk) :kind :fiber :worker 0 :cluster pref) out))
                (:thread
                 (let ((cid (or (take-core pref (eq role :io-wait)) pref)))
                   (push (list :id (ct-id tk) :label (ct-label tk) :kind :thread :cluster cid
                               :pinned (and (getf h :affinity) t))
                         out)))
                (:hybrid
                 (let* ((w (mod w-idx (max 1 workers)))
                        (cid (or (take-core pref (eq role :io-wait)) pref)))
                   (incf w-idx)
                   (push (list :id (ct-id tk) :label (ct-label tk) :kind :hybrid-fiber :worker w :cluster cid)
                         out))))))))))

  (defun concplan-solve (host tasks syncs &key deterministic-p)
    "Solve execution model, cluster placement, lock strategy, and per-syncpoint wait mechanism for TASKS and SYNCS
     on declarative HOST. Partitions decisions into :static vs :dynamic when bounds cross a regime boundary."
    (let* ((tbl (concplan-make-rt-table host))
           (nt (max 1 (length tasks)))
           (det (if deterministic-p 1 0))
           (min-work (if tasks (floor (reduce #'+ tasks :key #'ct-work-ns) nt) 0))
           (max-work (if tasks (floor (reduce #'+ tasks :key (lambda (x) (or (ct-work-max-ns x) (ct-work-ns x)))) nt) 0))
           (tot-sw (reduce #'+ tasks :key #'ct-switches))
           (max-cont (if tasks (reduce #'max tasks :key #'ct-contend-permille) 0))
           (pk-min (cc-rt-pick-exec tbl nt min-work tot-sw max-cont det))
           (pk-max (cc-rt-pick-exec tbl nt max-work tot-sw max-cont det))
           (mode (conc-exec-keyword (cc-rt-exec-mode pk-min)))
           (workers (cc-rt-exec-workers pk-min))
           (fpw (cc-rt-exec-fpw pk-min))
           (exec-res (cond
                       ((and (= pk-min pk-max)
                             (every (lambda (x) (or (null (ct-work-max-ns x)) (= (ct-work-max-ns x) (ct-work-ns x)))) tasks))
                         :static)
                       ((= pk-min pk-max) :static)
                       (t :dynamic)))
           (exec-cost (ecase mode
                        (:fiber (cc-rt-fiber-cost tbl nt min-work tot-sw))
                        (:thread (cc-rt-thread-cost tbl nt min-work tot-sw max-cont))
                        (:hybrid (cc-rt-hybrid-cost tbl nt workers min-work tot-sw max-cont))))
           (naive-exec (if deterministic-p
                           (cc-rt-fiber-cost tbl nt min-work tot-sw)
                           (let ((tc (cc-rt-thread-cost tbl nt min-work tot-sw max-cont)))
                             (if (= tc #xFFFFFFFFFFFFFFFF)
                                 (cc-rt-fiber-cost tbl nt min-work tot-sw)
                                 tc))))
           (fiber-only (if (eq mode :fiber) 1 0))
           (lock-code (cc-rt-pick-lock tbl max-cont (max 1 workers) fiber-only))
           (lock-kw (conc-lock-keyword lock-code))
           (lock-cost (cc-rt-lock-cost tbl lock-code max-cont (max 1 workers) fiber-only))
           (naive-lock (if (= fiber-only 1) 0
                           (let ((sc (cc-rt-lock-cost tbl +cc-lock-futex-strong+ max-cont (max 1 workers) 0)))
                             (if (= sc #xFFFFFFFFFFFFFFFF) lock-cost sc))))
           (placements (concplan-place-tasks host tasks mode workers))
           (sync-plans nil)
           (sync-cost-sum 0)
           (naive-sync-sum 0)
           (any-dynamic (eq exec-res :dynamic)))
      (dolist (sp syncs)
        (let* ((w0 (cs-wait-ns sp))
               (p99 (or (cs-wait-p99-ns sp) w0))
               (wmax (or (cs-wait-max-ns sp) w0))
               ;; In hybrid or fiber mode, sibling fibers on a worker increase ready-fibers if caller didn't override
               (rf (cs-ready-fibers sp))
               (nw (max 1 (cs-waiters sp)))
               (lw (max 1 (cs-late-weight sp)))
               (fm (if (cs-fd-mux-p sp) 1 0))
               (m0 (cc-rt-pick-sync tbl w0 p99 rf nw lw fm))
               (m1 (cc-rt-pick-sync tbl wmax (max wmax p99) rf nw lw fm))
               (sres (if (and (cs-bounded-p sp) (= m0 m1)) :static :dynamic))
               (scost (cc-rt-sync-cost tbl m0 w0 p99 rf nw lw fm))
               (budget (if (= m0 +cc-sync-spin-then-futex+)
                           (cc-rt-spin-budget tbl w0 p99 lw)
                           0))
               (fcost (cc-rt-sync-cost tbl +cc-sync-futex+ w0 p99 0 nw lw 0))
               (ncost (if (= fcost #xFFFFFFFFFFFFFFFF)
                          (cc-rt-sync-cost tbl +cc-sync-spin+ w0 p99 0 nw lw 0)
                          fcost)))
          (when (eq sres :dynamic) (setq any-dynamic t))
          (setq sync-cost-sum (+ sync-cost-sum scost)
                naive-sync-sum (+ naive-sync-sum ncost))
          (push (list :id (cs-id sp) :label (cs-label sp) :mechanism (conc-sync-keyword m0)
                      :spin-budget-ns budget :cost scost :naive-cost ncost :resolution sres)
                sync-plans)))
      (let* ((total-cost (+ exec-cost lock-cost sync-cost-sum))
             (naive-total (+ naive-exec naive-lock naive-sync-sum))
             (res-kind (cond ((and (eq exec-res :static) (not any-dynamic)) :static)
                             ((and (eq exec-res :dynamic)
                                   (every (lambda (s) (eq (getf s :resolution) :dynamic)) sync-plans))
                              :dynamic)
                             (t :hybrid))))
        (list :host host
              :execution mode
              :workers workers
              :fibers-per-worker fpw
              :exec-resolution exec-res
              :lock lock-kw
              :placements placements
              :syncs (nreverse sync-plans)
              :resolution res-kind
              :cost (list :exec exec-cost :lock lock-cost :sync sync-cost-sum :total total-cost)
              :naive-cost (list :exec naive-exec :lock naive-lock :sync naive-sync-sum :total naive-total)
              :savings-ns (max 0 (- naive-total total-cost))))))

  (defun concplan-verify (host tasks syncs plan &key deterministic-p)
    "Independently verify PLAN for TASKS and SYNCS on HOST. Returns (:ok) or (:fail reason)."
    (let* ((tbl (concplan-make-rt-table host))
           (nt (max 1 (length tasks)))
           (mode (getf plan :execution))
           (workers (getf plan :workers))
           (fpw (getf plan :fibers-per-worker))
           (lock-kw (getf plan :lock))
           (cores (ccrt-total-cores tbl)))
      ;; 1. Determinism invariant
      (when (and deterministic-p (not (and (eq mode :fiber) (eq lock-kw :none))))
        (return-from concplan-verify
          (list :fail (format nil "deterministic mode requires :fiber + :none lock, got ~S / ~S" mode lock-kw))))
      ;; 2. Single-core / no-thread host invariant
      (when (and (or (<= cores 1) (>= (ccrt-handoff-ns tbl) 100000000))
                 (not (eq mode :fiber)))
        (return-from concplan-verify
          (list :fail (format nil "single-core / threadless host cannot choose ~S" mode))))
      ;; 3. Hybrid worker bounds & task coverage
      (when (eq mode :hybrid)
        (when (or (< workers 2) (> workers cores))
          (return-from concplan-verify
            (list :fail (format nil "hybrid workers ~D out of legal range [2..~D]" workers cores))))
        (when (< (* workers fpw) nt)
          (return-from concplan-verify
            (list :fail (format nil "hybrid ~D x ~D < ~D tasks" workers fpw nt)))))
      ;; 4. Syncpoint legality & static-regime soundness
      (dolist (sp syncs)
        (let* ((spl (find (cs-id sp) (getf plan :syncs) :key (lambda (x) (getf x :id))))
               (mech (and spl (getf spl :mechanism))))
          (unless spl
            (return-from concplan-verify (list :fail (format nil "missing syncplan for sync ~S" (cs-id sp)))))
          (when (and (eq mech :fiber-yield) (= (cs-ready-fibers sp) 0))
            (return-from concplan-verify
              (list :fail (format nil "sync ~S chose :fiber-yield with 0 ready fibers" (cs-id sp)))))
          (when (and (eq mech :timed-wait) (= (ccrt-mwait-turn-ns tbl) 0))
            (return-from concplan-verify
              (list :fail (format nil "sync ~S chose :timed-wait without hardware support" (cs-id sp)))))
          (when (and (eq mech :mux-wait) (not (cs-fd-mux-p sp)) (< (max 1 (cs-waiters sp)) 2))
            (return-from concplan-verify
              (list :fail (format nil "sync ~S chose :mux-wait on 1 non-fd waiter" (cs-id sp)))))
          (when (and (eq mech :ntsync) (= (ccrt-ntsync-wait-ns tbl) 0))
            (return-from concplan-verify
              (list :fail (format nil "sync ~S chose :ntsync without host support" (cs-id sp)))))
          (when (and (eq mech :ntsync) (cs-fd-mux-p sp))
            (return-from concplan-verify
              (list :fail (format nil "sync ~S chose :ntsync on fd-mux syncpoint" (cs-id sp)))))
          ;; Verify static resolution claim holds across [wait-ns, wait-max-ns]
          (when (eq (getf spl :resolution) :static)
            (unless (cs-bounded-p sp)
              (return-from concplan-verify
                (list :fail (format nil "unbounded sync ~S illegally marked :static" (cs-id sp)))))
            (let* ((w0 (cs-wait-ns sp))
                   (p99 (or (cs-wait-p99-ns sp) w0))
                   (wmax (or (cs-wait-max-ns sp) w0))
                   (rf (cs-ready-fibers sp))
                   (nw (max 1 (cs-waiters sp)))
                   (lw (max 1 (cs-late-weight sp)))
                   (fm (if (cs-fd-mux-p sp) 1 0))
                   (m0 (conc-sync-keyword (cc-rt-pick-sync tbl w0 p99 rf nw lw fm)))
                   (m1 (conc-sync-keyword (cc-rt-pick-sync tbl wmax (max wmax p99) rf nw lw fm))))
              (unless (and (eq m0 mech) (eq m1 mech))
                (return-from concplan-verify
                  (list :fail (format nil "sync ~S marked :static (~S) but bounds pick ~S / ~S"
                                      (cs-id sp) mech m0 m1))))))))
      ;; 5. Total cost must not exceed naive fixed baseline
      (let ((tot (getf (getf plan :cost) :total))
            (naive (getf (getf plan :naive-cost) :total)))
        (when (> tot naive)
          (return-from concplan-verify
            (list :fail (format nil "plan cost ~D exceeds naive baseline ~D" tot naive)))))
      '(:ok))))

;;; ---- Public declaration & C99 table-baking macros -----------------------------------------------------------

(defmacro define-conc-host (host &rest props)
  "Declare concurrency & sync cost profile HOST (clusters, handoff, kernel-wait, mux-wait, fiber-switch, spin/timed-wait)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-conc-host ',host ',props)))

(defmacro define-concplan-rt-table (fn-name host)
  "Generate a static-subset C99-lowerable initializer (FN-NAME TBL) populating CONC-RT-TABLE from HOST."
  (let* ((h (concplan-host host))
         (cls (getf h :clusters))
         (nc (min +cc-max-clusters+ (length cls)))
         (forms nil))
    (push `(setf (ccrt-nclusters tbl) ,nc
                 (ccrt-total-cores tbl) ,(getf h :total-cores)
                 (ccrt-affinity tbl) ,(if (getf h :affinity) 1 0)
                 (ccrt-handoff-ns tbl) ,(getf h :handoff-ns)
                 (ccrt-handoff-p99-ns tbl) ,(getf h :handoff-p99-ns)
                 (ccrt-kernel-wait-ns tbl) ,(getf h :kernel-wait-ns)
                 (ccrt-mux-late-ns tbl) ,(getf h :mux-late-ns)
                 (ccrt-mux-p99-ns tbl) ,(getf h :mux-p99-ns)
                 (ccrt-ntsync-nosleep-ns tbl) ,(getf h :ntsync-nosleep-ns)
                 (ccrt-ntsync-wait-ns tbl) ,(getf h :ntsync-wait-ns)
                 (ccrt-ntsync-p99-ns tbl) ,(getf h :ntsync-p99-ns)
                 (ccrt-fiber-switch-ns tbl) ,(getf h :fiber-switch-ns)
                 (ccrt-spin-turn-ns tbl) ,(getf h :spin-turn-ns)
                 (ccrt-mwait-turn-ns tbl) ,(getf h :mwait-turn-ns)
                 (ccrt-mwait-busy-permille tbl) ,(getf h :mwait-busy-permille)
                 (ccrt-weak-cas-ns tbl) ,(getf h :weak-cas-ns)
                 (ccrt-futex-wake-ns tbl) ,(getf h :futex-wake-ns)
                 (ccrt-oversub-penalty-ns tbl) ,(getf h :oversub-penalty-ns))
          forms)
    (loop for c in cls for i from 0 below nc do
      (push `(setf (aref (ccrt-cl-id tbl) ,i) ,(car c)
                   (aref (ccrt-cl-cores tbl) ,i) ,(or (getf (cdr c) :cores) 1)
                   (aref (ccrt-cl-speed tbl) ,i) ,(conc-cluster-speed (cdr c)))
            forms))
    `(defun ,fn-name (tbl)
       (declare (type conc-rt-table tbl))
       ,@(nreverse forms)
       tbl)))
