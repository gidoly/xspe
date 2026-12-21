;;;; conc.lisp - live solver-driven concurrency, syncpoint & lock diversification for SCHED.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wires CORE:CONCPLAN (src/core/concplan.lisp) directly into the shared thread machinery:
;;;;   * Build-time initialization of *SCHED-CONC-TABLE* from resolved host cost tables
;;;;     (core:wait-prices, optional core:*cpu-clusters*, optional core:*concplan-hosts* 'kit)
;;;;     plus lazy host-mode calibration from HOST-WAIT-LATE.
;;;;   * Per-wait-kind EWMA wait/tail observation (SCHED-CONC-OBSERVE-WAIT) driving adaptive
;;;;     syncpoint spin-vs-futex selection and bounded spin budgets (SCHED-CONC-SYNC-SPIN-BUDGET).
;;;;   * Adaptive weak-CAS vs strong-futex lock-path selection (SCHED-CONC-TRY-WEAK-P,
;;;;     SCHED-CONC-OBSERVE-LOCK-TURN) with periodic re-probing to recover when contention drops.
;;;;   * Execution-mode resolution (SCHED-CONC-SELECT-EXEC: cooperative fiber, 1:1 thread, or
;;;;     M:N hybrid) preserving deterministic-mode invariants, plus heterogeneous cluster
;;;;     affinity pinning (SCHED-CONC-PIN-THREAD).
;;;;   * The running CPU's core tiers (SCHED-CONC-TOPOLOGY, from LIB:HOST-CPUTOPO-PROBE) in place of the
;;;;     build's clusters, which a cross build does not know (docs/hostisa.md, "The running CPU's tiers").

(in-package :sched)

(defconstant +sched-conc-kinds-max+ 16)
(defconstant +sched-conc-lock-slot+ 63)
(defconstant +sched-conc-reprobe-turns+ 64)
(defconstant +sched-conc-max-spin-ns+ 4000)

(declaim (type conc-rt-table *sched-conc-table*)
         (type conc-rt-state *sched-conc-state*)
         (type (unsigned-byte 8) *sched-conc-calibrated*)
         (type (unsigned-byte 32) *sched-conc-exec-packed* *sched-conc-lock-mode* *sched-conc-weak-probe*)
         (type (unsigned-byte 64) *sched-conc-spin-hits* *sched-conc-futex-sleeps*
               *sched-conc-weak-hits* *sched-conc-weak-upgrades* *sched-conc-weak-bypasses* *sched-conc-pinned*)
         (type (simple-array (unsigned-byte 32) (16)) *sched-conc-kind-lw*)
         (type (simple-array (unsigned-byte 8) (16)) *sched-conc-kind-mux*)
         (type (simple-array (unsigned-byte 32) (64)) *sched-conc-slot-lock-mode* *sched-conc-slot-weak-probe*)
         (type (simple-array (unsigned-byte 64) (8)) *sched-conc-cl-mask-lo* *sched-conc-cl-mask-hi*))

(defparameter *sched-conc-table* (make-conc-rt-table))
(defparameter *sched-conc-state* (make-conc-rt-state))
(defparameter *sched-conc-calibrated* 0)
(defparameter *sched-conc-exec-packed* 0)
(defparameter *sched-conc-lock-mode* +cc-lock-none+)
(defparameter *sched-conc-weak-probe* 0)
(defparameter *sched-conc-spin-hits* 0)
(defparameter *sched-conc-futex-sleeps* 0)
(defparameter *sched-conc-weak-hits* 0)
(defparameter *sched-conc-weak-upgrades* 0)
(defparameter *sched-conc-weak-bypasses* 0)
(defparameter *sched-conc-pinned* 0)
(defparameter *sched-conc-kind-lw* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *sched-conc-kind-mux* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *sched-conc-slot-lock-mode* (make-array 64 :element-type '(unsigned-byte 32) :initial-element +cc-lock-none+))
(defparameter *sched-conc-slot-weak-probe* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sched-conc-cl-mask-lo* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sched-conc-cl-mask-hi* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))

;;; ---- Build-time table population (macroexpanded at compile/lower time; zero runtime allocation) ---------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sched-conc-cpu-masks (cpus)
    "Convert a list of logical CPU numbers into (lo hi) 64-bit affinity masks."
    (let ((lo 0) (hi 0))
      (dolist (c cpus (values lo hi))
        (cond ((and (integerp c) (<= 0 c 63)) (setq lo (logior lo (ash 1 c))))
              ((and (integerp c) (<= 64 c 127)) (setq hi (logior hi (ash 1 (- c 64)))))))))

  (defun sched-conc-build-clusters ()
    "Read sorted cluster specs from core:*cpu-clusters* when loaded, else default 1-cluster table."
    (let* ((sym (find-symbol "*CPU-CLUSTERS*" :core))
           (raw (and sym (boundp sym) (symbol-value sym)))
           (aff-sym (find-symbol "*CPU-AFFINITY*" :core))
           (aff (if (and aff-sym (boundp aff-sym)) (if (symbol-value aff-sym) 1 0) 0)))
      (if raw
          (let* ((sorted (sort (copy-list raw) #'>
                               :key (lambda (c)
                                      (* (or (getf (cdr c) :capacity) 1024)
                                         (or (getf (cdr c) :clock-mhz) 1)))))
                 (out nil))
            (dolist (c sorted)
              (when (< (length out) +cc-max-clusters+)
                (let* ((p (cdr c))
                       (cores (max 1 (or (getf p :cores) 1)))
                       (speed (max 1 (floor (* (or (getf p :capacity) 1024)
                                               (or (getf p :clock-mhz) 1000))
                                            1024)))
                       (cpus (getf p :cpus)))
                  (multiple-value-bind (lo hi) (sched-conc-cpu-masks cpus)
                    (push (list (car c) cores speed lo hi) out)))))
            (values (nreverse out) aff))
          (values (list (list 0 4 4000 0 0)) 0)))))

(defmacro sched-conc-populate-build (tbl mask-lo mask-hi)
  "Emit static C99-lowerable initialization of TBL and affinity masks from build-time cost facts."
  (let* ((kit-pair (and (boundp '*concplan-hosts*)
                        (find "KIT" *concplan-hosts*
                              :key (lambda (x) (string-upcase (symbol-name (car x))))
                              :test #'string=)))
         (kit (and kit-pair (cdr kit-pair)))
         (wp (core::wait-prices))
         (spin-ns (first wp))
         (mwait-ns (second wp))
         (mwait-busy (third wp)))
    (multiple-value-bind (clusters aff) (sched-conc-build-clusters)
      (let ((total 0) (forms nil))
        (if kit
            (let ((rt (concplan-make-rt-table kit)))
              (setq forms
                    (list `(setf (ccrt-nclusters ,tbl) ,(ccrt-nclusters rt)
                                 (ccrt-total-cores ,tbl) ,(ccrt-total-cores rt)
                                 (ccrt-affinity ,tbl) ,(ccrt-affinity rt)
                                 (ccrt-handoff-ns ,tbl) ,(ccrt-handoff-ns rt)
                                 (ccrt-handoff-p99-ns ,tbl) ,(ccrt-handoff-p99-ns rt)
                                 (ccrt-kernel-wait-ns ,tbl) ,(ccrt-kernel-wait-ns rt)
                                 (ccrt-mux-late-ns ,tbl) ,(ccrt-mux-late-ns rt)
                                 (ccrt-mux-p99-ns ,tbl) ,(ccrt-mux-p99-ns rt)
                                 (ccrt-fiber-switch-ns ,tbl) ,(ccrt-fiber-switch-ns rt)
                                 (ccrt-spin-turn-ns ,tbl) ,(if (> spin-ns 0) spin-ns (ccrt-spin-turn-ns rt))
                                 (ccrt-mwait-turn-ns ,tbl) ,(if (> mwait-ns 0) mwait-ns (ccrt-mwait-turn-ns rt))
                                 (ccrt-mwait-busy-permille ,tbl) ,(if (> mwait-ns 0) mwait-busy (ccrt-mwait-busy-permille rt))
                                 (ccrt-weak-cas-ns ,tbl) ,(ccrt-weak-cas-ns rt)
                                 (ccrt-futex-wake-ns ,tbl) ,(ccrt-futex-wake-ns rt)
                                 (ccrt-oversub-penalty-ns ,tbl) ,(ccrt-oversub-penalty-ns rt))))
              (dotimes (i (ccrt-nclusters rt))
                (push `(setf (aref (ccrt-cl-id ,tbl) ,i) ,(aref (ccrt-cl-id rt) i)
                             (aref (ccrt-cl-cores ,tbl) ,i) ,(aref (ccrt-cl-cores rt) i)
                             (aref (ccrt-cl-speed ,tbl) ,i) ,(aref (ccrt-cl-speed rt) i))
                      forms)))
            (progn
              (dolist (c clusters) (setq total (+ total (second c))))
              (setq forms
                    (list `(setf (ccrt-nclusters ,tbl) ,(length clusters)
                                 (ccrt-total-cores ,tbl) ,(max 1 total)
                                 (ccrt-affinity ,tbl) ,aff
                                 (ccrt-handoff-ns ,tbl) 4000
                                 (ccrt-handoff-p99-ns ,tbl) 12000
                                 (ccrt-kernel-wait-ns ,tbl) 2000
                                 (ccrt-mux-late-ns ,tbl) 4000
                                 (ccrt-mux-p99-ns ,tbl) 12000
                                 (ccrt-fiber-switch-ns ,tbl) 20
                                 (ccrt-spin-turn-ns ,tbl) ,spin-ns
                                 (ccrt-mwait-turn-ns ,tbl) ,mwait-ns
                                 (ccrt-mwait-busy-permille ,tbl) ,mwait-busy
                                 (ccrt-weak-cas-ns ,tbl) 15
                                 (ccrt-futex-wake-ns ,tbl) 2000
                                 (ccrt-oversub-penalty-ns ,tbl) 4000)))
              (loop for c in clusters for i from 0 do
                (push `(setf (aref (ccrt-cl-id ,tbl) ,i) ,(first c)
                             (aref (ccrt-cl-cores ,tbl) ,i) ,(second c)
                             (aref (ccrt-cl-speed ,tbl) ,i) ,(third c)
                             (aref ,mask-lo ,i) ,(fourth c)
                             (aref ,mask-hi ,i) ,(fifth c))
                      forms))))
        `(progn ,@(nreverse forms) nil)))))

;;; ---- Runtime configuration, calibration & hints ---------------------------------------------------------

(defun sched-conc-reset ()
  "Reset concurrency table, adaptive EWMA state, syncpoint hints, and telemetry counters."
  (dotimes (i +cc-max-clusters+)
    (setf (aref (ccrt-cl-id *sched-conc-table*) i) 0
          (aref (ccrt-cl-cores *sched-conc-table*) i) 0
          (aref (ccrt-cl-speed *sched-conc-table*) i) 0
          (aref *sched-conc-cl-mask-lo* i) 0
          (aref *sched-conc-cl-mask-hi* i) 0))
  (sched-conc-populate-build *sched-conc-table* *sched-conc-cl-mask-lo* *sched-conc-cl-mask-hi*)
  (cc-rt-state-reset *sched-conc-state*)
  (dotimes (i +sched-conc-kinds-max+)
    (setf (aref *sched-conc-kind-lw* i) 1
          (aref *sched-conc-kind-mux* i) 0))
  (let ((init-lock (cond ((not (sched-host-mode-p)) +cc-lock-none+)
                         ((build-has :weak-locks) +cc-lock-weak-cas+)
                         (t +cc-lock-futex-strong+))))
    (declare (type (unsigned-byte 32) init-lock))
    (dotimes (i +cc-max-slots+)
      (setf (aref *sched-conc-slot-lock-mode* i) init-lock
            (aref *sched-conc-slot-weak-probe* i) 0))
    (setq *sched-conc-calibrated* 0
          *sched-conc-exec-packed* (cc-rt-pack-exec (if (sched-host-mode-p) +cc-exec-thread+ +cc-exec-fiber+) 1 1)
          *sched-conc-lock-mode* init-lock
          *sched-conc-weak-probe* 0
          *sched-conc-spin-hits* 0
          *sched-conc-futex-sleeps* 0
          *sched-conc-weak-hits* 0
          *sched-conc-weak-upgrades* 0
          *sched-conc-weak-bypasses* 0
          *sched-conc-pinned* 0))
  nil)

(defun sched-conc-set-cluster (idx cl-id cores speed mask-lo mask-hi)
  "Configure cluster slot IDX in *SCHED-CONC-TABLE* with affinity mask (MASK-LO, MASK-HI)."
  (declare (type (unsigned-byte 32) idx cl-id cores speed)
           (type (unsigned-byte 64) mask-lo mask-hi))
  (when (< idx +cc-max-clusters+)
    (setf (aref (ccrt-cl-id *sched-conc-table*) idx) cl-id
          (aref (ccrt-cl-cores *sched-conc-table*) idx) cores
          (aref (ccrt-cl-speed *sched-conc-table*) idx) speed
          (aref *sched-conc-cl-mask-lo* idx) mask-lo
          (aref *sched-conc-cl-mask-hi* idx) mask-hi)
    (when (>= (+ idx 1) (ccrt-nclusters *sched-conc-table*))
      (setf (ccrt-nclusters *sched-conc-table*) (+ idx 1)))
    (let ((tot 0))
      (declare (type (unsigned-byte 32) tot))
      (dotimes (i (ccrt-nclusters *sched-conc-table*))
        (setq tot (+ tot (aref (ccrt-cl-cores *sched-conc-table*) i))))
      (setf (ccrt-total-cores *sched-conc-table*) (max 1 tot))))
  nil)

(defun sched-conc-tier-add (capacity clock-mhz cores mask-lo mask-hi)
  "Add a cluster of the running CPU to *SCHED-CONC-TABLE*, fastest tier first. A tier is the cores of one
   CAPACITY (a core's relative speed as the kernel gives it, 1024 the fastest), and its id in the table is that
   capacity: a cluster of a capacity the table has joins its tier, and so does one past the table's room, the
   slowest, so that every CPU stays in a tier."
  (declare (type (unsigned-byte 32) capacity clock-mhz cores)
           (type (unsigned-byte 64) mask-lo mask-hi))
  (let* ((tbl *sched-conc-table*)
         (nc (ccrt-nclusters tbl))
         (speed (max 1 (ash (* capacity (max 1 clock-mhz)) -10)))
         (at nc))
    (declare (type conc-rt-table tbl) (type (unsigned-byte 32) nc speed at))
    (dotimes (i nc)
      (when (or (= (aref (ccrt-cl-id tbl) i) capacity)
                (and (>= nc +cc-max-clusters+) (= (+ i 1) nc)))
        (sched-conc-set-cluster i (aref (ccrt-cl-id tbl) i) (+ (aref (ccrt-cl-cores tbl) i) cores)
                                (max speed (aref (ccrt-cl-speed tbl) i))
                                (logior (aref *sched-conc-cl-mask-lo* i) mask-lo)
                                (logior (aref *sched-conc-cl-mask-hi* i) mask-hi))
        (return-from sched-conc-tier-add nil)))
    (loop
      (when (or (= at 0) (>= (aref (ccrt-cl-speed tbl) (- at 1)) speed)) (return))
      (let ((from (- at 1)))
        (declare (type (unsigned-byte 32) from))
        (sched-conc-set-cluster at (aref (ccrt-cl-id tbl) from) (aref (ccrt-cl-cores tbl) from)
                                (aref (ccrt-cl-speed tbl) from)
                                (aref *sched-conc-cl-mask-lo* from) (aref *sched-conc-cl-mask-hi* from))
        (setq at from)))
    (sched-conc-set-cluster at capacity cores speed mask-lo mask-hi))
  nil)

(defun sched-conc-topology ()
  "The core tiers of the CPU this run is on (LIB:HOST-CPUTOPO-PROBE), in place of the build's clusters, where its
   cores differ in capacity (big.LITTLE). Cores of one capacity, or a host that does not tell, keep the build's."
  (let ((n (lib:host-cputopo-probe)) (tiers 0))
    (declare (type (unsigned-byte 32) n tiers))
    (dotimes (i n)
      (when (/= (lib:host-cputopo-field i 6) (lib:host-cputopo-field 0 6)) (setq tiers 1)))
    (when (= tiers 1)
      (setf (ccrt-nclusters *sched-conc-table*) 0
            (ccrt-affinity *sched-conc-table*) 1)
      (dotimes (i n)
        (sched-conc-tier-add (wrap 32 (lib:host-cputopo-field i 6)) (wrap 32 (lib:host-cputopo-field i 4))
                             (wrap 32 (lib:host-cputopo-field i 2))
                             (lib:host-cputopo-field i 0) (lib:host-cputopo-field i 1)))))
  nil)

(defun sched-conc-calibrate ()
  "Host mode: once, lazily: the running CPU's core tiers (SCHED-CONC-TOPOLOGY), and the measured OS sleep
   lateness (HOST-WAIT-LATE) folded into *SCHED-CONC-TABLE*."
  (when (and (sched-host-mode-p) (= *sched-conc-calibrated* 0))
    (setq *sched-conc-calibrated* 1)
    (sched-conc-topology)
    (let ((late (host-wait-late)))
      (declare (type (unsigned-byte 64) late))
      (when (and (> late 0) (< late 50000000))
        (when (> late (ccrt-kernel-wait-ns *sched-conc-table*))
          (setf (ccrt-kernel-wait-ns *sched-conc-table*) late))
        (when (> late (ccrt-handoff-ns *sched-conc-table*))
          (setf (ccrt-handoff-ns *sched-conc-table*) late))
        (let ((p99 (cc-rt-sat-mul 2 late)))
          (declare (type (unsigned-byte 64) p99))
          (when (> p99 (ccrt-handoff-p99-ns *sched-conc-table*))
            (setf (ccrt-handoff-p99-ns *sched-conc-table*) p99))))))
  nil)

(defun sched-conc-set-kind-hint (kind late-weight fd-mux-p)
  "Register guest OS syncpoint hints for wait KIND (1..15): latency weight and multi-object mux flag."
  (declare (type (unsigned-byte 32) kind late-weight) (type (unsigned-byte 8) fd-mux-p))
  (when (and (> kind 0) (< kind +sched-conc-kinds-max+))
    (setf (aref *sched-conc-kind-lw* kind) (max 1 late-weight)
          (aref *sched-conc-kind-mux* kind) (if (/= fd-mux-p 0) 1 0)))
  nil)

;;; ---- Execution-mode selection & heterogeneous cluster affinity ------------------------------------------

(defun sched-conc-select-exec (ntasks work-ns switches deterministic-p)
  "Resolve execution mode (+CC-EXEC-FIBER+/THREAD/HYBRID) for NTASKS guest threads/units.
   Deterministic runs always select cooperative fiber execution."
  (declare (type (unsigned-byte 32) ntasks switches deterministic-p)
           (type (unsigned-byte 64) work-ns))
  (let ((det (if (or (/= deterministic-p 0) (not (sched-host-mode-p))) 1 0))
        (contend 0))
    (declare (type (unsigned-byte 32) det contend))
    (let ((i +sched-conc-kinds-max+))
      (declare (type (unsigned-byte 32) i))
      (loop
        (when (>= i +cc-max-slots+) (return))
        (setq contend (max contend (aref (ccrs-ewma-contend *sched-conc-state*) i))
              i (+ i 1))))
    (let ((packed (cc-rt-pick-exec *sched-conc-table* (max 1 ntasks) work-ns switches contend det)))
      (declare (type (unsigned-byte 32) packed))
      (setq *sched-conc-exec-packed* packed)
      packed)))

(defun sched-conc-host-threads ()
  "the host threads of the run: one for each guest thread and unit that has one, and the run loop's"
  (let ((n 1))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i thread-max) (when (= (aref *thr-host* i) 1) (setq n (+ n 1))))
    (dotimes (u unit-max) (when (= (aref *unit-host* u) 1) (setq n (+ n 1))))
    n))

(defun sched-conc-role-first (role)
  "the index in *SCHED-CONC-TABLE* of the cluster the solver picks for ROLE (+CC-ROLE-*+)"
  (declare (type (unsigned-byte 32) role))
  (let ((cl-id (cc-rt-pick-cluster *sched-conc-table* role)))
    (declare (type (unsigned-byte 32) cl-id))
    (dotimes (i (ccrt-nclusters *sched-conc-table*) 0)
      (when (= (aref (ccrt-cl-id *sched-conc-table*) i) cl-id) (return i)))))

(defun sched-conc-role-end (first need)
  "the index past the last cluster a thread may run on, from FIRST to the slower ones, until they have a core for
   each of NEED host threads: FIRST itself (no cluster: the system places the thread) when they never do, or
   when they are every cluster"
  (declare (type (unsigned-byte 32) first need))
  (let ((nc (ccrt-nclusters *sched-conc-table*)) (cores 0) (end first))
    (declare (type (unsigned-byte 32) nc cores end))
    (loop
      (when (or (>= end nc) (>= cores need)) (return))
      (setq cores (+ cores (aref (ccrt-cl-cores *sched-conc-table*) end))
            end (+ end 1)))
    (if (or (< cores need) (and (= first 0) (= end nc))) first end)))

(defun sched-conc-pin-thread (role)
  "Host mode: keep the calling host thread on the clusters for ROLE (+CC-ROLE-*+), the solver's and the next
   slower ones until the run's host threads have a core each (SCHED-CONC-ROLE-END): N busy threads never share
   fewer than N cores while the CPU has others free. Nothing where the host has no affinity or one cluster."
  (declare (type (unsigned-byte 32) role))
  (when (and (sched-host-mode-p)
             (/= (ccrt-affinity *sched-conc-table*) 0)
             (> (ccrt-nclusters *sched-conc-table*) 1))
    (let* ((first (sched-conc-role-first role))
           (end (sched-conc-role-end first (sched-conc-host-threads)))
           (i first) (lo 0) (hi 0))
      (declare (type (unsigned-byte 32) first end i) (type (unsigned-byte 64) lo hi))
      (loop
        (when (>= i end) (return))
        (setq lo (logior lo (aref *sched-conc-cl-mask-lo* i))
              hi (logior hi (aref *sched-conc-cl-mask-hi* i))
              i (+ i 1)))
      (when (and (or (/= lo 0) (/= hi 0))
                 (= (host-sched-affinity lo hi) 0))
        (setq *sched-conc-pinned* (+ *sched-conc-pinned* 1)))))
  nil)

;;; ---- Live syncpoint observation & spin-vs-futex policy --------------------------------------------------

(defun sched-conc-observe-wait (kind elapsed-ns waiters)
  "Feed an observed wait duration ELAPSED-NS for wait KIND into CORE:CONCPLAN EWMA -> +CC-SYNC-*+."
  (declare (type (unsigned-byte 8) kind)
           (type (unsigned-byte 64) elapsed-ns)
           (type (unsigned-byte 32) waiters))
  (if (and (> kind 0) (< kind +sched-conc-kinds-max+))
      (cc-rt-observe-sync *sched-conc-table* *sched-conc-state* kind elapsed-ns 0 (max 1 waiters)
                          (aref *sched-conc-kind-lw* kind) (aref *sched-conc-kind-mux* kind))
      +cc-sync-futex+))

(defun sched-conc-pick-sync-way (kind wait-ns wait-p99-ns ready-fibers waiters)
  "Query CORE:CONCPLAN for the optimal sync primitive (+CC-SYNC-*+) for wait KIND."
  (declare (type (unsigned-byte 8) kind)
           (type (unsigned-byte 64) wait-ns wait-p99-ns)
           (type (unsigned-byte 32) ready-fibers waiters))
  (let ((lw (if (and (> kind 0) (< kind +sched-conc-kinds-max+)) (aref *sched-conc-kind-lw* kind) 1))
        (mux (if (and (> kind 0) (< kind +sched-conc-kinds-max+)) (aref *sched-conc-kind-mux* kind) 0)))
    (declare (type (unsigned-byte 32) lw mux))
    (cc-rt-pick-sync *sched-conc-table* wait-ns wait-p99-ns ready-fibers (max 1 waiters) lw mux)))

(defun sched-conc-sync-spin-budget (kind)
  "Optimal bounded spin budget (ns) before sleeping on an untimed syncpoint wait of KIND; 0 to sleep at once."
  (declare (type (unsigned-byte 8) kind))
  (when (or (= kind 0) (>= kind +sched-conc-kinds-max+) (= (ccrt-spin-turn-ns *sched-conc-table*) 0))
    (return-from sched-conc-sync-spin-budget 0))
  (let ((samples (aref (ccrs-samples *sched-conc-state*) kind))
        (mech (aref (ccrs-last-sync *sched-conc-state*) kind)))
    (declare (type (unsigned-byte 32) samples mech))
    (when (or (= samples 0)
              (and (/= mech +cc-sync-spin+)
                   (/= mech +cc-sync-timed-wait+)
                   (/= mech +cc-sync-spin-then-futex+)))
      (return-from sched-conc-sync-spin-budget 0))
    (let ((b (cc-rt-spin-budget *sched-conc-table*
                                (aref (ccrs-ewma-wait-ns *sched-conc-state*) kind)
                                (aref (ccrs-ewma-p99-ns *sched-conc-state*) kind)
                                (aref *sched-conc-kind-lw* kind))))
      (declare (type (unsigned-byte 64) b))
      (min b +sched-conc-max-spin-ns+))))

;;; ---- Adaptive weak-CAS vs strong-futex lock-strategy control (machine lock held) ------------------------

(defun sched-conc-lock-slot (slot)
  "Map guest thread SLOT into the lock-observation slice (16..63) of *SCHED-CONC-STATE*,
   keeping lock EWMA/sample slots disjoint from syncpoint wait kinds (0..15)."
  (declare (type (unsigned-byte 32) slot))
  (+ +sched-conc-kinds-max+ (mod slot (- +cc-max-slots+ +sched-conc-kinds-max+))))

(defun sched-conc-lock-mode (slot)
  "Current CONCPLAN lock mode (+CC-LOCK-*+) for guest thread SLOT."
  (declare (type (unsigned-byte 32) slot))
  (aref *sched-conc-slot-lock-mode* (sched-conc-lock-slot slot)))

(defun sched-conc-try-weak-p (slot)
  "Called under the machine lock before an unlocked turn for SLOT: -> 1 to try weak-CAS, 0 to take the lock directly."
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  (if (not (build-has :weak-locks))
      0
      (let ((s (sched-conc-lock-slot slot)))
        (declare (type (unsigned-byte 32) s))
        (if (= (aref *sched-conc-slot-lock-mode* s) +cc-lock-weak-cas+)
            1
            (let ((p (+ (aref *sched-conc-slot-weak-probe* s) 1)))
              (declare (type (unsigned-byte 32) p))
              ;; Periodic re-probe under strong-futex mode so contention drops recover back to weak-CAS
              (if (>= p +sched-conc-reprobe-turns+)
                  (progn (setf (aref *sched-conc-slot-weak-probe* s) 0) 1)
                  (progn (setf (aref *sched-conc-slot-weak-probe* s) p)
                         (setq *sched-conc-weak-bypasses* (+ *sched-conc-weak-bypasses* 1))
                         0)))))))

(defun sched-conc-observe-lock-turn (slot weak-ok upgraded-p waiters)
  "Called under the machine lock after an unlocked turn for SLOT: feed weak-CAS hits vs strong upgrades into CONCPLAN."
  (declare (type (unsigned-byte 32) slot weak-ok upgraded-p waiters))
  (let* ((s (sched-conc-lock-slot slot))
         (mode (aref *sched-conc-slot-lock-mode* s)))
    (declare (type (unsigned-byte 32) s mode))
    (when (> weak-ok 0)
      (setq *sched-conc-weak-hits* (+ *sched-conc-weak-hits* weak-ok)))
    (when (/= upgraded-p 0)
      (setq *sched-conc-weak-upgrades* (+ *sched-conc-weak-upgrades* 1)))
    (when (and (sched-host-mode-p) (or (> weak-ok 0) (/= upgraded-p 0)))
      (let ((nw (max 1 waiters)))
        (declare (type (unsigned-byte 32) nw))
        (when (> weak-ok 0)
          (setq mode (cc-rt-observe-lock *sched-conc-table* *sched-conc-state* s 0 nw 0)))
        (when (/= upgraded-p 0)
          (setq mode (cc-rt-observe-lock *sched-conc-table* *sched-conc-state* s 1 nw 0)))
        (setf (aref *sched-conc-slot-lock-mode* s) mode)
        (setq *sched-conc-lock-mode* mode)))
    mode))
