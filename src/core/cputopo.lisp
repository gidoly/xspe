;;;; cputopo.lisp - the CPU's clusters of like cores, and the placement of the run's threads on them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A CPU is not one pool of equal cores: big.LITTLE and DynamIQ clusters (Cortex-X, A7xx, A5xx), Intel's P and E
;;;; cores, AMD's CCDs (on a 9950X3D one CCD has 96 MiB of L3, the other 32 MiB). A cluster is a set of like cores
;;;; that share their last-level cache: one kind of core, one top clock, one L3. cmake/cputopo.cmake reads them on a
;;;; native build (sysfs) and writes <build>/gen/cputopo.lisp, one DEFCPUCLUSTER a cluster; docs/multigpu.md,
;;;; "The processor's clusters".
;;;;
;;;; Each cluster is a slot of the build's work (an sw slot, src/core/gpuslot.lisp), priced at its own clock and
;;;; cores, by its own cost model when its kind has one. TOPO-PLACE is the solver's placement of the run's threads:
;;;; each thread gets an affinity (a cluster and one physical core of it) or, when the cores run out, becomes a
;;;; fiber on a thread of its cluster. It runs at build time: the plan is a table of the kit.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cpu-clusters* nil
    "the build's clusters, in order: ((index :kind K :cpus (logical CPUs) :cores N :smt N :clock-mhz N :l3-kib N
     :capacity N :cost MODEL) ...)")

  (defvar *cpu-affinity* t
    "t when the build's host pins a thread to CPUs (host-sched-affinity: Linux's sched_setaffinity, FreeBSD's
     cpuset_setaffinity, Windows' SetThreadAffinityMask), nil where it has none (an i486 under DOS, macOS):
     <build>/gen/cputopo.lisp sets it, a constant of the build")

  (defun register-cpu-cluster (index props)
    (when (assoc index *cpu-clusters*)
      (error "defcpucluster: cluster ~D given twice" index))
    (dolist (k '(:cpus :cores :smt))
      (unless (getf props k)
        (error "defcpucluster ~D: no ~(~S~)" index k)))
    (setq *cpu-clusters* (sort (cons (cons index props) (copy-list *cpu-clusters*)) #'< :key #'car))
    index)

  (defun cpu-cluster (index)
    (or (cdr (assoc index *cpu-clusters*)) (error "no CPU cluster ~D (the build has ~D)" index (length *cpu-clusters*))))

  (defun cluster-speed (c)
    "a cluster's speed of one core, for the order of the placement: its capacity (the kernel's relative speed of
     a core, 1024 the fastest; Arm's cpu_capacity) times its clock"
    (* (or (getf c :capacity) 1024) (or (getf c :clock-mhz) 1)))

  (defun topo-place (threads &key (affinity *cpu-affinity*))
    "the placement of THREADS, ((name :need N :want W) ...) in the order of their importance: NEED the cores it
     takes (1 for a guest's CPU or the audio, a work slot's cores), WANT :fast (the fastest cores, the largest L3 to
     break a tie: a guest's CPU), :work (the cores left on every cluster: an sw slot's workers, one a physical core,
     its SMT siblings not taken: they share its vector units) or :slow (the slowest cluster: a thread that only
     waits). -> ((name cluster (cpu ...)) or (name :fiber other) ...): a thread with no core left is a fiber on
     OTHER, the last thread placed on the cluster it wanted. With no AFFINITY on the host, a thread that would
     have cores is (name :os n): N threads the system places"
    (let* ((clusters (sort (copy-list *cpu-clusters*)
                           (lambda (a b)
                             (let ((sa (cluster-speed (cdr a))) (sb (cluster-speed (cdr b))))
                               (or (> sa sb)
                                   (and (= sa sb) (> (or (getf (cdr a) :l3-kib) 0) (or (getf (cdr b) :l3-kib) 0))))))))
           ;; each cluster's physical cores, as the first logical CPU of each (the SMT siblings follow it)
           (free (mapcar (lambda (c)
                           (let* ((p (cdr c)) (smt (getf p :smt)) (cpus (getf p :cpus))
                                  (n (getf p :cores)))
                             (cons (car c) (subseq (sort (copy-list cpus) #'<) 0 (min n (floor (length cpus) smt))))))
                         clusters))
           (last-on (make-hash-table))
           (out nil))
      (flet ((take (cl n)
               (let* ((cell (assoc cl free)) (got (subseq (cdr cell) 0 (min n (length (cdr cell))))))
                 (setf (cdr cell) (nthcdr (length got) (cdr cell)))
                 got)))
        (dolist (th threads (if affinity
                                (nreverse out)
                                (mapcar (lambda (p) (if (eq (second p) :fiber) p (list (first p) :os (length (third p)))))
                                        (nreverse out))))
          (destructuring-bind (name &key (need 1) (want :fast)) th
            (case want
              (:work
               ;; the cores left on every cluster, each cluster its own share: (name cluster cpus) a cluster
               (let ((any nil))
                 (dolist (c clusters)
                   (let ((got (take (car c) (length (cdr (assoc (car c) free))))))
                     (when got
                       (setq any t)
                       (push (list name (car c) got) out)
                       (setf (gethash (car c) last-on) name))))
                 (unless any
                   (push (list name :fiber (gethash (car (first clusters)) last-on)) out))))
              (t
               ;; NEED cores from the clusters in their order (fastest first, or slowest for :slow), across
               ;; clusters when the first has fewer; none left: a fiber on the last thread of the first cluster
               (let ((order (if (eq want :slow) (reverse clusters) clusters))
                     (left need))
                 (dolist (c order)
                   (when (> left 0)
                     (let ((got (take (car c) left)))
                       (when got
                         (push (list name (car c) got) out)
                         (setf (gethash (car c) last-on) name)
                         (setq left (- left (length got)))))))
                 (when (= left need)
                   (push (list name :fiber (or (gethash (car (first order)) last-on)
                                               (some (lambda (c) (gethash (car c) last-on)) order)))
                         out))))))))))

  (defun topo-heterogeneous-p (&optional (clusters *cpu-clusters*))
    "true when CLUSTERS has 2+ clusters with distinct per-core speeds or last-level cache sizes"
    (loop with s0 = nil and l0 = 0
          for (nil . props) in clusters
          for s = (cluster-speed props)
          for l = (getf props :l3-kib 0)
          if (null s0) do (setf s0 s l0 l)
          else when (or (/= s s0) (/= l l0)) return t))

  (defun topo-cluster-tiers (&optional (clusters *cpu-clusters*))
    "classify CLUSTERS into ((index . tier) ...) purely from measured capacity * clock-mhz:
     1 distinct speed -> :prime; 2 distinct speeds -> :prime (fastest) and :eff (slowest);
     3+ distinct speeds -> :prime (fastest), :eff (slowest), :perf (middle)."
    (when clusters
      (let* ((speeds (sort (remove-duplicates (mapcar (lambda (c) (cluster-speed (cdr c))) clusters)) #'>))
             (hi (first speeds))
             (lo (car (last speeds)))
             (ntiers (length speeds)))
        (mapcar (lambda (c)
                  (let ((s (cluster-speed (cdr c))))
                    (cons (car c)
                          (cond ((= ntiers 1) :prime)
                                ((= s hi) :prime)
                                ((= s lo) :eff)
                                (t :perf)))))
                clusters))))

  (defun topo-max-clock-hz (&optional (clusters *cpu-clusters*))
    "highest cluster top clock in Hz across CLUSTERS, or 0 when no cluster reports :clock-mhz"
    (* 1000000 (or (loop for (nil . props) in clusters maximize (getf props :clock-mhz 0)) 0)))

  (defun topo-cpus-mask (cpus)
    "pack logical CPU list CPUS into (values mask-lo mask-hi) for host-sched-affinity (bits 0..63, 64..127)"
    (let ((lo 0) (hi 0))
      (dolist (cpu cpus (values lo hi))
        (when (and (integerp cpu) (>= cpu 0))
          (cond ((< cpu 64) (setq lo (logior lo (ash 1 cpu))))
                ((< cpu 128) (setq hi (logior hi (ash 1 (- cpu 64))))))))))

  (defun topo-placement-slot-masks (placement name)
    "from TOPO-PLACE output PLACEMENT, union CPU affinity bits for thread/slot NAME -> (values mask-lo mask-hi ncores)"
    (let ((lo 0) (hi 0) (ncores 0))
      (dolist (entry placement (values lo hi ncores))
        (when (and (consp entry) (eq (first entry) name) (integerp (second entry)) (listp (third entry)))
          (multiple-value-bind (elo ehi) (topo-cpus-mask (third entry))
            (setq lo (logior lo elo)
                  hi (logior hi ehi)
                  ncores (+ ncores (length (third entry))))))))))

(defmacro defcpucluster (index &rest props)
  "CPU cluster INDEX of the build: :kind (core, atom, an Arm part), :cpus (its logical CPUs), :cores (its physical
   cores), :smt (logical CPUs a core), :clock-mhz, :l3-kib, :capacity (0 to 1024), :cost (its cost model, or nil
   for the build's CPU model). <build>/gen/cputopo.lisp has one a cluster"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-cpu-cluster ,index ',props)))

;;; ---- runtime CPU cluster topology table (static subset, zero heap allocation) --------------------------

(defconstant +cpu-rt-max-clusters+ 16)
(declaim (type u32 *cpu-rt-nclusters*)
         (type (simple-array u64 (16)) *cpu-rt-mask-lo* *cpu-rt-mask-hi*)
         (type (simple-array u32 (16)) *cpu-rt-cores* *cpu-rt-smt* *cpu-rt-mhz* *cpu-rt-l3* *cpu-rt-cap* *cpu-rt-kind*))
(defparameter *cpu-rt-nclusters* 0)
(defparameter *cpu-rt-mask-lo* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cpu-rt-mask-hi* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cpu-rt-cores* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cpu-rt-smt* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *cpu-rt-mhz* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cpu-rt-l3* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cpu-rt-cap* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 1024))
(defparameter *cpu-rt-kind* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

(defun cpu-rt-topo-reset ()
  "clear the runtime CPU cluster table"
  (setq *cpu-rt-nclusters* 0)
  nil)

(defun cpu-rt-topo-add (mask-lo mask-hi cores smt clock-mhz l3-kib capacity kind-key)
  "register one runtime-probed CPU cluster -> its index, or +cpu-rt-max-clusters+ if full"
  (declare (type u64 mask-lo mask-hi) (type u32 cores smt clock-mhz l3-kib capacity kind-key))
  (let ((i *cpu-rt-nclusters*))
    (declare (type u32 i))
    (when (< i +cpu-rt-max-clusters+)
      (setf (aref *cpu-rt-mask-lo* i) mask-lo
            (aref *cpu-rt-mask-hi* i) mask-hi
            (aref *cpu-rt-cores* i) cores
            (aref *cpu-rt-smt* i) (if (> smt 0) smt 1)
            (aref *cpu-rt-mhz* i) clock-mhz
            (aref *cpu-rt-l3* i) l3-kib
            (aref *cpu-rt-cap* i) (if (> capacity 0) capacity 1024)
            (aref *cpu-rt-kind* i) kind-key
            *cpu-rt-nclusters* (1+ i)))
    i))

(defun cpu-rt-topo-count ()
  "number of runtime-registered CPU clusters"
  *cpu-rt-nclusters*)

(defun cpu-rt-topo-speed (idx)
  "relative single-core speed score of runtime cluster IDX: capacity * max(clock-mhz, 1)"
  (declare (type u32 idx))
  (if (< idx *cpu-rt-nclusters*)
      (let ((mhz (aref *cpu-rt-mhz* idx))
            (cap (aref *cpu-rt-cap* idx)))
        (declare (type u32 mhz cap))
        (* (the u64 cap) (the u64 (if (> mhz 0) mhz 1))))
      0))

(defun cpu-rt-topo-fastest ()
  "index of the fastest runtime cluster (breaking speed ties by largest L3 cache), or 0 if empty"
  (let ((best 0) (best-spd 0) (best-l3 0))
    (declare (type u32 best best-l3) (type u64 best-spd))
    (dotimes (i *cpu-rt-nclusters*)
      (let ((spd (cpu-rt-topo-speed i))
            (l3 (aref *cpu-rt-l3* i)))
        (declare (type u64 spd) (type u32 l3))
        (when (or (= i 0) (> spd best-spd) (and (= spd best-spd) (> l3 best-l3)))
          (setq best i best-spd spd best-l3 l3))))
    best))

(defun cpu-rt-topo-slowest ()
  "index of the slowest runtime cluster, or 0 if empty"
  (let ((best 0) (best-spd 0))
    (declare (type u32 best) (type u64 best-spd))
    (dotimes (i *cpu-rt-nclusters*)
      (let ((spd (cpu-rt-topo-speed i)))
        (declare (type u64 spd))
        (when (or (= i 0) (< spd best-spd))
          (setq best i best-spd spd))))
    best))

(defun cpu-rt-topo-pick (tier)
  "select a runtime cluster index for TIER:
   0 = latency/prime (fastest cluster),
   1 = throughput/performance (best cluster strictly between fastest and slowest, else fastest),
   2 = background/efficiency (slowest cluster)."
  (declare (type u32 tier))
  (let ((fast (cpu-rt-topo-fastest))
        (slow (cpu-rt-topo-slowest)))
    (declare (type u32 fast slow))
    (case tier
      (0 fast)
      (2 slow)
      (t
        (let ((hi (cpu-rt-topo-speed fast))
              (lo (cpu-rt-topo-speed slow))
              (mid fast) (mid-spd 0) (found 0))
          (declare (type u64 hi lo mid-spd) (type u32 mid found))
          (dotimes (i *cpu-rt-nclusters*)
            (let ((spd (cpu-rt-topo-speed i)))
              (declare (type u64 spd))
              (when (and (< spd hi) (> spd lo) (or (= found 0) (> spd mid-spd)))
                (setq mid i mid-spd spd found 1))))
          mid)))))

(defun cpu-rt-topo-mask-lo (idx)
  (declare (type u32 idx))
  (if (< idx *cpu-rt-nclusters*) (aref *cpu-rt-mask-lo* idx) 0))

(defun cpu-rt-topo-mask-hi (idx)
  (declare (type u32 idx))
  (if (< idx *cpu-rt-nclusters*) (aref *cpu-rt-mask-hi* idx) 0))

(defun cpu-rt-topo-max-hz ()
  "highest runtime cluster clock in Hz, or 0 when no clock is reported"
  (let ((best 0))
    (declare (type u32 best))
    (dotimes (i *cpu-rt-nclusters*)
      (when (> (aref *cpu-rt-mhz* i) best)
        (setq best (aref *cpu-rt-mhz* i))))
    (* (the u64 best) 1000000)))

(defun cpu-rt-topo-heterogeneous-p ()
  "1 when runtime clusters have distinct per-core speeds or L3 sizes, else 0"
  (if (<= *cpu-rt-nclusters* 1)
      0
      (let ((s0 (cpu-rt-topo-speed 0))
            (l0 (aref *cpu-rt-l3* 0))
            (diff 0))
        (declare (type u64 s0) (type u32 l0 diff))
        (dotimes (i *cpu-rt-nclusters*)
          (when (or (/= (cpu-rt-topo-speed i) s0) (/= (aref *cpu-rt-l3* i) l0))
            (setq diff 1)))
        diff)))

;;; ---- per-slot CPU worker affinity masks (static subset, 0 = unpinned) ----------------------------------

(defconstant +topo-slot-max+ 8)
(declaim (type (simple-array u64 (8)) *topo-slot-mask-lo* *topo-slot-mask-hi*)
         (type (simple-array u32 (8)) *topo-slot-cores*))
(defparameter *topo-slot-mask-lo* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *topo-slot-mask-hi* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *topo-slot-cores* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defun topo-slot-affinity-reset ()
  "clear all per-slot CPU worker affinity masks"
  (dotimes (i +topo-slot-max+)
    (setf (aref *topo-slot-mask-lo* i) 0
          (aref *topo-slot-mask-hi* i) 0
          (aref *topo-slot-cores* i) 0))
  nil)

(defun topo-slot-set-affinity (slot mask-lo mask-hi cores)
  "record CPU affinity bitmask (MASK-LO, MASK-HI) and CORES for work slot SLOT (< 8)"
  (declare (type u32 slot cores) (type u64 mask-lo mask-hi))
  (when (< slot +topo-slot-max+)
    (setf (aref *topo-slot-mask-lo* slot) mask-lo
          (aref *topo-slot-mask-hi* slot) mask-hi
          (aref *topo-slot-cores* slot) cores))
  nil)

(defun topo-slot-affinity-lo (slot)
  (declare (type u32 slot))
  (if (< slot +topo-slot-max+) (aref *topo-slot-mask-lo* slot) 0))

(defun topo-slot-affinity-hi (slot)
  (declare (type u32 slot))
  (if (< slot +topo-slot-max+) (aref *topo-slot-mask-hi* slot) 0))

(defun topo-slot-affinity-cores (slot)
  (declare (type u32 slot))
  (if (< slot +topo-slot-max+) (aref *topo-slot-cores* slot) 0))

(defun topo-slot-init-from-rt (slot tier)
  "populate work slot SLOT's affinity mask from runtime-probed cluster TIER (0 prime, 1 perf, 2 eff) -> 1 if set"
  (declare (type u32 slot tier))
  (if (or (>= slot +topo-slot-max+) (= *cpu-rt-nclusters* 0))
      0
      (let* ((cl (cpu-rt-topo-pick tier))
             (lo (cpu-rt-topo-mask-lo cl))
             (hi (cpu-rt-topo-mask-hi cl))
             (cores (if (< cl *cpu-rt-nclusters*) (aref *cpu-rt-cores* cl) 0)))
        (declare (type u32 cl cores) (type u64 lo hi))
        (if (or (/= lo 0) (/= hi 0))
            (progn
              (topo-slot-set-affinity slot lo hi cores)
              1)
            0))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(topo-cpus-mask topo-placement-slot-masks
            topo-slot-affinity-reset topo-slot-set-affinity
            topo-slot-affinity-lo topo-slot-affinity-hi topo-slot-affinity-cores
            topo-slot-init-from-rt)
          :core))
