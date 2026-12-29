;;;; conc.lisp - declarative core:concplan concurrency & syncpoint bridge for GPU presenters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wires CORE:CONCPLAN (src/core/concplan.lisp) into every presenter backend
;;;; (vk, dx12, mtl, amdgpu, i915, adreno, d3dkmt_nv, nvrm, voodoo, pica, sw, rsx)
;;;; without depending on :SCHED, so single-thread / bare-metal / CTIL_ONE_THREAD
;;;; targets pay zero runtime overhead:
;;;;   * Build-time table initialization (*PCONC-TABLE*) from hostisa/core cost facts
;;;;     (core:*concplan-hosts* 'kit, core:wait-prices, core:*cpu-clusters*), refreshed
;;;;     at runtime from LIB:HOST-CPUTOPO-PROBE when :LIB is loaded.
;;;;   * Declarative presenter concurrency tasks (off-thread GPU submit, off-thread
;;;;     cold PSO compilation, parallel software rasterizer workers) resolved via
;;;;     CC-RT-PICK-EXEC and CC-RT-PICK-CLUSTER: automatically collapses to inline
;;;;     +CC-EXEC-FIBER+ (zero worker threads) on --deterministic, 1-core, threadless,
;;;;     or high-handoff hosts.
;;;;   * Present-open mode flags (+PRESENT-MODE-NO-ASYNC-SUBMIT+ = 64,
;;;;     +PRESENT-MODE-NO-ASYNC-PSO+ = 128) propagated through PCONC-MODE-FLAGS so C
;;;;     device layers obey core:concplan without hardcoded thread policy.
;;;;   * Disjoint per-syncpoint EWMA wait observation (PCONC-OBSERVE-WAIT) and bounded
;;;;     spin budgets (PCONC-SPIN-BUDGET) for GPU fence waits, automatically hooked
;;;;     into GPUTRACK:GPUTRACK-OBSERVE-WAIT when :GPUTRACK is loaded.

(defpackage :pconc
  (:use :cl :core)
  (:export
    ;; presenter task IDs & mode bits
    #:+pconc-task-submit+ #:+pconc-task-pso+ #:+pconc-task-sw-raster+
    #:+present-mode-deterministic+ #:+present-mode-no-async-submit+ #:+present-mode-no-async-pso+
    ;; presenter syncpoint slot IDs (disjoint inside *PCONC-STATE*)
    #:+pconc-sync-vk-wait+ #:+pconc-sync-dx12-wait+ #:+pconc-sync-mtl-wait+
    #:+pconc-sync-gputrack-wait+ #:+pconc-sync-submit-drain+ #:+pconc-sync-pso-drain+
    #:+pconc-sync-count+ #:+pconc-max-spin-ns+
    ;; shared fence-wait caller site IDs (0..15)
    #:+pconc-wait-site-generic+ #:+pconc-wait-site-rt-read+ #:+pconc-wait-site-rt-batch+
    #:+pconc-wait-site-teardown+ #:+pconc-wait-site-raster+ #:+pconc-wait-site-comp-wb+
    #:+pconc-wait-site-comp-wb-sel+
    ;; runtime state & tables
    #:*pconc-table* #:*pconc-state* #:*pconc-initialized* #:*pconc-deterministic*
    #:*pconc-submit-exec* #:*pconc-pso-exec* #:*pconc-sw-exec*
    #:*pconc-submit-cluster* #:*pconc-pso-cluster* #:*pconc-sw-cluster*
    #:*pconc-sync-lw* #:*pconc-sync-waits* #:*pconc-sync-wait-ns* #:*pconc-sync-last-mode*
    ;; lifecycle, policy & adaptive wait API
    #:pconc-host-threads-p #:pconc-add-cluster
    #:pconc-reset #:pconc-recompute #:pconc-init #:pconc-mode-flags
    #:pconc-want-submit-thread-p #:pconc-want-pso-thread-p #:pconc-sw-workers
    #:pconc-observe-wait #:pconc-spin-budget #:pconc-sync-mode
    ;; compile-time solver & verifier helpers
    #:pconc-tasks #:pconc-syncs #:pconc-solve #:pconc-verify))

(in-package :pconc)

(defconstant +pconc-task-submit+     0 "off-thread GPU queue submission worker")
(defconstant +pconc-task-pso+        1 "off-thread cold shader/PSO compilation worker")
(defconstant +pconc-task-sw-raster+  2 "parallel software rasterizer tile workers")

(defconstant +present-mode-deterministic+    32  "present-open mode bit 5: deterministic run")
(defconstant +present-mode-no-async-submit+  64  "present-open mode bit 6: concplan disables off-thread GPU submit")
(defconstant +present-mode-no-async-pso+     128 "present-open mode bit 7: concplan disables off-thread cold PSO compile")

;; Presenter task cost descriptors (ns / permille; calibrated for GPU submit, cold PSO, and tile raster)
(defconstant +pconc-submit-work-ns+   35000   "typical GPU queue submit + signal + present driver work (35 us)")
(defconstant +pconc-submit-max-ns+    250000  "tail GPU queue submit work (250 us)")
(defconstant +pconc-submit-switches+  1       "handoff switches per submit job")
(defconstant +pconc-submit-contend+   50      "submit ring contention permille (SPSC)")

(defconstant +pconc-pso-work-ns+      2000000  "typical cold shader/PSO compile work (2 ms)")
(defconstant +pconc-pso-max-ns+       20000000 "tail cold shader/PSO compile work (20 ms)")
(defconstant +pconc-pso-switches+     1        "handoff switches per cold PSO compile")
(defconstant +pconc-pso-contend+      20       "PSO compile queue contention permille")

(defconstant +pconc-sw-work-ns+       400000  "typical parallel tile raster batch work (400 us)")
(defconstant +pconc-sw-max-ns+        4000000 "tail parallel tile raster batch work (4 ms)")
(defconstant +pconc-sw-switches+      4       "tile barrier switches per draw")
(defconstant +pconc-sw-contend+       100     "tile queue contention permille")
(defconstant +pconc-sw-max-workers+   8       "upper cap on planned parallel tile workers")

;; Disjoint presenter syncpoint slots (0..5) inside *PCONC-STATE*
(defconstant +pconc-sync-vk-wait+       0 "Vulkan fence wait (host-vkp-wait / host-vkp-wait-last)")
(defconstant +pconc-sync-dx12-wait+     1 "Direct3D 12 fence wait (host-dx12p-wait)")
(defconstant +pconc-sync-mtl-wait+      2 "Metal command buffer wait (host-mtlp-wait)")
(defconstant +pconc-sync-gputrack-wait+ 3 "raw/SW GPU N-in-flight ring fence wait (gputrack)")
(defconstant +pconc-sync-submit-drain+  4 "off-thread submit queue drain barrier")
(defconstant +pconc-sync-pso-drain+     5 "off-thread cold PSO compile wait")
(defconstant +pconc-sync-count+         6)
(defconstant +pconc-max-spin-ns+        4000 "bounded spin ceiling before blocking wait (ns)")

;; Shared presenter fence-wait caller site IDs (0..15) reported by maybe-prof-wait across VK, DX12, and Metal
(defconstant +pconc-wait-site-generic+     1 "present-gpu-wait (ZPASS, UMA, fallback)")
(defconstant +pconc-wait-site-rt-read+     2 "single RT / image / depth-stencil readback")
(defconstant +pconc-wait-site-rt-batch+    3 "coalesced RT (+ compute WB) readback flush")
(defconstant +pconc-wait-site-teardown+    4 "presenter close / shader & pipeline retirement")
(defconstant +pconc-wait-site-raster+      5 "raster / direct replay / helper compute wait")
(defconstant +pconc-wait-site-comp-wb+    10 "full compute SSBO writeback flush")
(defconstant +pconc-wait-site-comp-wb-sel+ 11 "selective/marked compute SSBO writeback flush")

(declaim (type conc-rt-table *pconc-table*)
         (type conc-rt-state *pconc-state*)
         (type u8 *pconc-initialized* *pconc-deterministic*)
         (type u32 *pconc-submit-exec* *pconc-pso-exec* *pconc-sw-exec*
               *pconc-submit-cluster* *pconc-pso-cluster* *pconc-sw-cluster*)
         (type (simple-array u32 (8)) *pconc-sync-lw* *pconc-sync-last-mode*)
         (type (simple-array u64 (8)) *pconc-sync-waits* *pconc-sync-wait-ns*))

(defparameter *pconc-table* (make-conc-rt-table))
(defparameter *pconc-state* (make-conc-rt-state))
(defparameter *pconc-initialized* 0)
(defparameter *pconc-deterministic* 0)
(defparameter *pconc-submit-exec* (cc-rt-pack-exec +cc-exec-fiber+ 1 2))
(defparameter *pconc-pso-exec* (cc-rt-pack-exec +cc-exec-fiber+ 1 2))
(defparameter *pconc-sw-exec* (cc-rt-pack-exec +cc-exec-fiber+ 1 1))
(defparameter *pconc-submit-cluster* 0)
(defparameter *pconc-pso-cluster* 0)
(defparameter *pconc-sw-cluster* 0)
(defparameter *pconc-sync-lw* (make-array 8 :element-type 'u32 :initial-element 4))
(defparameter *pconc-sync-waits* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *pconc-sync-wait-ns* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *pconc-sync-last-mode* (make-array 8 :element-type 'u32 :initial-element +cc-sync-futex+))

;;; ---- Build-time table population (zero runtime allocation) ----------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pconc-build-clusters ()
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
                                            1024))))
                  (push (list (car c) cores speed) out))))
            (values (nreverse out) aff))
          (values (list (list 0 4 4000)) 0)))))

(defmacro pconc-populate-build (tbl)
  "Emit static C99-lowerable initialization of TBL from build-time core:concplan cost facts."
  (let* ((kit-pair (and (boundp '*concplan-hosts*)
                        (find "KIT" *concplan-hosts*
                              :key (lambda (x) (string-upcase (symbol-name (car x))))
                              :test #'string=)))
         (kit (and kit-pair (car kit-pair)))
         (wp (core::wait-prices))
         (spin-ns (first wp))
         (mwait-ns (second wp))
         (mwait-busy (third wp)))
    (multiple-value-bind (clusters aff) (pconc-build-clusters)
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
                                 (ccrt-ntsync-nosleep-ns ,tbl) ,(ccrt-ntsync-nosleep-ns rt)
                                 (ccrt-ntsync-wait-ns ,tbl) ,(ccrt-ntsync-wait-ns rt)
                                 (ccrt-ntsync-p99-ns ,tbl) ,(ccrt-ntsync-p99-ns rt)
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
              (let ((idx 0))
                (dolist (cl clusters)
                  (let ((id (first cl)) (cores (second cl)) (speed (third cl)))
                    (incf total cores)
                    (push `(setf (aref (ccrt-cl-id ,tbl) ,idx) ,id
                                 (aref (ccrt-cl-cores ,tbl) ,idx) ,cores
                                 (aref (ccrt-cl-speed ,tbl) ,idx) ,speed)
                          forms))
                  (incf idx)))
              (push `(setf (ccrt-nclusters ,tbl) ,(length clusters)
                           (ccrt-total-cores ,tbl) ,(max 1 total)
                           (ccrt-affinity ,tbl) ,aff
                           (ccrt-handoff-ns ,tbl) 3000
                           (ccrt-handoff-p99-ns ,tbl) 12000
                           (ccrt-kernel-wait-ns ,tbl) 2500
                           (ccrt-mux-late-ns ,tbl) 4000
                           (ccrt-mux-p99-ns ,tbl) 15000
                           (ccrt-fiber-switch-ns ,tbl) 25
                           (ccrt-spin-turn-ns ,tbl) ,(if (> spin-ns 0) spin-ns 12)
                           (ccrt-mwait-turn-ns ,tbl) ,mwait-ns
                           (ccrt-mwait-busy-permille ,tbl) ,(if (> mwait-ns 0) mwait-busy 1000)
                           (ccrt-weak-cas-ns ,tbl) 25
                           (ccrt-futex-wake-ns ,tbl) 2500
                           (ccrt-oversub-penalty-ns ,tbl) 50000)
                    forms)))
        `(progn ,@(nreverse forms) nil)))))

(defun pconc-add-cluster (tbl id cores clock-mhz capacity)
  "Insert cluster ID into TBL sorted fastest-first by floor(capacity * clock-mhz / 1024),
   matching pconc-build-clusters and cc-rt-pick-cluster. Clusters beyond +CC-MAX-CLUSTERS+
   fold their core count into the slowest (last) slot so total-cores is never truncated."
  (declare (type conc-rt-table tbl) (type u32 id cores clock-mhz capacity))
  (let* ((nc (ccrt-nclusters tbl))
         (cap (if (> capacity 0) capacity 1024))
         (mhz (if (> clock-mhz 0) clock-mhz 1000))
         (c (max 1 cores))
         (speed (max 1 (wrap 32 (ash (* (wrap 64 cap) (wrap 64 mhz)) -10)))))
    (declare (type u32 nc cap mhz c speed))
    (if (< nc +cc-max-clusters+)
        (let ((at nc))
          (declare (type u32 at))
          (loop while (and (> at 0) (> speed (aref (ccrt-cl-speed tbl) (- at 1)))) do
            (let ((from (- at 1)))
              (declare (type u32 from))
              (setf (aref (ccrt-cl-id tbl) at) (aref (ccrt-cl-id tbl) from)
                    (aref (ccrt-cl-cores tbl) at) (aref (ccrt-cl-cores tbl) from)
                    (aref (ccrt-cl-speed tbl) at) (aref (ccrt-cl-speed tbl) from))
              (setq at from)))
          (setf (aref (ccrt-cl-id tbl) at) id
                (aref (ccrt-cl-cores tbl) at) c
                (aref (ccrt-cl-speed tbl) at) speed
                (ccrt-nclusters tbl) (+ nc 1)))
        (let ((last (- +cc-max-clusters+ 1)))
          (declare (type u32 last))
          (setf (aref (ccrt-cl-cores tbl) last) (+ (aref (ccrt-cl-cores tbl) last) c))))
    (setf (ccrt-total-cores tbl) (+ (ccrt-total-cores tbl) c)))
  nil)

(defmacro %maybe-probe-cputopo (tbl)
  (let* ((pkg (find-package :lib))
         (probe (and pkg (find-symbol "HOST-CPUTOPO-PROBE" pkg)))
         (field (and pkg (find-symbol "HOST-CPUTOPO-FIELD" pkg))))
    (if (and probe field (fboundp probe) (fboundp field))
        `(let ((n (,probe)))
           (declare (type u32 n))
           (when (> n 0)
             (setf (ccrt-nclusters ,tbl) 0
                   (ccrt-total-cores ,tbl) 0)
             (dotimes (i n)
               (pconc-add-cluster ,tbl i
                                  (wrap 32 (,field i 2))
                                  (wrap 32 (,field i 4))
                                  (wrap 32 (,field i 6))))
             (when (= (ccrt-total-cores ,tbl) 0)
               (setf (ccrt-total-cores ,tbl) 1))))
        nil)))

;;; ---- Runtime solver & presenter policy ------------------------------------------------------------

(defun pconc-reset ()
  "Reset presenter concurrency state, wait counters, and syncpoint latency weights."
  (cc-rt-state-reset *pconc-state*)
  (setf (aref *pconc-sync-lw* +pconc-sync-vk-wait+) 4
        (aref *pconc-sync-lw* +pconc-sync-dx12-wait+) 4
        (aref *pconc-sync-lw* +pconc-sync-mtl-wait+) 4
        (aref *pconc-sync-lw* +pconc-sync-gputrack-wait+) 4
        (aref *pconc-sync-lw* +pconc-sync-submit-drain+) 3
        (aref *pconc-sync-lw* +pconc-sync-pso-drain+) 1)
  (dotimes (i 8)
    (setf (aref *pconc-sync-waits* i) 0
          (aref *pconc-sync-wait-ns* i) 0
          (aref *pconc-sync-last-mode* i) +cc-sync-futex+))
  nil)

(defun pconc-recompute ()
  "Resolve execution models and target CPU clusters for submit, cold PSO, and SW raster tasks
   from *PCONC-TABLE* and *PCONC-DETERMINISTIC*."
  (let* ((det (if (/= *pconc-deterministic* 0) 1 0))
         (cores (max 1 (ccrt-total-cores *pconc-table*)))
         (sw-tasks (min +pconc-sw-max-workers+ cores)))
    (declare (type u32 det cores sw-tasks))
    (setq *pconc-submit-exec*
          (cc-rt-pick-exec *pconc-table* 2 +pconc-submit-work-ns+
                           +pconc-submit-switches+ +pconc-submit-contend+ det))
    (setq *pconc-pso-exec*
          (cc-rt-pick-exec *pconc-table* 2 +pconc-pso-work-ns+
                           +pconc-pso-switches+ +pconc-pso-contend+ det))
    (setq *pconc-sw-exec*
          (cc-rt-pick-exec *pconc-table* sw-tasks +pconc-sw-work-ns+
                           +pconc-sw-switches+ +pconc-sw-contend+ det))
    (setq *pconc-submit-cluster* (cc-rt-pick-cluster *pconc-table* +cc-role-io-wait+)
          *pconc-pso-cluster* (cc-rt-pick-cluster *pconc-table* +cc-role-compute+)
          *pconc-sw-cluster* (cc-rt-pick-cluster *pconc-table* +cc-role-compute+)))
  nil)

(defun pconc-init (deterministic-p)
  "Populate *PCONC-TABLE* from build facts and live CPU topology, reset state, and solve presenter policy."
  (declare (type u32 deterministic-p))
  (pconc-populate-build *pconc-table*)
  (%maybe-probe-cputopo *pconc-table*)
  (pconc-reset)
  (setq *pconc-deterministic* (if (/= deterministic-p 0) 1 0)
        *pconc-initialized* 1)
  (pconc-recompute)
  nil)

(defmacro pconc-host-threads-p ()
  "Compile-time T when the build's host platform supports OS threads (inverse of CTIL_ONE_THREAD):
   true on unix/win32/android/etc. regardless of whether the guest uses :threads-host; false on
   :dos, :lv2, or :horizon without :threads-host."
  (let ((plat (build-value :platform :unix)))
    (and (not (member plat '(:dos :lv2)))
         (or (not (eq plat :horizon))
             (build-has :threads-host))
         t)))

(defun pconc-want-submit-thread-p ()
  "1 when core:concplan approves an off-thread GPU submission worker, 0 to stay inline."
  (if (not (pconc-host-threads-p))
      0
      (if (and (= *pconc-deterministic* 0)
               (/= (cc-rt-exec-mode *pconc-submit-exec*) +cc-exec-fiber+))
          1
          0)))

(defun pconc-want-pso-thread-p ()
  "1 when core:concplan approves an off-thread cold shader/PSO compilation worker, 0 to stay inline."
  (if (not (pconc-host-threads-p))
      0
      (if (and (= *pconc-deterministic* 0)
               (/= (cc-rt-exec-mode *pconc-pso-exec*) +cc-exec-fiber+))
          1
          0)))

(defun pconc-sw-workers ()
  "Planned worker count for parallel software rasterization (>= 1; constant 1 on CTIL_ONE_THREAD hosts)."
  (if (not (pconc-host-threads-p))
      1
      (if (or (/= *pconc-deterministic* 0)
              (= (cc-rt-exec-mode *pconc-sw-exec*) +cc-exec-fiber+))
          1
          (max 1 (cc-rt-exec-workers *pconc-sw-exec*)))))

(defun pconc-mode-flags (base-mode)
  "Initialize presenter concurrency policy for BASE-MODE and add bits 64/128 where core:concplan
   selects inline (+CC-EXEC-FIBER+) execution for GPU submit or cold PSO compilation.
   Constant-folds without runtime init on single-thread (CTIL_ONE_THREAD) host platforms."
  (declare (type u32 base-mode))
  (if (not (pconc-host-threads-p))
      (logior base-mode +present-mode-no-async-submit+ +present-mode-no-async-pso+)
      (progn
        (pconc-init (if (logtest base-mode +present-mode-deterministic+) 1 0))
        (logior base-mode
                (if (= (pconc-want-submit-thread-p) 0) +present-mode-no-async-submit+ 0)
                (if (= (pconc-want-pso-thread-p) 0) +present-mode-no-async-pso+ 0)))))

(defun pconc-observe-wait (slot wait-ns)
  "Feed observed GPU/presenter wait WAIT-NS into core:concplan slot SLOT -> chosen +CC-SYNC-*+ mode.
   Zero-cost no-op returning +CC-SYNC-FUTEX+ on single-thread (CTIL_ONE_THREAD) hosts."
  (declare (type u32 slot) (type u64 wait-ns) (ignorable slot wait-ns))
  (if (not (pconc-host-threads-p))
      +cc-sync-futex+
      (let ((s (if (< slot +pconc-sync-count+) slot 0)))
        (declare (type u32 s))
        (setf (aref *pconc-sync-waits* s) (+ (aref *pconc-sync-waits* s) 1)
              (aref *pconc-sync-wait-ns* s) (cc-rt-sat-add (aref *pconc-sync-wait-ns* s) wait-ns))
        (let ((m (cc-rt-observe-sync *pconc-table* *pconc-state* s wait-ns
                                     0 1 (aref *pconc-sync-lw* s) 0)))
          (declare (type u32 m))
          (setf (aref *pconc-sync-last-mode* s) m)
          m))))

(defun pconc-spin-budget (slot)
  "Adaptive spin budget (ns) before blocking on presenter syncpoint SLOT (0 in deterministic or
   single-thread hosts, bounded by +PCONC-MAX-SPIN-NS+)."
  (declare (type u32 slot) (ignorable slot))
  (if (not (pconc-host-threads-p))
      0
      (if (/= *pconc-deterministic* 0)
          0
          (let ((s (if (< slot +pconc-sync-count+) slot 0)))
            (declare (type u32 s))
            (let ((m (aref *pconc-sync-last-mode* s)))
              (declare (type u32 m))
              (if (or (= (aref (ccrs-samples *pconc-state*) s) 0)
                      (and (/= m +cc-sync-spin+)
                           (/= m +cc-sync-timed-wait+)
                           (/= m +cc-sync-spin-then-futex+)))
                  0
                  (min (cc-rt-spin-budget *pconc-table*
                                          (aref (ccrs-ewma-wait-ns *pconc-state*) s)
                                          (aref (ccrs-ewma-p99-ns *pconc-state*) s)
                                          (aref *pconc-sync-lw* s))
                       +pconc-max-spin-ns+)))))))

(defun pconc-sync-mode (slot)
  "Last chosen core:concplan sync mechanism (+CC-SYNC-*+) for presenter syncpoint SLOT."
  (declare (type u32 slot) (ignorable slot))
  (if (not (pconc-host-threads-p))
      +cc-sync-futex+
      (aref *pconc-sync-last-mode* (if (< slot +pconc-sync-count+) slot 0))))

;; Wire raw/SW GPU N-in-flight fence waits (gputrack.lisp) into +PCONC-SYNC-GPUTRACK-WAIT+ when loaded.
(defmacro %maybe-wire-gputrack ()
  (let ((sym (and (find-package :gputrack) (find-symbol "GPUTRACK-OBSERVE-WAIT" :gputrack))))
    (when sym
      `(defun ,sym (wait-ns)
         (declare (type u64 wait-ns))
         (pconc-observe-wait +pconc-sync-gputrack-wait+ wait-ns)
         nil))))
(%maybe-wire-gputrack)

;;; ---- Compile-time solver & verifier helpers (host verification & planning) ------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pconc-tasks ()
    "Declarative CORE:CONC-TASK specs for the presenter's concurrent work streams."
    (list (make-conc-task :id +pconc-task-submit+
                          :role :io-wait
                          :work-ns +pconc-submit-work-ns+
                          :work-max-ns +pconc-submit-max-ns+
                          :switches +pconc-submit-switches+
                          :contend-permille +pconc-submit-contend+
                          :label "present-submit")
          (make-conc-task :id +pconc-task-pso+
                          :role :compute
                          :work-ns +pconc-pso-work-ns+
                          :work-max-ns +pconc-pso-max-ns+
                          :switches +pconc-pso-switches+
                          :contend-permille +pconc-pso-contend+
                          :label "present-pso")
          (make-conc-task :id +pconc-task-sw-raster+
                          :role :compute
                          :work-ns +pconc-sw-work-ns+
                          :work-max-ns +pconc-sw-max-ns+
                          :switches +pconc-sw-switches+
                          :contend-permille +pconc-sw-contend+
                          :label "present-sw-raster")))

  (defun pconc-syncs ()
    "Declarative CORE:CONC-SYNC specs for presenter fence and queue-drain waits."
    (list (make-conc-sync :id +pconc-sync-vk-wait+
                          :wait-ns 150000 :wait-p99-ns 2000000 :wait-max-ns 16000000
                          :ready-fibers 0 :waiters 1 :late-weight 4 :fd-mux-p nil :bounded-p t
                          :label "vk-fence")
          (make-conc-sync :id +pconc-sync-dx12-wait+
                          :wait-ns 150000 :wait-p99-ns 2000000 :wait-max-ns 16000000
                          :ready-fibers 0 :waiters 1 :late-weight 4 :fd-mux-p nil :bounded-p t
                          :label "dx12-fence")
          (make-conc-sync :id +pconc-sync-mtl-wait+
                          :wait-ns 150000 :wait-p99-ns 2000000 :wait-max-ns 16000000
                          :ready-fibers 0 :waiters 1 :late-weight 4 :fd-mux-p nil :bounded-p t
                          :label "mtl-fence")
          (make-conc-sync :id +pconc-sync-gputrack-wait+
                          :wait-ns 100000 :wait-p99-ns 1500000 :wait-max-ns 16000000
                          :ready-fibers 0 :waiters 1 :late-weight 4 :fd-mux-p nil :bounded-p t
                          :label "gputrack-fence")
          (make-conc-sync :id +pconc-sync-submit-drain+
                          :wait-ns 25000 :wait-p99-ns 200000 :wait-max-ns 2000000
                          :ready-fibers 0 :waiters 1 :late-weight 3 :fd-mux-p nil :bounded-p t
                          :label "submit-drain")
          (make-conc-sync :id +pconc-sync-pso-drain+
                          :wait-ns 1500000 :wait-p99-ns 15000000 :wait-max-ns 50000000
                          :ready-fibers 0 :waiters 1 :late-weight 1 :fd-mux-p nil :bounded-p t
                          :label "pso-drain")))

  (defun pconc-solve (host &key deterministic-p)
    "Solve presenter concurrency plan on registered CORE:CONCPLAN host HOST."
    (concplan-solve host (pconc-tasks) (pconc-syncs) :deterministic-p deterministic-p))

  (defun pconc-verify (host plan &key deterministic-p)
    "Verify presenter concurrency plan PLAN on HOST via CORE:CONCPLAN-VERIFY."
    (concplan-verify host (pconc-tasks) (pconc-syncs) plan :deterministic-p deterministic-p)))
