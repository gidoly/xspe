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

(defconstant +sched-conc-kinds-max+ 32)
(defconstant +sched-conc-unit-wait-base+ 16)
(defconstant +sched-conc-lock-slot+ 63)
(defconstant +sched-conc-reprobe-turns+ 64)
(defconstant +sched-conc-max-spin-ns+ 4000)

;; Per-caller sched_lock hold/wait profiling IDs (#3414)
(defconstant +sched-lc-thread+     0 "sched-host-thread: guest turn, os-call, spawn, core take/release")
(defconstant +sched-lc-unit+       1 "sched-host-unit: unit turn, os-unit-begin/end")
(defconstant +sched-lc-loop+       2 "sched-loop-host: main loop tick, expire, spawn, stall-dump")
(defconstant +sched-lc-world+      3 "sched-stop-world / sched-resume-world")
(defconstant +sched-lc-strengthen+ 4 "sched-strengthen: weak-lock upgrade")
(defconstant +sched-lc-step+       5 "sched-host-relock-step / yield-wait: nested call slice")
(defconstant +sched-lc-unit-cb+    6 "sched-unit-locked: unit DMA/MMIO callback while unlocked")
(defconstant +sched-lc-wait-own+   7 "sched-host-wait-own: timed wait sleep/spin")
(defconstant +sched-lc-wait-sync+  8 "sched-host-wait-sync: syncpoint spin/futex wait")
(defconstant +sched-lc-wait-multi+ 9 "sched-host-wait-multi: /dev/ntsync multi-object wait")
(defconstant +sched-lc-ext+       10 "external machine callers")
(defconstant +sched-lc-unit-wake+ 11 "unlocked unit wake or cross-unit signal callback")
(defconstant +sched-lc-stall+     12 "watchdog or stall-report lock")
(defconstant +sched-lc-tick+      13 "platform or services periodic tick")
(defconstant +sched-lc-unit-sync+ 14 "host-CPU to unit synchronization")
(defconstant +sched-lc-count+     15)

(declaim (type conc-rt-table *sched-conc-table*)
         (type conc-rt-state *sched-conc-state*)
         (type (unsigned-byte 8) *sched-conc-calibrated* *sched-conc-deterministic*
               *sched-lock-prof* *sched-lock-check* *sched-lock-held-active* *sched-lock-held-caller*)
         (type (unsigned-byte 32) *sched-host-threads* *sched-conc-exec-packed* *sched-conc-lock-mode* *sched-conc-weak-probe*)
         (type (unsigned-byte 64) *sched-conc-spin-hits* *sched-conc-futex-sleeps* *sched-conc-ntsync-sleeps*
               *sched-conc-ntsync-nosleep-ns* *sched-conc-ntsync-wait-ns* *sched-conc-ntsync-p99-ns*
               *sched-conc-weak-hits* *sched-conc-weak-upgrades* *sched-conc-weak-bypasses* *sched-conc-pinned*
               *sched-lock-held-since*)
         (type (simple-array (unsigned-byte 32) (32)) *sched-conc-kind-lw*)
         (type (simple-array (unsigned-byte 8) (32)) *sched-conc-kind-mux*)
         (type (simple-array (unsigned-byte 32) (64)) *sched-conc-slot-lock-mode* *sched-conc-slot-weak-probe*)
         (type (simple-array (unsigned-byte 64) (8)) *sched-conc-cl-mask-lo* *sched-conc-cl-mask-hi*)
         (type (simple-array (unsigned-byte 64) (16))
               *sched-lock-calls* *sched-lock-hold-us* *sched-lock-max-us* *sched-lock-wait-us* *sched-lock-wake-us*)
         (type (simple-array (unsigned-byte 64) (288)) *sched-lock-sig-us*)
         (type (unsigned-byte 8) *sched-probe-active* *sched-probe-cmd* *sched-probe-turn*
               *sched-probe-ready* *sched-probe-done*)
         (type (signed-byte 32) *sched-probe-ev-w* *sched-probe-ev-m*)
         (type (simple-array (unsigned-byte 64) (16)) *sched-probe-samples*))

(defparameter *sched-conc-table* (make-conc-rt-table))
(defparameter *sched-conc-state* (make-conc-rt-state))
(defparameter *sched-conc-calibrated* 0)
(defparameter *sched-conc-deterministic* 0)
(defparameter *sched-host-threads* 0
  "Detected runnable host threads (0 = not yet probed via HOST-SCHED-THREADS).")
(defparameter *sched-conc-exec-packed* 0)
(defparameter *sched-conc-lock-mode* +cc-lock-none+)
(defparameter *sched-conc-weak-probe* 0)
(defparameter *sched-conc-spin-hits* 0)
(defparameter *sched-conc-futex-sleeps* 0)
(defparameter *sched-conc-ntsync-sleeps* 0)
(defparameter *sched-conc-ntsync-nosleep-ns* 0)
(defparameter *sched-conc-ntsync-wait-ns* 0)
(defparameter *sched-conc-ntsync-p99-ns* 0)
(defparameter *sched-conc-weak-hits* 0)
(defparameter *sched-conc-weak-upgrades* 0)
(defparameter *sched-conc-weak-bypasses* 0)
(defparameter *sched-conc-pinned* 0)
(defparameter *sched-conc-kind-lw* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *sched-conc-kind-mux* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *sched-conc-slot-lock-mode* (make-array 64 :element-type '(unsigned-byte 32) :initial-element +cc-lock-none+))
(defparameter *sched-conc-slot-weak-probe* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sched-conc-cl-mask-lo* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sched-conc-cl-mask-hi* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sched-probe-active* 0)
(defparameter *sched-probe-cmd* 0)
(defparameter *sched-probe-turn* 0)
(defparameter *sched-lock-prof* 0)
(defparameter *sched-lock-check* 0)
(defparameter *sched-lock-held-active* 0)
(defparameter *sched-lock-held-since* 0)
(defparameter *sched-lock-held-caller* 0)
(defparameter *sched-lock-calls* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sched-lock-hold-us* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sched-lock-max-us* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sched-lock-wait-us* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sched-lock-wake-us* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *sched-lock-sig-us* (make-array 288 :element-type '(unsigned-byte 64) :initial-element 0))

(defun sched-lock-prof-reset ()
  "Clear all per-caller sched_lock profiling counters."
  (setq *sched-lock-held-active* 0 *sched-lock-held-since* 0 *sched-lock-held-caller* 0)
  (dotimes (i 16)
    (setf (aref *sched-lock-calls* i) 0
          (aref *sched-lock-hold-us* i) 0
          (aref *sched-lock-max-us* i) 0
          (aref *sched-lock-wait-us* i) 0
          (aref *sched-lock-wake-us* i) 0))
  (dotimes (i 288)
    (setf (aref *sched-lock-sig-us* i) 0))
  nil)

(defun sched-lock-signal (who)
  "Signal WHO under sched_lock, stamping *SCHED-LOCK-SIG-US* on the first signal when profiling."
  (declare (type (unsigned-byte 32) who))
  (when (and (/= *sched-lock-prof* 0) (< who 288) (= (aref *sched-lock-sig-us* who) 0))
    (setf (aref *sched-lock-sig-us* who) (host-sched-usec)))
  (host-sched-signal who)
  nil)

(defun sched-lock-broadcast ()
  "Broadcast under sched_lock, stamping unstamped *SCHED-LOCK-SIG-US* slots when profiling."
  (when (/= *sched-lock-prof* 0)
    (let ((now (host-sched-usec)))
      (declare (type (unsigned-byte 64) now))
      (dotimes (i 288)
        (when (= (aref *sched-lock-sig-us* i) 0)
          (setf (aref *sched-lock-sig-us* i) now)))))
  (host-sched-broadcast)
  nil)

(defun sched-wmask-add (mask who)
  "Under sched_lock: record host-thread slot WHO in 6-word waiter bitmask MASK (word 5 = overflow count)."
  (declare (type (simple-array (unsigned-byte 64) (6)) mask)
           (type (unsigned-byte 32) who))
  (if (< who 320)
      (let ((w (ash who -6)))
        (declare (type (unsigned-byte 32) w))
        (setf (aref mask w) (bitset-set (aref mask w) (logand who 63))))
      (setf (aref mask 5) (+ (aref mask 5) 1)))
  nil)

(defun sched-wmask-del (mask who)
  "Under sched_lock: clear host-thread slot WHO from 6-word waiter bitmask MASK."
  (declare (type (simple-array (unsigned-byte 64) (6)) mask)
           (type (unsigned-byte 32) who))
  (if (< who 320)
      (let ((w (ash who -6)))
        (declare (type (unsigned-byte 32) w))
        (setf (aref mask w) (bitset-clear (aref mask w) (logand who 63))))
      (when (> (aref mask 5) 0)
        (setf (aref mask 5) (- (aref mask 5) 1))))
  nil)

(defun sched-wmask-clear (mask)
  "Under sched_lock: zero all 6 words of waiter bitmask MASK."
  (declare (type (simple-array (unsigned-byte 64) (6)) mask))
  (dotimes (i 6)
    (setf (aref mask i) 0))
  nil)

(defun sched-wmask-wake-all (mask)
  "Under sched_lock: signal only the host-thread slots recorded in MASK (falling back to broadcast on overflow)."
  (declare (type (simple-array (unsigned-byte 64) (6)) mask))
  (if (/= (aref mask 5) 0)
      (sched-lock-broadcast)
      (do-bitset-words (who mask 5)
        (sched-lock-signal who)))
  nil)

(defun sched-lock-prof-set (on)
  "Enable (ON /= 0) or disable (ON = 0) per-caller sched_lock hold/wait profiling."
  (declare (type (unsigned-byte 8) on))
  (setq *sched-lock-prof* (if (= on 0) 0 1))
  (when (= *sched-lock-prof* 0)
    (setq *sched-lock-held-active* 0 *sched-lock-held-since* 0))
  nil)

(defun sched-lock-check-set (on)
  "Enable (ON /= 0) or disable (ON = 0) debug same-thread sched_lock re-entry detection."
  (declare (type (unsigned-byte 8) on))
  (setq *sched-lock-check* (if (= on 0) 0 1))
  nil)

(defun sched-lock-caller-name (c)
  "Human-readable caller tag for +SCHED-LC-*+ index C."
  (declare (type (unsigned-byte 8) c))
  (match-case c
    (+sched-lc-thread+ "thread")
    (+sched-lc-unit+ "unit")
    (+sched-lc-loop+ "loop")
    (+sched-lc-world+ "world")
    (+sched-lc-strengthen+ "strengthen")
    (+sched-lc-step+ "step")
    (+sched-lc-unit-cb+ "unit-cb")
    (+sched-lc-wait-own+ "wait-own")
    (+sched-lc-wait-sync+ "wait-sync")
    (+sched-lc-wait-multi+ "wait-multi")
    (+sched-lc-ext+ "ext")
    (+sched-lc-unit-wake+ "unit-wake")
    (+sched-lc-stall+ "stall")
    (+sched-lc-tick+ "tick")
    (+sched-lc-unit-sync+ "unit-sync")
    (_ "other")))

(defun sched-lock-prof-dump ()
  "Write non-zero per-caller sched_lock hold, acquire-wait, and wake-reacquire measurements (microseconds)."
  (dotimes (c +sched-lc-count+)
    (let ((calls (aref *sched-lock-calls* c)))
      (declare (type (unsigned-byte 64) calls))
      (when (> calls 0)
        (let* ((hold (aref *sched-lock-hold-us* c))
               (maxh (aref *sched-lock-max-us* c))
               (wait (aref *sched-lock-wait-us* c))
               (wake (aref *sched-lock-wake-us* c))
               (avg (floor hold calls)))
          (declare (type (unsigned-byte 64) hold maxh wait wake avg))
          (host-write-string "sched_lock ")
          (host-write-string (sched-lock-caller-name c))
          (host-write-string ": calls=")
          (host-write-udec calls)
          (host-write-string " hold_us=")
          (host-write-udec hold)
          (host-write-string " avg_us=")
          (host-write-udec avg)
          (host-write-string " max_us=")
          (host-write-udec maxh)
          (host-write-string " wait_us=")
          (host-write-udec wait)
          (host-write-string " wake_us=")
          (host-write-udec wake)
          (host-newline)))))
  nil)
(defparameter *sched-probe-ready* 0)
(defparameter *sched-probe-done* 0)
(defparameter *sched-probe-ev-w* -1)
(defparameter *sched-probe-ev-m* -1)
(defparameter *sched-probe-samples* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))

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
                                 (ccrt-ntsync-nosleep-ns ,tbl) 0
                                 (ccrt-ntsync-wait-ns ,tbl) 0
                                 (ccrt-ntsync-p99-ns ,tbl) 0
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

(defun sched-conc-detect-threads ()
  "Probe the running host's runnable thread count via HOST-SCHED-THREADS and reflect it in
   *SCHED-HOST-THREADS* and *SCHED-CONC-TABLE* (leaving build/test overrides intact when the
   reference stub returns 0)."
  (let ((n (if (build-has :threads-host) (host-sched-threads) 1)))
    (declare (type (unsigned-byte 32) n))
    (when (> n 0)
      (setq *sched-host-threads* n)
      (setf (ccrt-total-cores *sched-conc-table*) n)
      (when (<= (ccrt-nclusters *sched-conc-table*) 1)
        (setf (ccrt-nclusters *sched-conc-table*) 1
              (aref (ccrt-cl-cores *sched-conc-table*) 0) n))))
  nil)

(defun sched-conc-reset ()
  "Reset concurrency table, adaptive EWMA state, syncpoint hints, and telemetry counters."
  (dotimes (i +cc-max-clusters+)
    (setf (aref (ccrt-cl-id *sched-conc-table*) i) 0
          (aref (ccrt-cl-cores *sched-conc-table*) i) 0
          (aref (ccrt-cl-speed *sched-conc-table*) i) 0
          (aref *sched-conc-cl-mask-lo* i) 0
          (aref *sched-conc-cl-mask-hi* i) 0))
  (setq *sched-host-threads* 0)
  (sched-conc-populate-build *sched-conc-table* *sched-conc-cl-mask-lo* *sched-conc-cl-mask-hi*)
  (sched-conc-detect-threads)
  (cc-rt-state-reset *sched-conc-state*)
  (dotimes (i +sched-conc-kinds-max+)
    (setf (aref *sched-conc-kind-lw* i) (if (>= i +sched-conc-unit-wait-base+) 2 1)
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
          *sched-conc-ntsync-sleeps* 0
          *sched-conc-ntsync-nosleep-ns* 0
          *sched-conc-ntsync-wait-ns* 0
          *sched-conc-ntsync-p99-ns* 0
          *sched-conc-weak-hits* 0
          *sched-conc-weak-upgrades* 0
          *sched-conc-weak-bypasses* 0
          *sched-conc-pinned* 0))
  (sched-lock-prof-reset)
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
    (when (>= (1+ idx) (ccrt-nclusters *sched-conc-table*))
      (setf (ccrt-nclusters *sched-conc-table*) (1+ idx)))
    (let ((tot 0))
      (declare (type (unsigned-byte 32) tot))
      (dotimes (i (ccrt-nclusters *sched-conc-table*))
        (setq tot (+ tot (aref (ccrt-cl-cores *sched-conc-table*) i))))
      (setf (ccrt-total-cores *sched-conc-table*) (max 1 tot))
      (setq *sched-host-threads* (ccrt-total-cores *sched-conc-table*))))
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
                (and (>= nc +cc-max-clusters+) (= (1+ i) nc)))
        (sched-conc-set-cluster i (aref (ccrt-cl-id tbl) i) (+ (aref (ccrt-cl-cores tbl) i) cores)
                                (max speed (aref (ccrt-cl-speed tbl) i))
                                (logior (aref *sched-conc-cl-mask-lo* i) mask-lo)
                                (logior (aref *sched-conc-cl-mask-hi* i) mask-hi))
        (return-from sched-conc-tier-add nil)))
    (loop
      (when (or (= at 0) (>= (aref (ccrt-cl-speed tbl) (1- at)) speed)) (return))
      (let ((from (1- at)))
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
  (let ((n (lib:host-cputopo-probe)) (tiers 0) (aff-cap *sched-host-threads*))
    (declare (type (unsigned-byte 32) n tiers aff-cap))
    (dotimes (i n)
      (when (/= (lib:host-cputopo-field i 6) (lib:host-cputopo-field 0 6)) (setq tiers 1)))
    (when (= tiers 1)
      (setf (ccrt-nclusters *sched-conc-table*) 0
            (ccrt-affinity *sched-conc-table*) 1)
      (dotimes (i n)
        (sched-conc-tier-add (wrap 32 (lib:host-cputopo-field i 6)) (wrap 32 (lib:host-cputopo-field i 4))
                             (wrap 32 (lib:host-cputopo-field i 2))
                             (lib:host-cputopo-field i 0) (lib:host-cputopo-field i 1)))
      (when (and (> aff-cap 0) (< aff-cap (ccrt-total-cores *sched-conc-table*)))
        (setq *sched-host-threads* aff-cap)
        (setf (ccrt-total-cores *sched-conc-table*) aff-cap))))
  nil)

(defun sched-conc-probe-sort (n)
  "Insertion-sort the first N entries of *SCHED-PROBE-SAMPLES* ascending."
  (declare (type (unsigned-byte 32) n))
  (let ((i 1))
    (declare (type (unsigned-byte 32) i))
    (loop while (< i n) do
      (let ((v (aref *sched-probe-samples* i))
            (j i))
        (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) j))
        (loop while (and (> j 0) (> (aref *sched-probe-samples* (1- j)) v)) do
          (setf (aref *sched-probe-samples* j) (aref *sched-probe-samples* (1- j)))
          (setq j (1- j)))
        (setf (aref *sched-probe-samples* j) v))
      (setq i (1+ i))))
  nil)

(defun sched-conc-probe-worker ()
  "Temporary calibration worker spawned by SCHED-CONC-PROBE-WAKES: echoes cross-thread wakes
   by HOST-SCHED-WAIT (cmd=1) and /dev/ntsync (cmd=2, when built with :sync-ntsync) until cmd=3."
  (host-sched-lock)
  (loop
    (let ((cmd *sched-probe-cmd*))
      (declare (type (unsigned-byte 8) cmd))
      (case cmd
        (1
          (when (/= *sched-probe-ready* 1)
            (setq *sched-probe-ready* 1)
            (host-sched-signal thread-max))
          (loop while (and (= *sched-probe-cmd* 1) (= *sched-probe-turn* 0)) do
            (host-sched-wait 0 0))
          (when (and (= *sched-probe-cmd* 1) (= *sched-probe-turn* 1))
            (setq *sched-probe-turn* 0)
            (host-sched-signal thread-max)))
        (2
          (if (build-has :sync-ntsync)
              (progn
                (when (/= *sched-probe-ready* 2)
                  (setq *sched-probe-ready* 2)
                  (host-sched-signal thread-max))
                (let ((ev-w *sched-probe-ev-w*)
                      (ev-m *sched-probe-ev-m*))
                  (declare (type (signed-byte 32) ev-w ev-m))
                  (loop while (and (= *sched-probe-cmd* 2) (= *sched-probe-turn* 0)) do
                    (host-sched-unlock)
                    (host-ntsync-wait 0 ev-w -1 -1 -1 1 #xFFFFFFFFFFFFFFFF)
                    (host-sched-lock))
                  (when (and (= *sched-probe-cmd* 2) (= *sched-probe-turn* 1))
                    (setq *sched-probe-turn* 0)
                    (host-ntsync-event-set ev-m))))
              (progn
                (setq *sched-probe-done* 1)
                (host-sched-signal thread-max)
                (return))))
        (t
          (setq *sched-probe-done* 1)
          (host-sched-signal thread-max)
          (return)))))
  (host-sched-unlock)
  nil)

(defun sched-conc-probe-wakes ()
  "Run one shared two-thread cross-thread real-wake probe for both HOST-SCHED-WAIT and (when built
   with :sync-ntsync and /dev/ntsync is present) /dev/ntsync under the identical lock/sleep/wake
   protocol, folding median and tail (max of 16 batches) per-wake latency into *SCHED-CONC-TABLE*.
   Leaves ccrt-kernel-wait-ns untouched so lock-policy thresholds in futex-only builds stay intact."
  (let ((fx-med 0) (fx-p99 0)
        (nt-nosleep 0) (nt-med 0) (nt-p99 0)
        (ev-w -1) (ev-m -1) (in-nt 0))
    (declare (type (unsigned-byte 64) fx-med fx-p99 nt-nosleep nt-med nt-p99)
             (type (signed-byte 32) ev-w ev-m)
             (type (unsigned-byte 8) in-nt))
    ;; Spawn one temporary worker thread for both real-wake legs (host-sched-start runs unlocked)
    (host-sched-lock)
    (setq *sched-probe-active* 1 *sched-probe-cmd* 1 *sched-probe-turn* 0
          *sched-probe-ready* 0 *sched-probe-done* 0
          *sched-probe-ev-w* -1 *sched-probe-ev-m* -1)
    (host-sched-unlock)
    (let ((rc (host-sched-start 0)))
      (declare (type (signed-byte 32) rc))
      (host-sched-lock)
      (if (< rc 0)
        (progn
          (setq *sched-probe-active* 0 *sched-probe-cmd* 0)
          (host-sched-unlock)
          (return-from sched-conc-probe-wakes nil))
        (progn
          (loop while (/= *sched-probe-ready* 1) do
            (host-sched-wait thread-max 0))
          ;; Leg 1: HOST-SCHED-WAIT, two-thread real sleeping wake (4 warmup + 16 batches x 8 round-trips = 16 wakes/batch)
          (dotimes (_ 4)
            (setq *sched-probe-turn* 1)
            (host-sched-signal 0)
            (loop while (= *sched-probe-turn* 1) do
              (host-sched-wait thread-max 0)))
          (dotimes (b 16)
            (let ((t0 (host-sched-usec)))
              (declare (type (unsigned-byte 64) t0))
              (dotimes (_ 8)
                (setq *sched-probe-turn* 1)
                (host-sched-signal 0)
                (loop while (= *sched-probe-turn* 1) do
                  (host-sched-wait thread-max 0)))
              (let* ((t1 (host-sched-usec))
                     (dt (if (> t1 t0) (- t1 t0) 1)))
                (declare (type (unsigned-byte 64) t1 dt))
                (setf (aref *sched-probe-samples* b) (max 100 (floor (* dt 1000) 16))))))
          (sched-conc-probe-sort 16)
          (setq fx-med (aref *sched-probe-samples* 8)
                fx-p99 (aref *sched-probe-samples* 15))
          ;; Leg 2: /dev/ntsync two-thread real sleeping wake on the exact same two threads
          (when (and (build-has :sync-ntsync) (/= (host-ntsync-avail) 0))
            (setq ev-w (host-ntsync-event-create 0 0)
                  ev-m (host-ntsync-event-create 0 0))
            (when (and (>= ev-w 0) (>= ev-m 0))
              ;; Uncontended event-set + wait(0) entry cost (worker is parked on cmd=1; release lock)
              (host-sched-unlock)
              (dotimes (_ 8)
                (host-ntsync-event-set ev-m)
                (host-ntsync-wait 0 ev-m -1 -1 -1 1 0))
              (let ((t0 (host-sched-usec)))
                (declare (type (unsigned-byte 64) t0))
                (dotimes (_ 256)
                  (host-ntsync-event-set ev-m)
                  (host-ntsync-wait 0 ev-m -1 -1 -1 1 0))
                (let* ((t1 (host-sched-usec))
                       (dt (if (> t1 t0) (- t1 t0) 1)))
                  (declare (type (unsigned-byte 64) t1 dt))
                  (setq nt-nosleep (max 100 (floor (* dt 1000) 256)))))
              (host-sched-lock)
              ;; Switch worker cleanly to cmd=2 (ntsync leg)
              (setq *sched-probe-ev-w* ev-w *sched-probe-ev-m* ev-m
                    *sched-probe-cmd* 2 *sched-probe-turn* 0 in-nt 1)
              (host-sched-signal 0)
              (loop while (/= *sched-probe-ready* 2) do
                (host-sched-wait thread-max 0))
              (dotimes (_ 4)
                (setq *sched-probe-turn* 1)
                (host-ntsync-event-set ev-w)
                (loop while (= *sched-probe-turn* 1) do
                  (host-sched-unlock)
                  (host-ntsync-wait 0 ev-m -1 -1 -1 1 #xFFFFFFFFFFFFFFFF)
                  (host-sched-lock)))
              (dotimes (b 16)
                (let ((t0 (host-sched-usec)))
                  (declare (type (unsigned-byte 64) t0))
                  (dotimes (_ 8)
                    (setq *sched-probe-turn* 1)
                    (host-ntsync-event-set ev-w)
                    (loop while (= *sched-probe-turn* 1) do
                      (host-sched-unlock)
                      (host-ntsync-wait 0 ev-m -1 -1 -1 1 #xFFFFFFFFFFFFFFFF)
                      (host-sched-lock)))
                  (let* ((t1 (host-sched-usec))
                         (dt (if (> t1 t0) (- t1 t0) 1)))
                    (declare (type (unsigned-byte 64) t1 dt))
                    (setf (aref *sched-probe-samples* b) (max 100 (floor (* dt 1000) 16))))))
              (sched-conc-probe-sort 16)
              (setq nt-med (aref *sched-probe-samples* 8)
                    nt-p99 (aref *sched-probe-samples* 15))))
          ;; Shut down the probe worker cleanly
          (setq *sched-probe-cmd* 3)
          (if (and (= in-nt 1) (build-has :sync-ntsync))
              (host-ntsync-event-set ev-w)
              (host-sched-signal 0))
          (loop while (= *sched-probe-done* 0) do
            (host-sched-wait thread-max 0))
          (setq *sched-probe-active* 0 *sched-probe-cmd* 0
                *sched-probe-ev-w* -1 *sched-probe-ev-m* -1)
          (host-sched-unlock))))
    (when (build-has :sync-ntsync)
      (when (>= ev-w 0) (host-ntsync-close ev-w))
      (when (>= ev-m 0) (host-ntsync-close ev-m)))
    ;; Fold apples-to-apples real-wake measurements:
    ;; *sched-conc-table*'s ntsync fields stay 0 so single-object waits (cc-rt-pick-sync /
    ;; sched-conc-sync-spin-budget) keep their futex spin budgets intact; multi-object dispatch
    ;; reads *sched-conc-ntsync-wait-ns* / *sched-conc-ntsync-p99-ns* directly.
    (when (> fx-med 0)
      (setf (ccrt-handoff-ns *sched-conc-table*) fx-med
            (ccrt-handoff-p99-ns *sched-conc-table*) (max fx-med fx-p99)))
    (setf (ccrt-ntsync-nosleep-ns *sched-conc-table*) 0
          (ccrt-ntsync-wait-ns *sched-conc-table*) 0
          (ccrt-ntsync-p99-ns *sched-conc-table*) 0)
    (if (and (build-has :sync-ntsync) (> nt-med 0))
        (setq *sched-conc-ntsync-nosleep-ns* nt-nosleep
              *sched-conc-ntsync-wait-ns* nt-med
              *sched-conc-ntsync-p99-ns* (max nt-med nt-p99))
        (setq *sched-conc-ntsync-nosleep-ns* 0
              *sched-conc-ntsync-wait-ns* 0
              *sched-conc-ntsync-p99-ns* 0)))
  nil)

(defun sched-conc-calibrate ()
  "Host mode: once, lazily: the running CPU's core tiers (SCHED-CONC-TOPOLOGY), timed sleep lateness
   (HOST-WAIT-LATE, for mux/timed waits), and one shared two-thread real-wake probe (SCHED-CONC-PROBE-WAKES)
   for HOST-SCHED-WAIT and (when built with :sync-ntsync) /dev/ntsync folded into *SCHED-CONC-TABLE*."
  (when (and (sched-host-mode-p) (= *sched-conc-calibrated* 0))
    (setq *sched-conc-calibrated* 1)
    (sched-conc-topology)
    (let ((late (host-wait-late)))
      (declare (type (unsigned-byte 64) late))
      (when (and (> late 0) (< late 50000000))
        (when (> late (ccrt-mux-late-ns *sched-conc-table*))
          (setf (ccrt-mux-late-ns *sched-conc-table*) late))
        (let ((p99 (cc-rt-sat-mul 2 late)))
          (declare (type (unsigned-byte 64) p99))
          (when (> p99 (ccrt-mux-p99-ns *sched-conc-table*))
            (setf (ccrt-mux-p99-ns *sched-conc-table*) p99)))))
    (sched-conc-probe-wakes))
  nil)

(defun sched-conc-set-kind-hint (kind late-weight fd-mux-p)
  "Register guest OS syncpoint hints for wait KIND (1..15): latency weight and multi-object mux flag."
  (declare (type (unsigned-byte 32) kind late-weight) (type (unsigned-byte 8) fd-mux-p))
  (when (and (> kind 0) (< kind +sched-conc-kinds-max+))
    (setf (aref *sched-conc-kind-lw* kind) (max 1 late-weight)
          (aref *sched-conc-kind-mux* kind) (if (/= fd-mux-p 0) 1 0)))
  nil)

;;; ---- Execution-mode selection & heterogeneous cluster affinity ------------------------------------------

(defun sched-conc-ensure-init ()
  "Populate *SCHED-CONC-TABLE*, probe runnable host threads, and init unit wait-kind hints (zero threads spawned)."
  (when (= (ccrt-nclusters *sched-conc-table*) 0)
    (sched-conc-populate-build *sched-conc-table* *sched-conc-cl-mask-lo* *sched-conc-cl-mask-hi*)
    (sched-conc-detect-threads)
    (let ((i +sched-conc-unit-wait-base+))
      (declare (type (unsigned-byte 32) i))
      (loop
        (when (>= i +sched-conc-kinds-max+) (return))
        (setf (aref *sched-conc-kind-lw* i) 2
              (aref *sched-conc-kind-mux* i) 0)
        (setq i (1+ i)))))
  nil)

(defun sched-conc-host-threads-detected ()
  "Detected runnable host threads (1 when built without :threads-host; else HOST-SCHED-THREADS
   or *SCHED-CONC-TABLE* cores when the reference stub returns 0)."
  (if (not (build-has :threads-host))
      1
      (progn
        (sched-conc-ensure-init)
        (max 1 (if (> *sched-host-threads* 0)
                   *sched-host-threads*
                   (ccrt-total-cores *sched-conc-table*))))))

(defun sched-conc-host-threads-avail ()
  "Runnable host threads available for worker scheduling: 1 under --deterministic, non-host mode,
   or builds without :threads-host; else the detected host thread count."
  (if (or (not (sched-host-mode-p)) (/= *sched-conc-deterministic* 0))
      1
      (sched-conc-host-threads-detected)))

(defun sched-conc-units-default-p ()
  "1 when multi-threaded unit offloading is enabled by default on this host (built with :threads-host,
   not --deterministic, and >= 2 runnable host threads); 0 otherwise (inline on the main thread)."
  (if (and (build-has :threads-host)
           (= *sched-conc-deterministic* 0)
           (>= (sched-conc-host-threads-detected) 2))
      1
      0))

(defun sched-conc-unit-worker-budget ()
  "Maximum host worker threads available for scheduled units (available host threads minus 1 for the
   main thread, capped at UNIT-MAX; 0 when single-threaded or deterministic)."
  (let ((avail (sched-conc-host-threads-avail)))
    (declare (type (unsigned-byte 32) avail))
    (if (<= avail 1)
        0
        (min (1- avail) unit-max))))

(defun sched-unit-refresh-shared ()
  "Under sched_lock: recompute *UNIT-SHARED-MASK* bit W = 1 whenever any active unit U /= W maps to worker W."
  (let ((mask 0))
    (declare (type (unsigned-byte 32) mask))
    (dotimes (u unit-max)
      (when (/= (logand *unit-active* (ash 1 u)) 0)
        (let ((w (aref *unit-worker* u)))
          (declare (type (unsigned-byte 32) w))
          (when (/= w u)
            (setq mask (logior mask (ash 1 w)))))))
    (setq *unit-shared-mask* mask))
  nil)

(defun sched-unit-clear-worker (uid)
  "Under sched_lock: mark unit UID inline (clear its active bit and restore 1:1 worker slot)."
  (declare (type (unsigned-byte 32) uid))
  (when (< uid unit-max)
    (setq *unit-active* (logand *unit-active* (logxor #xFFFFFFFF (ash 1 uid))))
    (setf (aref *unit-worker* uid) (ldb (byte 8 0) uid))
    (setq *sched-unit-spawn-pending* 1)
    (sched-unit-refresh-shared))
  nil)

(defun sched-unit-assign-worker (uid base)
  "Under sched_lock: assign declared unit UID to a worker slot and return it. The slots below BASE belong to the units
   the system runs itself (DEFINE-UNIT-SLOT-BASE): each has its thread already, whatever the budget, and a unit put on
   one would stand still for each of that unit's turns. From BASE up it is the least loaded of the
   SCHED-CONC-UNIT-WORKER-BUDGET slots, UID itself when that is one of them."
  (declare (type (unsigned-byte 32) uid base))
  (let* ((end (min unit-max (+ base (max 1 (sched-conc-unit-worker-budget)))))
         (best (if (< uid end) uid base))
         (best-load 255)
         (w base))
    (declare (type (unsigned-byte 32) end best best-load w))
    (setq *unit-active* (logior *unit-active* (ash 1 uid)))
    (loop while (< w end) do
      (let ((load 0))
        (declare (type (unsigned-byte 32) load))
        (dotimes (u unit-max)
          (when (and (/= u uid)
                     (/= (logand *unit-active* (ash 1 u)) 0)
                     (= (aref *unit-worker* u) w))
            (setq load (1+ load))))
        (when (or (< load best-load)
                  (and (= load best-load) (= w uid)))
          (setq best-load load best w)))
      (setq w (1+ w)))
    (setf (aref *unit-worker* uid) (ldb (byte 8 0) best))
    (setq *sched-unit-spawn-pending* 1)
    (sched-unit-refresh-shared)
    best))

(defun sched-conc-unit-wait-kind (uid)
  "Disjoint EWMA wait-kind slot (16..31) for unit index UID, separate from guest OS wait kinds 1..15."
  (declare (type (unsigned-byte 32) uid))
  (ldb (byte 8 0) (+ +sched-conc-unit-wait-base+ (logand uid 15))))

(defun sched-conc-set-deterministic (flag)
  "Force deterministic cooperative execution (+CC-EXEC-FIBER+) when FLAG /= 0."
  (declare (type (unsigned-byte 8) flag))
  (setq *sched-conc-deterministic* (if (/= flag 0) 1 0))
  nil)

(defun sched-conc-select-exec (ntasks work-ns switches deterministic-p)
  "Resolve execution mode (+CC-EXEC-FIBER+/THREAD/HYBRID) for NTASKS guest threads/units.
   Deterministic runs always select cooperative fiber execution."
  (declare (type (unsigned-byte 32) ntasks switches deterministic-p)
           (type (unsigned-byte 64) work-ns))
  (sched-conc-ensure-init)
  (let ((det (if (or (/= deterministic-p 0) (/= *sched-conc-deterministic* 0) (not (sched-host-mode-p))) 1 0))
        (contend 0))
    (declare (type (unsigned-byte 32) det contend))
    (let ((i +sched-conc-kinds-max+))
      (declare (type (unsigned-byte 32) i))
      (loop
        (when (>= i +cc-max-slots+) (return))
        (setq contend (max contend (aref (ccrs-ewma-contend *sched-conc-state*) i))
              i (1+ i))))
    (let ((packed (cc-rt-pick-exec *sched-conc-table* (max 1 ntasks) work-ns switches contend det)))
      (declare (type (unsigned-byte 32) packed))
      (setq *sched-conc-exec-packed* packed)
      packed)))

(defun sched-conc-ema-work (prev sample)
  "Fold one measured unit turn duration SAMPLE (ns) into EWMA PREV (ns, 0 = unmeasured).
   First sample seeds directly; subsequent samples apply 7/8 old + 1/8 new overflow-safe integer EMA."
  (declare (type (unsigned-byte 64) prev sample))
  (let ((s (if (> sample 0) sample 500)))
    (declare (type (unsigned-byte 64) s))
    (if (= prev 0)
        s
        (+ (- prev (ash prev -3)) (ash s -3)))))

(defun sched-conc-observe-work (prev t0 t1)
  "Fold one measured unit turn [T0, T1] (monotonic microseconds from HOST-SCHED-USEC) into
   EWMA PREV (ns, 0 = unmeasured). Sub-microsecond turns record 500 ns (distinguishable from
   0 = unmeasured while remaining below host thread handoff cost); single-sample deltas cap at 1s."
  (declare (type (unsigned-byte 64) prev t0 t1))
  (let* ((dt-us (if (> t1 t0) (- t1 t0) 0))
         (capped-us (if (> dt-us 1000000) 1000000 dt-us))
         (sample (if (> capped-us 0) (* capped-us 1000) 500)))
    (declare (type (unsigned-byte 64) dt-us capped-us sample))
    (sched-conc-ema-work prev sample)))

(defun sched-conc-unit-want-thread-p (ntasks work-ns switches deterministic-p)
  "1 when CORE:CONCPLAN selects a host worker thread (+CC-EXEC-THREAD+ or +CC-EXEC-HYBRID+) for a
   declared machine unit; 0 when cooperative inline/fiber execution wins (1-core, threadless,
   deterministic, non-host mode, or micro-work where handoff exceeds parallelism gain).
   When WORK-NS is 0 (unmeasured before first runtime sample), derives a probe work value from the
   host's own calibrated handoff latency so multi-core hosts can start and self-time the unit
   while 1-core, threadless, and deterministic hosts stay inline."
  (declare (type (unsigned-byte 32) ntasks switches deterministic-p)
           (type (unsigned-byte 64) work-ns))
  (when (or (/= deterministic-p 0) (/= *sched-conc-deterministic* 0) (not (sched-host-mode-p)))
    (return-from sched-conc-unit-want-thread-p 0))
  (sched-conc-ensure-init)
  (let* ((eff-work (if (> work-ns 0)
                       work-ns
                       (cc-rt-sat-mul (max 1 (ccrt-handoff-ns *sched-conc-table*))
                                      (cc-rt-sat-mul (max 1 switches) 8))))
         (packed (sched-conc-select-exec (max 2 ntasks) eff-work switches 0))
         (mode (cc-rt-exec-mode packed)))
    (declare (type (unsigned-byte 64) eff-work)
             (type (unsigned-byte 32) packed mode))
    (if (= mode +cc-exec-fiber+) 0 1)))

(defun sched-conc-host-threads ()
  "the host threads of the run: one for each guest thread and unit that has one, and the run loop's"
  (let ((n 1))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i thread-max) (when (= (aref *thr-host* i) 1) (setq n (1+ n))))
    (dotimes (u unit-max) (when (= (aref *unit-host* u) 1) (setq n (1+ n))))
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
            end (1+ end)))
    (if (or (< cores need) (and (= first 0) (= end nc))) first end)))

(defun sched-conc-pin-masks (role)
  "Under sched_lock: compute (values lo hi) CPU affinity masks for ROLE (+CC-ROLE-*+), or (values 0 0)
   when pinning is inactive (non-host mode, affinity disabled, or single cluster)."
  (declare (type (unsigned-byte 32) role))
  (if (and (sched-host-mode-p)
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
                i (1+ i)))
        (values lo hi))
      (values 0 0)))

(defun sched-conc-pin-thread (role)
  "Host mode: keep the calling host thread on the clusters for ROLE (+CC-ROLE-*+), the solver's and the next
   slower ones until the run's host threads have a core each (SCHED-CONC-ROLE-END): N busy threads never share
   fewer than N cores while the CPU has others free. Nothing where the host has no affinity or one cluster."
  (declare (type (unsigned-byte 32) role))
  (multiple-value-bind (lo hi) (sched-conc-pin-masks role)
    (declare (type (unsigned-byte 64) lo hi))
    (when (and (or (/= lo 0) (/= hi 0))
               (= (host-sched-affinity lo hi) 0))
      (setq *sched-conc-pinned* (+ *sched-conc-pinned* 1))))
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

(defun sched-conc-use-ntsync-multi-p (kind nobj)
  "1 when a multi-object syncpoint wait (NOBJ > 1) of wait KIND should use /dev/ntsync in a build
   with :sync-ntsync: compares the two measured real wakes (handoff in *sched-conc-table* vs
   *sched-conc-ntsync-wait-ns* / *sched-conc-ntsync-p99-ns*, each weighted by KIND's latency
   weight and tail p99). Single-object waits (NOBJ <= 1) and fd-mux kinds always return 0."
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 32) nobj) (ignorable kind nobj))
  (cond
    ((not (build-has :sync-ntsync)) 0)
    ((or (<= nobj 1)
         (= *sched-conc-ntsync-wait-ns* 0)
         (>= (ccrt-handoff-ns *sched-conc-table*) 100000000)
         (= (host-ntsync-avail) 0))
      0)
    (t
      (let* ((lw (if (and (> kind 0) (< kind +sched-conc-kinds-max+)) (aref *sched-conc-kind-lw* kind) 1))
             (mux (if (and (> kind 0) (< kind +sched-conc-kinds-max+)) (aref *sched-conc-kind-mux* kind) 0)))
        (declare (type (unsigned-byte 32) lw mux))
        (if (/= mux 0)
            0
            (let* ((nt-w *sched-conc-ntsync-wait-ns*)
                   (nt-p *sched-conc-ntsync-p99-ns*)
                   (fx-w (ccrt-handoff-ns *sched-conc-table*))
                   (fx-p (ccrt-handoff-p99-ns *sched-conc-table*))
                   (c-nt (cc-rt-sat-add nt-w (cc-rt-sat-mul lw (cc-rt-sat-add (floor nt-w 2) (floor nt-p 8)))))
                   (c-fx (cc-rt-sat-add fx-w (cc-rt-sat-mul lw (cc-rt-sat-add (floor fx-w 2) (floor fx-p 8))))))
              (declare (type (unsigned-byte 64) nt-w nt-p fx-w fx-p c-nt c-fx))
              (if (< c-nt c-fx) 1 0)))))))

;;; ---- Adaptive weak-CAS vs strong-futex lock-strategy control (machine lock held) ------------------------

(defun sched-conc-lock-slot (slot)
  "Map guest thread SLOT into the lock-observation slice (32..63) of *SCHED-CONC-STATE*,
   keeping lock EWMA/sample slots disjoint from syncpoint wait kinds (0..31)."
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

(defun sched-notice-clear (slot)
  "clear SLOT's pending one-turn grant (under sched_lock: when blocking, exiting, initializing, or done)"
  (declare (type (unsigned-byte 32) slot))
  (when (/= (aref *sched-notice-grant* slot) 0)
    (setf (aref *sched-notice-grant* slot) 0)
    (when (> *sched-notice-count* 0)
      (setq *sched-notice-count* (- *sched-notice-count* 1)))
    (when (= *sched-notice-count* 0)
      (setq *sched-notice-defer-until* 0)   ; the waiting handler keeps its deadline
      (when (sched-host-mode-p)
        (sched-lock-signal thread-max))))
  nil)

(defun sched-notice-begin-turn (slot)
  "under sched_lock before SLOT leaves the lock for an unlocked turn: mark any active
   notice grant as started and return its pre-turn value (0 if no grant was active)."
  (declare (type (unsigned-byte 32) slot))
  (let ((g (aref *sched-notice-grant* slot)))
    (declare (type (unsigned-byte 64) g))
    (when (/= g 0)
      (setf (aref *sched-notice-grant* slot) (logior g +sched-notice-started+)))
    g))

(defun sched-notice-on-block (slot deadline)
  "under sched_lock when SLOT blocks until DEADLINE: clear its notice grant if it already
   started a post-notice turn or if DEADLINE is absent / beyond the active deferral cap.
   Otherwise preserve the unstarted grant so a short sleep at the tail of a pre-notice turn
   keeps its one-turn grant when it wakes."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) deadline))
  (let ((g (aref *sched-notice-grant* slot)))
    (declare (type (unsigned-byte 64) g))
    (when (/= g 0)
      (if (or (/= (logand g +sched-notice-started+) 0)
              (= *sched-notice-defer-until* 0)
              (= deadline no-deadline)
              (> deadline *sched-notice-defer-until*))
          (sched-notice-clear slot)
          (setf (aref *sched-notice-grant* slot)
                (logior (logand g #xFF00000000000000)
                        (logand deadline +sched-notice-deadline-mask+))))))
  nil)

(defun sched-notice-consume (slot ran)
  "under sched_lock: charge RAN guest instructions against SLOT's pending one-turn grant;
   clears the slot and wakes the run loop once all granted threads finish"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) ran))
  (let ((g (aref *sched-notice-grant* slot)))
    (declare (type (unsigned-byte 64) g))
    (when (/= g 0)
      (let ((left (ash g -56)))
        (declare (type (unsigned-byte 64) left))
        (if (>= ran left)
            (sched-notice-clear slot)
            (setf (aref *sched-notice-grant* slot)
                  (logior (ash (- left ran) 56) (logand g #x00FFFFFFFFFFFFFF)))))))
  nil)

(defun sched-notice-quantum (slot default)
  "cap SLOT's unlocked turn to its remaining notice-grant instruction budget while a periodic handler is deferred"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) default))
  (let ((g (aref *sched-notice-grant* slot)))
    (declare (type (unsigned-byte 64) g))
    (if (or (= g 0) (= *sched-notice-defer-until* 0))
        default
        (min default (max 1 (ash g -56))))))
