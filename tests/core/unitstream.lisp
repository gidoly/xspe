;;;; unitstream.lisp - :STREAM units (DEFUNIT :body ...), CORE:CONCPLAN integration, and LV2 Cell PPE topology.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. :STREAM DEFUNIT declaration, metadata accessors, and UNIT-CONC-TASKS / UNIT-CONC-SYNCS derivation.
;;;;   2. LV2 (Cell PPE 2-SMT, ppc64) hostisa profile registration via HOSTISA-REGISTER-CONC-HOST and
;;;;      CONCPLAN-SOLVE / CONCPLAN-VERIFY across desktop, LV2 2-SMT, 1-core, DOS, and --deterministic hosts.
;;;;   3. DEFINE-UNIT-STREAM + DEFINE-UNIT-RUNS execution with mocked host threads: in-order batching,
;;;;      ring wrap-around, :LEAVES delivery at syncpoint, UNITS-REST drain, and deterministic / 1-core /
;;;;      non-host inline fallback via SCHED-CONC-UNIT-WANT-THREAD-P.

(in-package :core)

(defun us-assert (cond msg &rest args)
  (unless cond
    (error "unitstream test failed: ~?" msg args)))

(defparameter *gfx-hash* 0)
(defparameter *gfx-count* 0)
(defparameter *gfx-irqs* 0)
(defparameter *gfx-self-syncs* 0)
(defparameter *gfx-leaf-chain* nil)
(defparameter *interleave-push* nil)
(defparameter *clobber-thr-cur* nil)
(defparameter *irq-unlocked-seen* 0)
(defparameter *body-unlocked-seen* 0)
(defparameter *body-main-unlocked-seen* 0)
(defparameter *gfx-tags* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *trace* nil)
(defparameter *aud-sum* 0)
(defparameter *self* sched:thread-max)

(defunit gfx-stream
  :body gfx-item :items 16 :batch 4 :arity 2
  :role :compute :work-ns 120000 :switches 1
  :reads (vram) :writes (fb) :pass-op :gfx-raster
  :syncs ((vram-read :wait-ns 15000 :late-weight 3))
  :leaves ((gfx-tag :last ((slot 4) val) (setf (aref *gfx-tags* slot) val))
           (gfx-irq :once ()
             (progn
               (incf *gfx-irqs*)
               (setq *irq-unlocked-seen* sched::*sched-unlocked*)
               (when *clobber-thr-cur* (setq sched:*thr-current* 99))
               (push :irq *trace*)
               (when *gfx-leaf-chain*
                 (let ((mode *gfx-leaf-chain*))
                   (setq *gfx-leaf-chain* nil)
                   (gfx-stream-push 50 1)
                   (when (eq mode :sync) (gfx-stream-sync))
                   (when (eq mode :sync-leaf)
                     (gfx-stream-push 7 1)
                     (gfx-stream-sync))))))))

(defunit aud-stream
  :body aud-item :items 8 :batch 4 :arity 1
  :role :io-wait :work-ns 60000 :switches 1
  :writes (pcm)
  :syncs ((frame-mix :wait-ns 8000 :late-weight 2)))

(sched:define-unit-stream gfx-stream)
(sched:define-unit-stream aud-stream)

(defun gfx-item (a0 a1)
  (declare (type (unsigned-byte 64) a0 a1))
  (cond
    ((= a1 #xDEAD)
     ;; Re-entrant self-sync from worker thread must be a safe no-op (no self-deadlock)
     (gfx-stream-sync)
     (units-rest)
     (incf *gfx-self-syncs*))
    ((= a1 #xBAD1)
     ;; Re-entrant self-push from worker thread must report an error and stop instead of deadlocking
     (gfx-stream-push 99 0))
    ((= a1 #x7A60)
     ;; Tag leaf item: stages :last (slot 0 = low byte of a0) + :once irq
     (setq *gfx-count* (+ *gfx-count* 1))
     (gfx-tag 0 (logand a0 #xFF))
     (gfx-irq))
    (t
     (setq *body-unlocked-seen* sched::*sched-unlocked*
           *body-main-unlocked-seen* sched::*sched-main-unlocked*)
     (when *clobber-thr-cur* (setq sched:*thr-current* 98))
     (setq *gfx-hash* (wrap 64 (+ (* *gfx-hash* 131) (logxor a0 (* a1 17)) 1))
           *gfx-count* (+ *gfx-count* 1))
     (when (= (logand a0 7) 7) (gfx-irq))))
  nil)

(defun aud-item (a0)
  (declare (type (unsigned-byte 64) a0))
  (setq *aud-sum* (wrap 64 (+ *aud-sum* a0)))
  nil)

(sched:define-unit-runs)

;; ---- 1. Unit metadata & concplan task/sync derivation ----
(us-assert (eq (unit-kind 'gfx-stream) :stream) "gfx-stream kind")
(us-assert (eq (unit-kind 'aud-stream) :stream) "aud-stream kind")
(us-assert (equal (units-stream) '(gfx-stream aud-stream)) "units-stream order")
(us-assert (equal (units-scheduled) '(gfx-stream aud-stream)) "units-scheduled order")
(us-assert (= (unit-role-code 'gfx-stream) +cc-role-compute+) "gfx-stream role code")
(us-assert (= (unit-role-code 'aud-stream) +cc-role-io-wait+) "aud-stream role code")
(us-assert (eq (unit-get 'gfx-stream :pass-op) :gfx-raster) "gfx-stream pass-op")
(us-assert (= (sched:os-unit-role 0) +cc-role-compute+) "os-unit-role 0")
(us-assert (= (sched:os-unit-role 1) +cc-role-io-wait+) "os-unit-role 1")
(us-assert (= (sched:sched-conc-unit-wait-kind 0) 16) "unit 0 wait kind must be disjoint from guest 1..15")
(us-assert (= (sched:sched-conc-unit-wait-kind 1) 17) "unit 1 wait kind must be disjoint from unit 0")
(us-assert (>= (sched:sched-conc-lock-slot 0) 32) "lock slots must start at +sched-conc-kinds-max+ (32)")

;; ---- 2. Hostisa LV2 Cell PPE 1c x 2-SMT + concplan-verify across hosts ----
(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :us-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :us-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :us-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :us-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  ;; LV2 inherits its fixed Cell PPE 1c x 2-SMT cluster and :affinity nil from src/hostisa/platform/lv2.lisp
  (isel::hostisa-register-conc-host :us-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((lv2h (concplan-host :us-lv2))
       (lv2cl (cdr (first (getf lv2h :clusters)))))
  (us-assert (= (getf lv2h :total-cores) 1) "lv2 exposes 1 physical PPE core (CTIL_ONE_THREAD)")
  (us-assert (= (getf lv2cl :smt) 2) "lv2 PPE is 2-way SMT")
  (us-assert (= (getf lv2cl :l3-kib) 0) "lv2 PPE has no L3 cache")
  (us-assert (null (getf lv2h :affinity)) "lv2 should have affinity=nil")
  (us-assert (= (getf lv2h :handoff-ns) 1000000000) "lv2 handoff-ns=1000000000 under CTIL_ONE_THREAD")
  (us-assert (= (getf lv2h :kernel-wait-ns) 6000) "lv2 kernel-wait-ns=6000")
  (us-assert (= (getf lv2h :fiber-switch-ns) 12) "ppc64 fiber-switch-ns=12"))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :us-desktop tasks syncs))
       (p-2c   (concplan-solve :us-2core tasks syncs))
       (p-lv2  (concplan-solve :us-lv2 tasks syncs))
       (p-det  (concplan-solve :us-desktop tasks syncs :deterministic-p t))
       (p-1c   (concplan-solve :us-1core tasks syncs))
       (p-dos  (concplan-solve :us-dos tasks syncs)))
  (us-assert (= (length tasks) 3) "1 main + 2 stream tasks")
  (us-assert (= (length syncs) 2) "2 declared syncpoints")
  (us-assert (eq (car (concplan-verify :us-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (us-assert (eq (car (concplan-verify :us-2core tasks syncs p-2c)) :ok) "verify 2-core")
  (us-assert (eq (car (concplan-verify :us-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (us-assert (eq (car (concplan-verify :us-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (us-assert (eq (car (concplan-verify :us-1core tasks syncs p-1c)) :ok) "verify 1-core")
  (us-assert (eq (car (concplan-verify :us-dos tasks syncs p-dos)) :ok) "verify dos")
  (us-assert (not (eq (getf p-desk :execution) :fiber)) "desktop should run off-thread")
  (us-assert (and (eq (getf p-2c :execution) :hybrid) (<= (getf p-2c :workers) 2)) "2-core picks hybrid <=2w")
  (us-assert (eq (getf p-lv2 :execution) :fiber) "lv2 1 physical core stays :fiber under CTIL_ONE_THREAD")
  (us-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det forces fiber+none")
  (us-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1-core forces fiber+none")
  (us-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos forces fiber+none")
  (format t "concplan: desktop=~S 2core=~S(~Dw) lv2=~S det=~S 1core=~S dos=~S~%"
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-lv2 :execution) (getf p-det :execution) (getf p-1c :execution) (getf p-dos :execution)))

;; ---- 3. Mocked host-thread runtime for :STREAM units ----
(declaim (notinline sched:host-sched-self sched::host-sched-start sched:host-sched-wait))
(defun sched:host-sched-self () *self*)
(defun sched::host-sched-start (who) (declare (ignore who)) 0)

(defun pump-one-batch ()
  (dotimes (u 2)
    (when (sched:os-unit-ready-p u)
      (sched:os-unit-begin u)
      (setq *self* (sched:unit-who u))
      (let ((n (sched:os-unit-run u 0)))
        (setq *self* sched:thread-max)
        (sched:os-unit-end u n))
      (return t))))

(defun sched:host-sched-wait (who usec)
  (declare (ignore usec))
  (when *clobber-thr-cur* (setq sched:*thr-current* 97))
  (cond
    (*interleave-push*
     ;; Simulate another thread finishing its take and pushing a new item while caller waited on *taking*
     (setq *interleave-push* nil
           *gfx-stream-taking* 0)
     (let ((*self* 3))
       (gfx-stream-push 60 2)))
    ((pump-one-batch) t)
    (t (error "~D waits for nobody" who))))

(defun reference-hash (n)
  (let ((h 0))
    (dotimes (i n h)
      (setq h (wrap 64 (+ (* h 131) (logxor i (* (+ i 3) 17)) 1))))))

(let ((expected (reference-hash 20)))
  ;; (3a) Multi-core host mode -> concplan enables worker threads
  (setq sched:*sched-host* 1)
  (sched:sched-conc-reset)
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0 *aud-sum* 0)
  (gfx-stream-stream-reset) (aud-stream-stream-reset)
  (gfx-stream-thread-start) (aud-stream-thread-start)
  (us-assert (= *gfx-stream-thread* 1) "multi-core gfx threaded")
  (us-assert (= *aud-stream-thread* 1) "multi-core aud threaded")
  (dotimes (i 20)
    (gfx-stream-push i (+ i 3))
    (aud-stream-push (+ i 1)))
  (gfx-stream-sync)
  (units-rest)
  (us-assert (= *gfx-hash* expected) "threaded gfx hash mismatch")
  (us-assert (= *gfx-count* 20) "threaded gfx count")
  (us-assert (= *gfx-stream-submitted* 20) "threaded gfx submitted")
  (us-assert (= *gfx-stream-completed* 20) "threaded gfx completed")
  (us-assert (= *gfx-stream-syncs* 1) "threaded gfx syncs")
  (us-assert (>= *gfx-irqs* 1) "threaded gfx :leaves delivered")
  (us-assert (= *aud-sum* 210) "threaded aud sum via units-rest")
  (format t "threaded: hash=~X count=~D irqs>=1=~A aud=~D~%" *gfx-hash* *gfx-count* (>= *gfx-irqs* 1) *aud-sum*)

  ;; (3a-2) Fast-worker vs slow-worker :LEAVES order determinism (never drained during push; only at sync)
  (flet ((run-speed (fast-p)
           (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0 *trace* nil)
           (gfx-stream-stream-reset)
           (dotimes (i 20)
             (gfx-stream-push i (+ i 3))
             (push (list :push i) *trace*)
             (when fast-p (pump-one-batch)))
           (us-assert (= *gfx-irqs* 0) "leaves must NOT fire during push (fast=~A)" fast-p)
           (gfx-stream-sync)
           (push :sync *trace*)
           (us-assert (= *gfx-irqs* 1) "leaves must fire once at sync (fast=~A)" fast-p)
           (reverse *trace*)))
    (let ((tr-fast (run-speed t))
          (tr-slow (run-speed nil)))
      (us-assert (equal tr-fast tr-slow) "fast vs slow worker guest effect trace must match")
      (format t "leaves-order: fast==slow=~A len=~D~%" (equal tr-fast tr-slow) (length tr-fast))))

  ;; (3a-3) Self-sync from inside :BODY on worker thread is a no-op (zero deadlock),
  ;;        and self-push from inside :BODY reports an error and stops with sched-stop-exception
  (setq *gfx-self-syncs* 0 sched:*sched-stop* sched:sched-stop-running)
  (gfx-stream-push 1 #xDEAD)
  (gfx-stream-sync)
  (us-assert (= *gfx-self-syncs* 1) "self-sync on worker thread must complete without deadlock")
  (us-assert (= sched:*sched-stop* sched:sched-stop-running) "self-sync leaves run healthy")
  (gfx-stream-push 2 #xBAD1)
  (gfx-stream-sync)
  (us-assert (= sched:*sched-stop* sched:sched-stop-exception) "self-push must stop with exception")
  (setq sched:*sched-stop* sched:sched-stop-running)
  (format t "reentrant: self-sync=~D self-push-stopped=T~%" *gfx-self-syncs*)

  ;; (3a-4) Parked worker (*sched-stop* /= sched-stop-running): sync drains queued items inline without deadlock
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0)
  (gfx-stream-stream-reset)
  (dotimes (i 5) (gfx-stream-push i (+ i 3)))
  (setq sched:*sched-stop* sched:sched-stop-exit)
  (dotimes (i 15) (gfx-stream-push (+ i 5) (+ i 8)))
  (gfx-stream-sync)
  (us-assert (= *gfx-hash* expected) "stopped-worker inline drain hash mismatch")
  (us-assert (= *gfx-count* 20) "stopped-worker inline drain count")
  (setq sched:*sched-stop* sched:sched-stop-running)
  (format t "stopped-drain: hash=~X count=~D~%" *gfx-hash* *gfx-count*)

  ;; (3a-5) Leaf that pushes a follow-up item and calls NAME-SYNC (Issue #5124 #1)
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0 *trace* nil *gfx-leaf-chain* :sync)
  (gfx-stream-stream-reset)
  (gfx-stream-push 7 1)
  (gfx-stream-sync)
  (us-assert (= *gfx-count* 2) "leaf push+sync must run both items")
  (us-assert (= *gfx-irqs* 1) "leaf push+sync irq count")
  (us-assert (= *gfx-stream-taking* 0) "leaf push+sync taking cleared")
  (us-assert (= *gfx-stream-in-flight* 0) "leaf push+sync in-flight cleared")
  (us-assert (= *gfx-stream-q-count* 0) "leaf push+sync queue empty")

  ;; Leaf pushes two items (second also triggers :leaves) and syncs -> outer drain loop delivers nested leaf
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0 *trace* nil *gfx-leaf-chain* :sync-leaf)
  (gfx-stream-stream-reset)
  (gfx-stream-push 7 1)
  (gfx-stream-sync)
  (us-assert (= *gfx-count* 3) "leaf push+sync-leaf must run all 3 items")
  (us-assert (= *gfx-irqs* 2) "leaf push+sync-leaf must deliver nested leaf")
  (us-assert (= *gfx-stream-taking* 0) "leaf push+sync-leaf taking cleared")
  (us-assert (= *gfx-stream-in-flight* 0) "leaf push+sync-leaf in-flight cleared")
  (us-assert (= *gfx-stream-q-count* 0) "leaf push+sync-leaf queue empty")

  ;; Leaf pushes without syncing -> outer sync must keep in-flight=1 so next sync drains it
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0 *trace* nil *gfx-leaf-chain* :push-only)
  (gfx-stream-stream-reset)
  (gfx-stream-push 7 1)
  (gfx-stream-sync)
  (us-assert (= *gfx-count* 1) "leaf push-only defers follow-up item")
  (us-assert (= *gfx-stream-taking* 0) "leaf push-only taking cleared")
  (us-assert (= *gfx-stream-q-count* 1) "leaf push-only leaves queued item")
  (us-assert (= *gfx-stream-in-flight* 1) "leaf push-only keeps in-flight=1")
  (gfx-stream-sync)
  (us-assert (= *gfx-count* 2) "follow-up sync drains leaf-pushed item")
  (us-assert (= *gfx-stream-in-flight* 0) "follow-up sync clears in-flight")
  (format t "leaf-reentrant: sync=2 sync-leaf=3/2 push-only=1->2~%")

  ;; (3a-6) Interleaved push while waiting on another thread's *taking* must not clear in-flight with count=1 (Issue #5124 #2)
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0 *trace* nil)
  (gfx-stream-stream-reset)
  (setq *gfx-stream-in-flight* 1
        *gfx-stream-taking* 4
        *interleave-push* t)
  (gfx-stream-sync)
  (us-assert (= *gfx-count* 1) "interleaved push must be drained before sync returns")
  (us-assert (= *gfx-stream-q-count* 0) "interleaved push queue empty")
  (us-assert (= *gfx-stream-taking* 0) "interleaved push taking cleared")
  (us-assert (= *gfx-stream-in-flight* 0) "interleaved push in-flight cleared")
  (format t "taking-interleave: drained=~D in-flight=~D~%" *gfx-count* *gfx-stream-in-flight*)

  ;; (3a-7) Partial worker completion + stopped inline drain preserves :last/:once order & never fires leaves in push (Phee #2)
  (setq *gfx-count* 0 *gfx-irqs* 0 *trace* nil)
  (setf (aref *gfx-tags* 0) 0)
  (gfx-stream-stream-reset)
  (dotimes (i 5) (gfx-stream-push 1 #x7A60))
  ;; Let worker run the first batch (4 items -> done[0]=1, irq=1), leaving 1 item queued
  (pump-one-batch)
  (us-assert (= *gfx-count* 4) "partial worker ran first batch")
  (us-assert (= *gfx-irqs* 0) "partial worker leaves stay staged")
  ;; Stop worker, push a newer item (tag=2) while stopped -> must NOT fire leaves during push
  (setq sched:*sched-stop* sched:sched-stop-exit)
  (gfx-stream-push 2 #x7A60)
  (us-assert (= *gfx-count* 6) "stopped push drained queued + self inline")
  (us-assert (= *gfx-irqs* 0) "stopped push must NOT fire :leaves before sync")
  (us-assert (= (aref *gfx-tags* 0) 0) "stopped push must NOT fire :last before sync")
  (gfx-stream-sync)
  (us-assert (= (aref *gfx-tags* 0) 2) "stopped inline drain must preserve newer :last value (2, not 1)")
  (us-assert (= *gfx-irqs* 1) "stopped inline drain must not double-fire :once")
  (us-assert (= *gfx-stream-in-flight* 0) "stopped drain clears in-flight")
  (setq sched:*sched-stop* sched:sched-stop-running)
  (format t "stopped-leaves-order: tag=~D irqs=~D~%" (aref *gfx-tags* 0) *gfx-irqs*)

  ;; (3a-8) Guest host thread (< thread-max) waiting in unit-wait-form drops/restores *sched-unlocked* cleanly (Phee #5)
  (setq *gfx-count* 0 *gfx-irqs* 0 sched::*sched-unlocked* 1)
  (gfx-stream-stream-reset)
  (let ((*self* 1))
    (gfx-stream-push 10 1)
    (gfx-stream-sync))
  (us-assert (= *gfx-count* 1) "guest host thread sync drained item")
  (us-assert (= sched::*sched-unlocked* 1) "guest host thread restored *sched-unlocked*")
  (setq sched::*sched-unlocked* 0)
  (format t "guest-wait: count=~D unlocked=1~%" *gfx-count*)

  ;; (3a-9) Locked-caller forms (Issue #5135): push/sync/rest with sched_lock held track *sched-unlocked*
  ;;        around unlocked :BODY/:LEAVES, preserve *thr-current* even when callbacks/waits clobber it,
  ;;        and cover parked-worker drain + 1-core inline + main-thread *sched-main-unlocked* tracking.
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0 sched::*sched-unlocked* 3 sched::*sched-main-unlocked* 0
        sched:*thr-current* 7 *clobber-thr-cur* t *irq-unlocked-seen* 0)
  (gfx-stream-stream-reset)
  (let ((*self* 7)
        (h20 0))
    (dotimes (i 20)
      (gfx-stream-push-locked i (+ i 3)))
    (us-assert (= *gfx-irqs* 0) "locked push must not deliver :leaves")
    (us-assert (= sched::*sched-unlocked* 3) "locked push must not corrupt *sched-unlocked*")
    (us-assert (= sched:*thr-current* 7) "locked push must restore *thr-current* after wait clobber")
    (gfx-stream-sync-locked)
    (setq h20 *gfx-hash*)
    (us-assert (= h20 expected) "locked sync gfx hash mismatch")
    (us-assert (= *gfx-count* 20) "locked sync gfx count")
    (us-assert (= *gfx-irqs* 1) "locked sync delivered :leaves once")
    (us-assert (= *irq-unlocked-seen* 4) "locked sync must increment *sched-unlocked* during :leaves")
    (us-assert (= sched::*sched-unlocked* 3) "locked sync must restore *sched-unlocked*")
    (us-assert (= sched:*thr-current* 7) "locked sync must restore *thr-current* after :leaves clobber")
    (gfx-stream-push-locked 1 1)
    (gfx-stream-thread-rest-locked)
    (us-assert (= *gfx-count* 21) "locked rest drained item")
    (us-assert (= sched::*sched-unlocked* 3) "locked rest preserved *sched-unlocked*")
    (us-assert (= sched:*thr-current* 7) "locked rest preserved *thr-current*")
    ;; Parked-worker locked drain on main thread (thread-max) must track *sched-main-unlocked* cleanly
    (let ((*self* sched:thread-max))
      (setq sched:*sched-stop* sched:sched-stop-exit *body-unlocked-seen* 0 *body-main-unlocked-seen* 0)
      (gfx-stream-push-locked 2 2)
      (us-assert (= *body-unlocked-seen* 4) "parked locked push increments *sched-unlocked*")
      (us-assert (= *body-main-unlocked-seen* 1) "main-thread parked locked push increments *sched-main-unlocked*")
      (us-assert (= sched::*sched-main-unlocked* 0) "main-thread *sched-main-unlocked* restored")
      (us-assert (= sched:*thr-current* 7) "parked locked push restores *thr-current*")
      (setq sched:*sched-stop* sched:sched-stop-running))
    ;; 1-core inline locked push (*gfx-stream-thread* = 0, *sched-host* = 1)
    (let ((saved-t *gfx-stream-thread*))
      (setq *gfx-stream-thread* 0 *body-unlocked-seen* 0)
      (gfx-stream-push-locked 3 3)
      (us-assert (= *body-unlocked-seen* 4) "inline locked push increments *sched-unlocked*")
      (us-assert (= sched::*sched-unlocked* 3) "inline locked push restores *sched-unlocked*")
      (us-assert (= sched:*thr-current* 7) "inline locked push restores *thr-current*")
      (setq *gfx-stream-thread* saved-t))
    (setq *clobber-thr-cur* nil sched::*sched-unlocked* 0 sched::*sched-main-unlocked* 0 sched:*thr-current* 0)
    (format t "locked-caller: hash=~X count=~D unlocked=3 cur=7~%" h20 21))

  ;; (3b) --deterministic with host=1 -> concplan forces inline, AND sched-conc-reset preserves it
  (sched:sched-conc-set-deterministic 1)
  (sched:sched-conc-reset)
  (us-assert (= sched:*sched-conc-deterministic* 1) "sched-conc-reset must preserve deterministic flag")
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0)
  (gfx-stream-stream-reset)
  (gfx-stream-thread-start)
  (us-assert (= *gfx-stream-thread* 0) "deterministic must stay inline")
  (dotimes (i 20) (gfx-stream-push i (+ i 3)))
  (gfx-stream-sync)
  (us-assert (= *gfx-hash* expected) "deterministic gfx hash mismatch")
  (us-assert (= *gfx-stream-syncs* 0) "deterministic inline does zero sync waits")
  (format t "deterministic: thread=~D hash=~X syncs=~D~%" *gfx-stream-thread* *gfx-hash* *gfx-stream-syncs*)

  ;; (3c) 1-core host -> concplan forces inline (thread=0)
  (sched:sched-conc-set-deterministic 0)
  (sched:sched-conc-reset)
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) 1)
  (sched:sched-conc-set-cluster 0 0 1 3200 1 0)
  (setq *gfx-hash* 0 *gfx-count* 0 *gfx-irqs* 0)
  (gfx-stream-stream-reset)
  (gfx-stream-thread-start)
  (us-assert (= *gfx-stream-thread* 0) "1-core must stay inline")
  (dotimes (i 20) (gfx-stream-push i (+ i 3)))
  (gfx-stream-sync)
  (us-assert (= *gfx-hash* expected) "1-core gfx hash mismatch")
  (format t "one-core: thread=~D hash=~X~%" *gfx-stream-thread* *gfx-hash*)

  ;; (3d) Non-host mode (host=0) -> inline (thread=0)
  (setq sched:*sched-host* 0)
  (sched:sched-conc-reset)
  (setq *gfx-hash* 0 *gfx-count* 0)
  (gfx-stream-stream-reset)
  (gfx-stream-thread-start)
  (us-assert (= *gfx-stream-thread* 0) "non-host must stay inline")
  (dotimes (i 20) (gfx-stream-push i (+ i 3)))
  (gfx-stream-sync)
  (us-assert (= *gfx-hash* expected) "non-host gfx hash mismatch")
  (format t "non-host: thread=~D hash=~X~%" *gfx-stream-thread* *gfx-hash*)

  ;; (3e) Runtime self-timing (Issue #5288): unmeasured=0 -> measured EMA -> concplan feedback
  (us-assert (= (sched:sched-conc-observe-work 0 100 150) 50000) "first sample seeds directly (50 us)")
  (us-assert (= (sched:sched-conc-observe-work 0 100 100) 500) "sub-us sample records 500 ns")
  (us-assert (= (sched:sched-conc-observe-work 50000 100 110) 45000) "7/8 old + 1/8 new EMA")
  (us-assert (= (sched:sched-conc-observe-work 0 0 5000000) 1000000000) "single-sample delta caps at 1s")
  (us-assert (= (sched:sched-conc-ema-work #xFFFFFFFFFFFFFFFF #xFFFFFFFFFFFFFFFF) #xFFFFFFFFFFFFFFFF)
             "u64-max EMA must not overflow")
  ;; Starts unmeasured (0) after reset, updates after inline push on :threads-host builds
  (gfx-stream-stream-reset)
  (us-assert (= *gfx-stream-work-ns* 0) "stream reset clears measured work-ns")
  (us-assert (= *gfx-stream-work-samples* 0) "stream reset clears sample count")
  (gfx-stream-push 1 2)
  (when (member :threads-host (core::build-features))
    (us-assert (> *gfx-stream-work-ns* 0) "inline push records measured work-ns")
    (us-assert (= *gfx-stream-work-samples* 1) "inline push increments sample count"))
  ;; Multi-core host: unmeasured (0) probes threaded; measured micro-work (500 ns) selects inline;
  ;; measured heavy work (100000 ns) selects threaded
  (setq sched:*sched-host* 1)
  (sched:sched-conc-set-deterministic 0)
  (sched:sched-conc-reset)
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) 4)
  (sched:sched-conc-set-cluster 0 0 4 4000 15 0)
  (us-assert (= (sched:sched-conc-unit-want-thread-p 3 0 1 0) 1) "unmeasured probes threaded on 4-core")
  (us-assert (= (sched:sched-conc-unit-want-thread-p 3 500 1 0) 0) "500 ns micro-work stays inline on 4-core")
  (us-assert (= (sched:sched-conc-unit-want-thread-p 3 100000 1 0) 1) "100 us work runs off-thread on 4-core")
  (gfx-stream-stream-reset)
  (setq *gfx-stream-work-ns* 500)
  (gfx-stream-thread-start)
  (us-assert (= *gfx-stream-thread* 0) "measured 500 ns work-ns keeps gfx-stream inline")
  (setq *gfx-stream-work-ns* 100000)
  (gfx-stream-thread-start)
  (us-assert (= *gfx-stream-thread* 1) "measured 100 us work-ns starts gfx-stream worker")
  (gfx-stream-stream-reset)
  (us-assert (= *gfx-stream-work-ns* 0) "reset clears work-ns before threaded run")
  (gfx-stream-push 10 20)
  (gfx-stream-sync)
  (us-assert (> *gfx-stream-work-ns* 0) "threaded worker batch records measured work-ns")
  (us-assert (>= *gfx-stream-work-samples* 1) "threaded worker batch increments sample count"))

(format t "core_unitstream: PASS~%")
