;;;; host.lisp - the host mode: each guest thread on a host thread, one machine lock.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In a run on host threads (sched-host-mode-p) the guest threads run their guest code
;;;; in parallel, each on a host thread (host-sched-start). One machine lock
;;;; (host-sched-lock) guards the kernel and HLE state, this machinery's
;;;; table included:
;;;;
;;;;   * A thread holds the lock while it runs a call (os-call), and sets
;;;;     *THR-CURRENT* to its slot when it takes it: the system's calls read
;;;;     the calling thread from there, as in the deterministic mode.
;;;;   * It lets the lock go while it runs guest code (os-step), up to
;;;;     *SCHED-QUANTUM* instructions, then takes it again to count them and
;;;;     to see whether the run goes on.
;;;;   * A call that must wait blocks with sched-block (the futex form,
;;;;     wait.lisp); when it returns, the thread sees itself waiting and
;;;;     sleeps on its host thread (host-sched-wait), which lets the lock go.
;;;;     sched-wake signals it.
;;;;   * The guest's own atomics (exclusives, reservations) do not take the
;;;;     lock: each ISA's are host compare-and-swaps in this mode (the
;;;;     a64-cas and ppc-cas switches, core's cas-mem), and the reservation
;;;;     stores of a 128-byte line take its stripe (core's line-locked), with
;;;;     the SPU's putllc (spu-cas). A plain store of another thread takes no
;;;;     stripe: it can still fall between a putllc's compare and its copy.
;;;;
;;;;   * Where the build weakens the machine lock (the weak-locks switch,
;;;;     src/core/lock.lisp: an hle build), a call that has a path needing no
;;;;     lock runs before the thread takes it (sched-host-weak,
;;;;     sched-host-weak-one, os-call-weak): the uncontended lock of a guest
;;;;     mutex, as on the console, where it does not enter the kernel. The
;;;;     call takes the lock itself where it reaches a STRONGLY
;;;;     (sched-strengthen), and the thread then goes on as after any call.
;;;;
;;;; The units (table.lisp, the PS3's SPUs) run each on a host thread too
;;;; (sched-host-unit), as the guest threads do: their code without the
;;;; lock, what they do around it (their calls to the system, the state they
;;;; share with it) with the lock, in os-unit-begin and os-unit-end. A unit
;;;; with nothing to run sleeps on its own wake (sched-unit-wake), and for an
;;;; event of time no longer than os-unit-recheck says.
;;;;
;;;; The run loop (sched-loop-host, on the binary's main thread) starts a
;;;; host thread for each ready thread and unit that has none, runs the
;;;; platform (os-tick), ends the waits whose deadline passed (sched-expire)
;;;; and sleeps until the next deadline. Priorities and core masks do not
;;;; choose who runs: the host's scheduler does. When the loop stops (a
;;;; limit, a fault, the end), each thread stops at its next turn of the
;;;; lock and sleeps until the next sched-loop. A thread back from its code
;;;; at a call does not run the call then, nor does a call that began
;;;; without the lock go on past its STRONGLY: each waits for the next run.
;;;; So between two runs no call changes the machine while the binary's
;;;; thread does its own work with it (a platform's timed work, a frame
;;;; shown, the presenter closed after the last run).
;;;;
;;;; That rest costs every unit its turn and its sleep, so a driver that
;;;; only wants its own turn does without it (*SCHED-RUN-ON*, run.lisp): the
;;;; run ends, the threads and the units go on, and SCHED-REST parks them
;;;; when the driver needs the machine for itself.

(in-package :sched)

(defconstant sched-host-tick 1000)        ; the loop looks at the limits at least each millisecond
;; host mode runs threads in parallel without round-robin switching: a 10x larger default
;; quantum avoids acquiring the global machine lock ~100k times/sec while still honoring any
;; explicit *sched-quantum* override (--quantum or tests)
(defconstant sched-host-quantum-default 100000)

(defun sched-host-quantum ()
  "quantum for one unlocked turn in host mode: larger default unless *sched-quantum* was overridden"
  (if (= *sched-quantum* 10000) sched-host-quantum-default *sched-quantum*))

(defun sched-unit-wake (u)
  "U may have become ready (the lock held): wake its assigned worker host thread, or start it"
  (declare (type (unsigned-byte 32) u))
  ;; a stopped run wakes nobody: the loop's start does, so that what the
  ;; machine's owner changes between runs no unit sees half done
  (when (and (sched-host-mode-p) (= *sched-stop* sched-stop-running))
    (let ((w (aref *unit-worker* u)))
      (declare (type (unsigned-byte 32) w))
      (if (= (aref *unit-host* w) 1)
          (sched-lock-signal (unit-who w))
          (when (and (os-unit-ready-p u) (>= (host-sched-start (unit-who w)) 0))
            (setf (aref *unit-host* w) 1)))))
  nil)
(lock-allow machine :thread sched-unit-wake :issue 5210)

(defun sched-lock-note-acquire (caller wait-us now)
  "Under sched_lock: record WAIT-US acquire stall for CALLER and start its hold interval at NOW."
  (declare (type (unsigned-byte 8) caller) (type (unsigned-byte 64) wait-us now))
  (let ((c (logand caller 15)))
    (declare (type (unsigned-byte 8) c))
    (setf (aref *sched-lock-wait-us* c) (wrap 64 (+ (aref *sched-lock-wait-us* c) wait-us)))
    (setq *sched-lock-held-caller* c
          *sched-lock-held-since* now
          *sched-lock-held-active* 1))
  nil)

(defun sched-lock-note-release ()
  "Under sched_lock: close the active hold interval (if any) and update calls/hold-us/max-us."
  (when (/= *sched-lock-held-active* 0)
    (let* ((since *sched-lock-held-since*)
           (now (host-sched-usec))
           (dt (if (> now since) (- now since) 0))
           (c (logand *sched-lock-held-caller* 15)))
      (declare (type (unsigned-byte 64) since now dt) (type (unsigned-byte 8) c))
      (setf (aref *sched-lock-calls* c) (wrap 64 (+ (aref *sched-lock-calls* c) 1))
            (aref *sched-lock-hold-us* c) (wrap 64 (+ (aref *sched-lock-hold-us* c) dt)))
      (when (> dt (aref *sched-lock-max-us* c))
        (setf (aref *sched-lock-max-us* c) dt))
      (setq *sched-lock-held-active* 0 *sched-lock-held-since* 0)))
  nil)

(defun sched-lock-reentry-abort (caller)
  "Cold diagnostic trap: the calling host thread already owns sched_lock and attempted a second acquire."
  (declare (type (unsigned-byte 8) caller))
  (host-console-error 1)
  (host-write-string "sched_lock: re-entrant lock acquire by host thread ")
  (host-write-udec (host-sched-self))
  (host-write-string " (caller=")
  (host-write-string (sched-lock-caller-name caller))
  (host-write-string ", held-by=")
  (host-write-string (sched-lock-caller-name *sched-lock-held-caller*))
  (host-write-string "); release sched_lock or use *-LOCKED")
  (host-newline)
  (host-console-error 0)
  (aref core::*unsourced-end* core::*unsourced-at*))

(defun sched-lock-enter (caller)
  "Acquire host-sched-lock, trapping on same-thread re-entry when profiling or lock-checking is enabled,
   and recording acquire-wait / hold interval for CALLER when profiling."
  (declare (type (unsigned-byte 8) caller))
  (build-case
    (:threads-host
     (when (and (or (/= *sched-lock-prof* 0) (/= *sched-lock-check* 0))
                (= (host-sched-held) 1))
       (setq *sched-lock-held-caller* (sched-lock-reentry-abort caller))))
    (t nil))
  (if (= *sched-lock-prof* 0)
      (progn
        (host-sched-lock)
        (when (/= *sched-lock-check* 0)
          (setq *sched-lock-held-caller* (logand caller 15))))
      (let ((t0 (host-sched-usec)))
        (declare (type (unsigned-byte 64) t0))
        (host-sched-lock)
        (when (/= *sched-lock-prof* 0)
          (let ((t1 (host-sched-usec)))
            (declare (type (unsigned-byte 64) t1))
            (sched-lock-note-acquire caller (if (> t1 t0) (- t1 t0) 0) t1)))))
  nil)

(defun sched-lock-leave ()
  "Close any active profiled hold interval and release host-sched-lock."
  (when (/= *sched-lock-prof* 0)
    (sched-lock-note-release))
  (host-sched-unlock)
  nil)

(defun sched-lock-wait (who usec caller)
  "Sleep via host-sched-wait, closing the current hold interval before sleep and starting a new one on wake.
   When woken after a profiled sched-lock-signal/broadcast, records wake-to-reacquire delay in *SCHED-LOCK-WAKE-US*."
  (declare (type (unsigned-byte 32) who) (type (unsigned-byte 64) usec) (type (unsigned-byte 8) caller))
  (if (= *sched-lock-prof* 0)
      (progn
        (host-sched-wait who usec)
        (when (/= *sched-lock-check* 0)
          (setq *sched-lock-held-caller* (logand caller 15))))
      (progn
        (when (< who 288)
          (setf (aref *sched-lock-sig-us* who) 0))
        (sched-lock-note-release)
        (host-sched-wait who usec)
        (when (/= *sched-lock-prof* 0)
          (let* ((now (host-sched-usec))
                 (sig (if (< who 288) (aref *sched-lock-sig-us* who) 0))
                 (wdt (if (and (/= sig 0) (> now sig)) (- now sig) 0)))
            (declare (type (unsigned-byte 64) now sig wdt))
            (when (< who 288)
              (setf (aref *sched-lock-sig-us* who) 0))
            (when (> wdt 0)
              (let ((c (logand caller 15)))
                (declare (type (unsigned-byte 8) c))
                (setf (aref *sched-lock-wake-us* c) (wrap 64 (+ (aref *sched-lock-wake-us* c) wdt)))))
            (sched-lock-note-acquire caller 0 now)))))
  nil)

(defmacro sched-unit-locked (&body body)
  "BODY with the machine lock, from a unit's code (its lock let go, the
   host mode); BODY alone in the deterministic mode"
  `(if (sched-host-mode-p)
       (progn (sched-lock-enter +sched-lc-unit-cb+)
              (let ((r (progn ,@body))) (sched-lock-leave) r))
       (progn ,@body)))

(defun sched-host-start-needed-p ()
  "T when any ready thread slot has no host thread yet (lock held)."
  (when (/= *thr-ready-dirty* 0)
    (sched-ready-bits-sync))
  (dotimes (word (length *thr-ready-bits*) nil)
    (let ((bits (aref *thr-ready-bits* word)))
      (declare (type (unsigned-byte 64) bits))
      (loop while (/= bits 0) do
        (let ((i (+ (* word 64) (ctz 64 bits))))
          (declare (type (unsigned-byte 32) i))
          (setq bits (logand bits (- bits 1)))
          (if (/= (aref *thr-state* i) thread-ready)
              (sched-ready-bit-clear i)
              (when (= (aref *thr-host* i) 0)
                (return-from sched-host-start-needed-p t))))))))

(defun sched-spawn-arm ()
  "Mark that a thread became ready and may need a host thread started."
  (setq *sched-spawn-pending* 1 *thr-ready-dirty* 1)
  nil)

(defun sched-host-spawn ()
  "start a host thread for each ready thread and unit that has none (the lock held)"
  ;; Most calls leave all runnable threads on their existing hosts. Fast-skip the
  ;; scan unless a thread became ready or a prior start failed; iterate only set
  ;; bits of *THR-READY-BITS* in O(active).
  (when (/= *sched-spawn-pending* 0)
    (when (/= *thr-ready-dirty* 0)
      (sched-ready-bits-sync))
    (let ((still 0))
      (declare (type (unsigned-byte 32) still))
      (dotimes (word (length *thr-ready-bits*))
        (let ((bits (aref *thr-ready-bits* word)))
          (declare (type (unsigned-byte 64) bits))
          (loop while (/= bits 0) do
            (let ((i (+ (* word 64) (ctz 64 bits))))
              (declare (type (unsigned-byte 32) i))
              (setq bits (logand bits (- bits 1)))
              (if (/= (aref *thr-state* i) thread-ready)
                  (sched-ready-bit-clear i)
                  (when (= (aref *thr-host* i) 0)
                    (if (>= (host-sched-start i) 0)
                        (setf (aref *thr-host* i) 1)
                        (setq still 1))))))))
      (setq *sched-spawn-pending* still)))
  (os-units-dispatch)
  (when (/= *sched-unit-spawn-pending* 0)
    (let ((uc (os-unit-count))
          (unstarted 0))
      (declare (type (unsigned-byte 32) uc unstarted))
      (when (> uc unit-max) (setq uc unit-max))
      (dotimes (u uc)
        (let ((w (aref *unit-worker* u)))
          (declare (type (unsigned-byte 32) w))
          (when (= (aref *unit-host* w) 0)
            (if (os-unit-ready-p u)
                (if (>= (host-sched-start (unit-who w)) 0)
                    (setf (aref *unit-host* w) 1)
                    (setq unstarted 1))
                (setq unstarted 1)))))
      (when (= unstarted 0)
        (setq *sched-unit-spawn-pending* 0)))))

(defun sched-host-pin-unlocked (role caller)
  "Compute affinity masks for ROLE under sched_lock, run host-sched-affinity unlocked, and re-acquire as CALLER."
  (declare (type (unsigned-byte 32) role) (type (unsigned-byte 8) caller))
  (multiple-value-bind (lo hi) (sched-conc-pin-masks role)
    (declare (type (unsigned-byte 64) lo hi))
    (when (or (/= lo 0) (/= hi 0))
      (sched-lock-leave)
      (let ((rc (host-sched-affinity lo hi)))
        (declare (type (signed-byte 32) rc))
        (sched-lock-enter caller)
        (when (= rc 0)
          (setq *sched-conc-pinned* (+ *sched-conc-pinned* 1))))))
  nil)

(defun sched-host-spawn-unlocked (caller)
  "Start a host thread for each ready thread and unit that has none, releasing sched_lock around
   host-sched-start (CreateThread/pthread_create) so other threads are never stalled behind OS thread creation."
  (declare (type (unsigned-byte 8) caller))
  (unless (sched-host-mode-p)
    (return-from sched-host-spawn-unlocked nil))
  (let ((saved-cur *thr-current*)
        (saved-switch *sched-switch*)
        (saved-yield-any *sched-yield-any*))
    (declare (type (unsigned-byte 32) saved-cur) (type (unsigned-byte 8) saved-switch saved-yield-any))
    (when (/= *sched-spawn-pending* 0)
      (setq *sched-spawn-pending* 0)
      (when (/= *thr-ready-dirty* 0)
        (sched-ready-bits-sync))
      (let ((still 0))
        (declare (type (unsigned-byte 32) still))
        (dotimes (word (length *thr-ready-bits*))
          (let ((bits (aref *thr-ready-bits* word)))
            (declare (type (unsigned-byte 64) bits))
            (loop while (/= bits 0) do
              (let ((i (+ (* word 64) (ctz 64 bits))))
                (declare (type (unsigned-byte 32) i))
                (setq bits (logand bits (- bits 1)))
                (if (/= (aref *thr-state* i) thread-ready)
                    (sched-ready-bit-clear i)
                    (when (= (aref *thr-host* i) 0)
                      (setf (aref *thr-host* i) 1)
                      (sched-lock-leave)
                      (let ((rc (host-sched-start i)))
                        (declare (type (signed-byte 32) rc))
                        (sched-lock-enter caller)
                        (setq *thr-current* saved-cur *sched-switch* saved-switch
                              *sched-yield-any* saved-yield-any)
                        (when (< rc 0)
                          (setf (aref *thr-host* i) 0)
                          (setq still 1)))))))))
        (when (/= still 0)
          (setq *sched-spawn-pending* 1))))
    (os-units-dispatch)
    (when (/= *sched-unit-spawn-pending* 0)
      (let ((uc (os-unit-count))
            (unstarted 0)
            (dropped 0))
        (declare (type (unsigned-byte 32) uc unstarted) (type (unsigned-byte 8) dropped))
        (when (> uc unit-max) (setq uc unit-max))
        (dotimes (u uc)
          (let ((w (aref *unit-worker* u)))
            (declare (type (unsigned-byte 32) w))
            (when (= (aref *unit-host* w) 0)
              (if (os-unit-ready-p u)
                  (progn
                    (setf (aref *unit-host* w) 1)
                    (setq dropped 1)
                    (sched-lock-leave)
                    (let ((rc (host-sched-start (unit-who w))))
                      (declare (type (signed-byte 32) rc))
                      (sched-lock-enter caller)
                      (setq *thr-current* saved-cur *sched-switch* saved-switch
                            *sched-yield-any* saved-yield-any)
                      (when (< rc 0)
                        (setf (aref *unit-host* w) 0)
                        (setq unstarted 1))))
                  (setq unstarted 1)))))
        (when (= unstarted 0)
          (when (/= dropped 0)
            (dotimes (u uc)
              (when (= (aref *unit-host* (aref *unit-worker* u)) 0)
                (setq unstarted 1))))
          (when (= unstarted 0)
            (setq *sched-unit-spawn-pending* 0))))))
  nil)

(defun sched-worker-pick-unit (w cursor)
  "Under sched_lock: pick a ready unit assigned to worker W (starting from CURSOR for fairness), or UNIT-MAX."
  (declare (type (unsigned-byte 32) w cursor))
  (if (= (logand *unit-shared-mask* (ash 1 w)) 0)
      (if (and (= (aref *unit-worker* w) w) (os-unit-ready-p w)) w unit-max)
      (dotimes (k unit-max unit-max)
        (let ((s (+ cursor k)))
          (declare (type (unsigned-byte 32) s))
          (let ((u (if (>= s unit-max) (- s unit-max) s)))
            (declare (type (unsigned-byte 32) u))
            (when (and (= (aref *unit-worker* u) w) (os-unit-ready-p u))
              (return u)))))))

(defun sched-worker-recheck (w)
  "Under sched_lock: UNIT-RECHECK-READY when any unit assigned to worker W became ready during
   recheck, else smallest non-zero os-unit-recheck across units assigned to worker W, or 0."
  (declare (type (unsigned-byte 32) w))
  (if (= (logand *unit-shared-mask* (ash 1 w)) 0)
      (if (= (aref *unit-worker* w) w) (os-unit-recheck w) 0)
      (let ((best 0))
        (declare (type (unsigned-byte 64) best))
        (dotimes (u unit-max best)
          (when (= (aref *unit-worker* u) w)
            (let ((r (os-unit-recheck u)))
              (declare (type (unsigned-byte 64) r))
              (when (= r unit-recheck-ready) (return unit-recheck-ready))
              (when (and (> r 0) (or (= best 0) (< r best)))
                (setq best r))))))))

(defun sched-park-stop-wait (who caller)
  "Park WHO under sched_lock while *SCHED-STOP* /= SCHED-STOP-RUNNING, tracking WHO in *SCHED-STOP-PARKED-MASK*."
  (declare (type (unsigned-byte 32) who caller))
  (sched-wmask-add *sched-stop-parked-mask* who)
  (sched-lock-wait who 0 caller)
  (sched-wmask-del *sched-stop-parked-mask* who)
  nil)

(defun sched-park-world-wait (who caller)
  "Park WHO under sched_lock while *SCHED-WORLD-STOP* /= 0, tracking WHO in *SCHED-WORLD-PARKED-MASK*."
  (declare (type (unsigned-byte 32) who caller))
  (sched-wmask-add *sched-world-parked-mask* who)
  (sched-lock-wait who 0 caller)
  (sched-wmask-del *sched-world-parked-mask* who)
  nil)

(defun sched-host-unit (w)
  "the life of host worker thread W: serves every unit U assigned to W (*UNIT-WORKER*[U] = W),
   fairly round-robin when multiple units share W, the lock let go during each turn"
  (declare (type (unsigned-byte 32) w))
  (sched-lock-enter +sched-lc-unit+)
  (sched-host-pin-unlocked (os-unit-role w) +sched-lc-unit+)
  (os-unit-worker-init w (unit-who w))
  (let ((cursor w))
    (declare (type (unsigned-byte 32) cursor))
    (loop
      (cond
        ((os-unit-urgent-p w)
         (os-unit-urgent-run w))
        ((/= *sched-stop* sched-stop-running)
         (setf (aref *unit-parked* w) 1)
         (sched-lock-signal thread-max)
         (sched-lock-wait (unit-who w) 0 +sched-lc-unit+)
         (setf (aref *unit-parked* w) 0))
        ((= *sched-world-stop* 1) (sched-park-world-wait (unit-who w) +sched-lc-unit+))
        (t
         (let ((u (sched-worker-pick-unit w cursor)))
           (declare (type (unsigned-byte 32) u))
           (if (>= u unit-max)
               (let ((wait-us (sched-worker-recheck w)))
                 (declare (type (unsigned-byte 64) wait-us))
                 (unless (= wait-us unit-recheck-ready)
                   (sched-lock-wait (unit-who w) wait-us +sched-lc-unit+)))
               (progn
                 (let ((next (+ u 1)))
                   (declare (type (unsigned-byte 32) next))
                   (setq cursor (if (>= next unit-max) 0 next)))
                 (os-unit-begin u)
                 (setf (aref *unit-running* u) 1)
                 (let ((q (sched-host-quantum)))
                   (declare (type (unsigned-byte 64) q))
                   (setq *sched-unlocked* (+ *sched-unlocked* 1))
                   (sched-lock-leave)
                   (let ((n (os-unit-run u q)))
                     (declare (type (unsigned-byte 64) n))
                     (sched-lock-enter +sched-lc-unit+)
                     (sched-host-relocked)
                     (setf (aref *unit-running* u) 0)
                     (setq *sched-ran* (wrap 64 (+ *sched-ran* n)))
                     (os-unit-end u n)
                     ;; a stopping loop waits for the units' turns to end (unit.lisp's wmask was already woken by os-unit-end)
                     (unless (= *sched-stop* sched-stop-running) (sched-lock-signal thread-max))))))))))))

(defun sched-host-relocked ()
  "a host thread back from its code holds the lock again (a safe point): one fewer runs unlocked, and
   a thread that waits to run alone hears of it"
  (setq *sched-unlocked* (- *sched-unlocked* 1))
  (when (= *sched-world-stop* 1) (sched-lock-signal *sched-world-who*))
  nil)

(defun sched-stop-world ()
  "the calling host thread, in its code (guest code or a unit's, the lock let go), runs alone until
   sched-resume-world: every other one stops at its next safe point (the end of its run or of the
   unit's turn) and none starts again; another thread's stop first ends. The deterministic mode has
   one thread: nothing to do"
  (when (sched-host-mode-p)
    (let ((me (host-sched-self)))
      (declare (type (unsigned-byte 32) me))
      (sched-lock-enter +sched-lc-world+)
      ;; at a safe point itself while it waits: counted out, so that another stop can finish
      (sched-host-relocked)
      (loop (when (= *sched-world-stop* 0) (return)) (sched-park-world-wait me +sched-lc-world+))
      (setq *sched-world-stop* 1 *sched-world-who* me)
      (when (> *sched-unlocked* 0) (sched-lock-broadcast))
      (loop (when (= *sched-unlocked* 0) (return)) (sched-lock-wait me 0 +sched-lc-world+))
      (sched-lock-leave)))
  nil)

(defun sched-resume-world ()
  "the end of the caller's sched-stop-world: the others go on"
  (when (sched-host-mode-p)
    (sched-lock-enter +sched-lc-world+)
    (setq *sched-world-stop* 0 *sched-unlocked* (+ *sched-unlocked* 1))
    (sched-wmask-wake-all *sched-world-parked-mask*)
    (sched-lock-leave))
  nil)

(defun sched-quiesce-unlocked ()
  "under sched_lock: wait until no other host thread is running unlocked (guest code, weak SVC, or unit),
   holding a world-stop until SCHED-UNQUIESCE-UNLOCKED -> 1 if this call took the stop, 0 if already held
   by this thread or outside host-thread mode"
  (if (not (sched-host-mode-p))
      0
      (let ((me (host-sched-self))
            (saved *thr-current*))
        (declare (type (unsigned-byte 32) me saved))
        (if (and (= *sched-world-stop* 1) (= *sched-world-who* me))
            0
            (progn
              (loop (when (= *sched-world-stop* 0) (return))
                    (sched-park-world-wait me +sched-lc-world+))
              (setq *sched-world-stop* 1 *sched-world-who* me)
              (when (> *sched-unlocked* 0) (sched-lock-broadcast))
              (loop (when (= *sched-unlocked* 0) (return))
                    (sched-lock-wait me 0 +sched-lc-world+))
              (setq *thr-current* saved)
              1)))))

(defun sched-unquiesce-unlocked (held)
  "under sched_lock: release a world-stop taken by SCHED-QUIESCE-UNLOCKED when HELD is 1"
  (declare (type (unsigned-byte 32) held))
  (when (and (= held 1) (sched-host-mode-p))
    (setq *sched-world-stop* 0)
    (sched-wmask-wake-all *sched-world-parked-mask*))
  nil)

(defmacro sched-weak-held-p (slot)
  "T when thread SLOT is in a call that began without the machine lock and
   took it on the way; NIL, a constant, in a build that does not weaken it"
  (if (build-has :weak-locks) `(= (aref *thr-weak* ,slot) 2) nil))

(defun sched-self ()
  "the slot of the guest thread a call is for, where the machine lock may not
   be held: on host threads the who of the calling host thread when it is a
   guest thread's (*THR-CURRENT* is the lock holder's). Any other caller (the
   run loop's thread before the threads start, a unit's) holds the lock, and
   the deterministic scheduler has none: *THR-CURRENT*"
  (let ((me (if (sched-host-mode-p) (host-sched-self) thread-max)))
    (declare (type (unsigned-byte 32) me))
    (if (< me thread-max)
        me
        (strongly (machine) *thr-current*))))

(defun sched-host-turn-end (slot)
  "the lock held: thread SLOT is out of its turn; a driver that waits for the rest hears of it"
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *thr-turn* slot) 0)
  (unless (= *sched-stop* sched-stop-running) (sched-lock-signal thread-max))
  nil)

(defun sched-host-turn-hold (slot gone caller)
  "the lock held, thread SLOT inside a turn: while the run is stopped it waits here, out of its turn (GONE 1: no longer
   than the thread lives), and goes on as one that has just taken the lock"
  (declare (type (unsigned-byte 32) slot caller) (type (unsigned-byte 8) gone))
  (unless (= *sched-stop* sched-stop-running)
    (let ((turn (aref *thr-turn* slot)))
      (declare (type (unsigned-byte 8) turn))
      (sched-host-turn-end slot)
      (loop
        (when (or (= *sched-stop* sched-stop-running)
                  (and (= gone 1) (/= (aref *thr-state* slot) thread-ready) (/= (aref *thr-state* slot) thread-waiting)))
          (return))
        (sched-park-stop-wait slot caller))
      (setf (aref *thr-turn* slot) turn)
      (setq *thr-current* slot *sched-switch* 0 *sched-yield-any* 0)))
  nil)

(defun sched-host-turn-out ()
  "the lock held: the calling guest thread goes out of its turn for a wait of the host's that may take long, a name
   looked up say, so that the rest need not wait for it; SCHED-HOST-TURN-IN after it"
  (let ((me (host-sched-self)))
    (declare (type (unsigned-byte 32) me))
    (when (< me thread-max) (sched-host-turn-end me)))
  nil)

(defun sched-host-turn-in (caller)
  "the lock held: the calling guest thread goes on with the turn that SCHED-HOST-TURN-OUT left, in a run"
  (declare (type (unsigned-byte 32) caller))
  (let ((me (host-sched-self)))
    (declare (type (unsigned-byte 32) me))
    (when (< me thread-max)
      (sched-host-turn-hold me 0 caller)
      (setf (aref *thr-turn* me) 1)))
  nil)

(defun sched-strengthen ()
  "the machine lock's upgrade (STRONGLY): a guest thread in a call that began
   without the lock takes it, and holds it as one back from its guest code
   does; anyone else holds it already, or runs where there is none"
  (when (sched-host-mode-p)
    (let ((me (host-sched-self)))
      (declare (type (unsigned-byte 32) me))
      (when (and (< me thread-max) (= (aref *thr-weak* me) 1))
        (sched-lock-enter +sched-lc-strengthen+)
        (sched-host-relocked)
        ;; a stopped run: the call goes on in the next one
        (sched-host-turn-hold me 0 +sched-lc-strengthen+)
        (setf (aref *thr-weak* me) 2)
        (setq *thr-current* me *sched-switch* 0 *sched-yield-any* 0))))
  nil)

(defun sched-host-weak-one-at-call (slot)
  "fast entry to SCHED-HOST-WEAK-ONE when the caller has already verified host mode
   and that thread SLOT is at a call with no fault."
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  (build-case
    (:weak-locks
     (when (or (= (aref *thr-conc-weak* slot) 0)
               (/= (aref *thr-weak* slot) 0))
       (return-from sched-host-weak-one-at-call 0))
     (setf (aref *thr-weak* slot) 1)
     (let ((r (weak-section (machine) (os-call-weak slot) os-call-not-weak)))
       (declare (type (unsigned-byte 16) r))
       (when (= r os-call-not-weak)
         (setf (aref *thr-weak* slot) 0)
         (return-from sched-host-weak-one-at-call 0))
       ;; a call that ends the run does so with the lock
       (unless (= r 0) (sched-strengthen))
       (when (= (aref *thr-weak* slot) 2)
         (setf (aref *thr-weak-stop* slot) (ldb (byte 8 0) r))
         (return-from sched-host-weak-one-at-call 2))
       (setf (aref *thr-weak-ok* slot) (+ (aref *thr-weak-ok* slot) 1)
             (aref *thr-weak* slot) 0)
       1))
    (t 0)))

(defun sched-host-weak-one (slot)
  "one turn of SCHED-HOST-WEAK for the call at thread SLOT's pc, callable
   inside OS-STEP (WITHOUT-LOCK):
     0 = nothing ran (non-host or no :weak-locks build, *THR-CONC-WEAK* 0,
         *THR-WEAK* /= 0, fault, not at a call, watch active, or os-call-weak
         returned OS-CALL-NOT-WEAK; pc, npc and counters unchanged),
     1 = ran without taking the lock (pc past the call, *THR-WEAK* is 0 again),
     2 = ran and took the lock (STRONGLY) or returned a stop code (*THR-WEAK*
         is 2 and *THR-WEAK-STOP* is set for SCHED-HOST-RUN after OS-STEP returns).
   Never switches threads, takes the machine lock on its own account, or runs
   a second call or guest code; the caller counts a 1 or 2 return as one instruction."
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  (build-case
    (:weak-locks
     (if (or (not (sched-host-mode-p))
             (os-fault-p slot)
             (not (os-call-p slot)))
         0
         (sched-host-weak-one-at-call slot)))
    (t 0)))

(defun sched-host-weak (slot left)
  "the calls thread SLOT is at that have a path needing no machine lock, run
   without it, at most LEFT of them -> how many ran. It ends at guest code,
   at a call that has no such path (nothing of it ran), or after a call
   that took the lock (STRONGLY): *THR-WEAK* of SLOT is then 2, and what the
   call returned for the run is in *THR-WEAK-STOP*"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) left))
  (let ((n 0))
    (declare (type (unsigned-byte 64) n))
    (loop
      (when (>= n left) (return))
      (let ((w (sched-host-weak-one slot)))
        (declare (type (unsigned-byte 8) w))
        (when (= w 0) (return))
        (setq n (+ n 1))
        (when (= w 2) (return))))
    n))

(defun sched-host-run (slot)
  "run guest code of SLOT, the lock not held, until a call, a fault or a
   quantum -> the instructions run. Where the build weakens the lock, the
   calls that need none run here too, each counted as an instruction; the
   run then also ends after a call that took the lock (sched-weak-held-p),
   whether the call ran here or inside OS-STEP via SCHED-HOST-WEAK-ONE"
  (declare (type (unsigned-byte 32) slot))
  (let ((n 0) (q (os-host-quantum slot (sched-host-quantum))))
    (declare (type (unsigned-byte 64) n q))
    (loop
      (when (or (>= n q) (os-fault-p slot)) (return))
      (if (os-call-p slot)
          (build-case
            (:weak-locks
             (if (= (aref *thr-conc-weak* slot) 0)
                 (return)
                 (let ((w (sched-host-weak slot (- q n))))
                   (declare (type (unsigned-byte 64) w))
                   (setq n (+ n w))
                   (when (or (sched-weak-held-p slot) (= w 0)) (return)))))
            (t (return)))
          (progn
            (setq n (+ n (without-lock (machine) (os-step-host slot (- q n)))))
            (when (sched-weak-held-p slot) (return)))))
    n))

(defun sched-host-stop (code)
  "the run stops with CODE: the loop and any unit waiters learn it"
  (declare (type (unsigned-byte 8) code))
  (when (= *sched-stop* sched-stop-running)
    (setq *sched-stop* code))
  (sched-lock-broadcast))

(defun sched-thread-stop (slot code)
  "the run stops with CODE, thread SLOT's own (its fault, a call it made), and SLOT is kept. A run that has stopped
   meanwhile told its driver something else: the thread waits, and the next one ends with CODE; gone by then, it has
   nothing to tell"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) code))
  (sched-host-turn-hold slot 1 +sched-lc-thread+)
  (when (= *sched-stop* sched-stop-running)
    (setq *sched-stop-slot* (+ slot 1))
    (sched-host-stop code))
  nil)

;; A guest thread's timed wait (a sleep, a call's timeout) is the HLE's: weak,
;; it may end late (src/core/wait.lisp). Its thread waits for the deadline
;; itself and ends the wait there, so neither the run loop's turn nor its
;; signal stands between the deadline and the thread.
(defwait guest-timeout :clock clock-now :strength :weak)

(defun sched-host-wait-own (slot)
  "thread SLOT, waiting with a deadline and the lock held, waits until it is
   woken or the deadline passes, by the way WAIT-PLAN prices cheapest: a
   sleep on its host thread (which a wake ends), or a spin with the lock let
   go, or both. Still waiting past its deadline, it ends its wait itself, as
   sched-expire would; still waiting before it, it returns, and the
   thread's loop calls it again"
  (declare (type (unsigned-byte 32) slot))
  (let ((d (aref *thr-deadline* slot)) (now (clock-now)))
    (declare (type (unsigned-byte 64) d now))
    (when (> d now)
      (let* ((ns (* 1000 (min (- d now) #xFFFFFFFF)))
             (late (host-wait-late))
             (way (wait-plan ns (wait-price (guest-timeout) :late-weight) late (wait-price (guest-timeout) :pause-ns)
                             (wait-price (guest-timeout) :mwaitx-ns) (wait-price (guest-timeout) :mwaitx-busy))))
        (declare (type (unsigned-byte 64) ns late way))
        ;; the sleep part: on the thread's own wait, which a wake or a stop ends
        (cond ((= way wait-way-sleep) (sched-lock-wait slot (- d now) +sched-lc-wait-own+))
              ((or (= way wait-way-sleep-pause) (= way wait-way-sleep-mwaitx))
               (when (> ns (+ late 1000))
                 (sched-lock-wait slot (floor (- ns late) 1000) +sched-lc-wait-own+))))
        ;; the spin part: the lock let go, no machine state touched, and no wake ends it, so it spins only
        ;; what the plan gave it: a spin's whole wait, a sleep's tail (its lateness and the microsecond
        ;; the sleep rounds off). A sleep that something else ended sooner (each run's start wakes every
        ;; thread) leaves more: the thread's loop plans that anew, a sleep again, which its wake ends
        (when (and (/= way wait-way-sleep) (= (aref *thr-state* slot) thread-waiting)
                   (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
          (let ((now2 (clock-now)))
            (declare (type (unsigned-byte 64) now2))
            (when (and (> d now2)
                       (or (= way wait-way-spin-pause) (= way wait-way-spin-mwaitx)
                           (<= (* 1000 (min (- d now2) #xFFFFFFFF)) (+ late 1000))))
              (let ((wea (os-wait-word-ea slot))
                    (spin-ns (* 1000 (min (- d now2) #xFFFFFFFF)))
                    (spin-way (if (or (= way wait-way-spin-mwaitx) (= way wait-way-sleep-mwaitx))
                                  wait-way-spin-mwaitx wait-way-spin-pause)))
                (declare (type (unsigned-byte 32) wea) (type (unsigned-byte 64) spin-ns)
                         (type (unsigned-byte 8) spin-way))
                (if (/= wea 0)
                    (let ((wexp (host-mem-read32 wea)))
                      (declare (type (unsigned-byte 32) wexp))
                      (sched-lock-leave)
                      (let ((changed (host-wait-word wea wexp spin-ns spin-way
                                                     (wait-price (guest-timeout) :mhz))))
                        (declare (type (unsigned-byte 8) changed))
                        (sched-lock-enter +sched-lc-wait-own+)
                        (setq *thr-current* slot)
                        (when (and (= changed 1) (= (aref *thr-state* slot) thread-waiting)
                                   (= *sched-stop* sched-stop-running))
                          (os-timeout slot))))
                    (progn
                      (sched-lock-leave)
                      (host-wait-run spin-ns spin-way (wait-price (guest-timeout) :mhz))
                      (sched-lock-enter +sched-lc-wait-own+)
                      (setq *thr-current* slot)))))))))
    (when (and (= (aref *thr-state* slot) thread-waiting) (<= (aref *thr-deadline* slot) (clock-now))
               (= *sched-stop* sched-stop-running))
      (os-timeout slot)))
  nil)

(defun sched-host-wait-sync (slot)
  "thread SLOT, waiting on a syncpoint without a deadline (the lock held): consults CONCPLAN for a
   bounded spin-before-futex budget when observed waits are short and spin is priced, then sleeps."
  (declare (type (unsigned-byte 32) slot))
  (let ((budget (sched-conc-sync-spin-budget (aref *thr-wait* slot)))
        (mhz (wait-price (guest-timeout) :mhz)))
    (declare (type (unsigned-byte 64) budget) (type (unsigned-byte 32) mhz))
    (when (and (> budget 0) (> mhz 0))
      (let ((left budget)
            (way (if (> (ccrt-mwait-turn-ns *sched-conc-table*) 0)
                     wait-way-spin-mwaitx
                     wait-way-spin-pause)))
        (declare (type (unsigned-byte 64) left) (type (unsigned-byte 8) way))
        (loop while (> left 0) do
          (let ((slice (min left 1000)))
            (declare (type (unsigned-byte 64) slice))
            (sched-lock-leave)
            (host-wait-run slice way mhz)
            (sched-lock-enter +sched-lc-wait-sync+)
            (setq *thr-current* slot)
            (setq left (- left slice))
            (when (/= (aref *thr-state* slot) thread-waiting)
              (setq *sched-conc-spin-hits* (+ *sched-conc-spin-hits* 1))
              (return-from sched-host-wait-sync nil))
            (when (or (/= *sched-stop* sched-stop-running) (/= *sched-world-stop* 0))
              (return-from sched-host-wait-sync nil))))))
    (when (and (= (aref *thr-state* slot) thread-waiting)
               (= *sched-stop* sched-stop-running)
               (= *sched-world-stop* 0))
      (setq *sched-conc-futex-sleeps* (+ *sched-conc-futex-sleeps* 1))
      (sched-lock-wait slot 0 +sched-lc-wait-sync+)))
  nil)

(defun sched-host-wait-multi (slot wait-all h0 h1 h2 h3 count timeout-us)
  "Host mode (machine lock held): release the machine lock, perform an atomic multi-object
   /dev/ntsync WAIT_ANY (WAIT-ALL 0) or WAIT_ALL (WAIT-ALL 1) over COUNT handles (2..4) for at most
   TIMEOUT-US microseconds (0: poll, #xFFFFFFFFFFFFFFFF: forever; matching host-ntsync-wait),
   re-acquire the machine lock, and restore *THR-CURRENT* -> ready index (>= 0), -1 on timeout,
   or -2 when built without :sync-ntsync or with COUNT < 2."
  (declare (type (unsigned-byte 32) slot count)
           (type (unsigned-byte 8) wait-all)
           (type (signed-byte 32) h0 h1 h2 h3)
           (type (unsigned-byte 64) timeout-us)
           (ignorable slot wait-all h0 h1 h2 h3 count timeout-us))
  (if (build-has :sync-ntsync)
      (if (< count 2)
          -2
          (progn
            (setq *sched-conc-ntsync-sleeps* (+ *sched-conc-ntsync-sleeps* 1))
            (sched-lock-leave)
            (let ((r (host-ntsync-wait wait-all h0 h1 h2 h3 count timeout-us)))
              (declare (type (signed-byte 32) r))
              (sched-lock-enter +sched-lc-wait-multi+)
              (setq *thr-current* slot)
              r)))
      -2))

(defun sched-host-core-mask (slot lim)
  "Effective virtual-core mask of SLOT clamped to LIM cores (falls back to current core bit when mask is 0)."
  (declare (type (unsigned-byte 32) slot lim))
  (let* ((lim-mask (if (>= lim 64) #xFFFFFFFFFFFFFFFF (- (ash 1 lim) 1)))
         (m (logand (aref *thr-mask* slot) lim-mask)))
    (declare (type (unsigned-byte 64) lim-mask m))
    (if (/= m 0)
        m
        (let ((c (aref *thr-core* slot)))
          (declare (type (unsigned-byte 8) c))
          (ash 1 (if (< c lim) c 0))))))

(defun sched-host-core-waiters-p ()
  "T when any thread slot is parked waiting for a virtual guest core (lock held)."
  (not (= (logior (aref *thr-core-wait* 0) (aref *thr-core-wait* 1)
                  (aref *thr-core-wait* 2) (aref *thr-core-wait* 3))
          0)))

(defun sched-host-core-keep-p (slot core)
  "T when SLOT may keep its held virtual core across consecutive pure quanta without releasing/re-taking it."
  (declare (type (unsigned-byte 32) slot) (type (signed-byte 32) core))
  (and (>= core 0)
       (= (aref *thr-state* slot) thread-ready)
       (= *sched-stop* sched-stop-running)
       (= *sched-world-stop* 0)
       (not (sched-host-core-waiters-p))
       (let ((lim (os-host-core-limit)))
         (declare (type (unsigned-byte 32) lim))
         (or (= lim 0) (logbitp core (sched-host-core-mask slot lim))))))

(defun sched-host-core-higher-waiter-p (slot core lim)
  "T when any ready thread parked in *THR-CORE-WAIT* eligible for CORE has strictly higher
   priority (smaller priority number) than SLOT. Must be called under sched_lock."
  (declare (type (unsigned-byte 32) slot core lim))
  (let ((prio (aref *thr-prio* slot)))
    (declare (type (signed-byte 32) prio))
    (dotimes (word (length *thr-core-wait*) nil)
      (let ((bits (aref *thr-core-wait* word)))
        (declare (type (unsigned-byte 64) bits))
        (loop while (/= bits 0) do
          (let ((i (+ (* word 64) (ctz 64 bits))))
            (declare (type (unsigned-byte 32) i))
            (setq bits (logand bits (- bits 1)))
            (when (and (/= i slot)
                       (= (aref *thr-state* i) thread-ready)
                       (= (aref *thr-core-grant* i) 255)
                       (< (aref *thr-prio* i) prio)
                       (logbitp core (sched-host-core-mask i lim)))
              (return-from sched-host-core-higher-waiter-p t))))))))

(defun sched-host-core-keep-turn-p (slot core core-insns q)
  "T when SLOT may keep its held virtual core across turns without releasing/re-taking it.
   Preserves per-core exclusion, immediate priority preemption, explicit yields (*SCHED-SWITCH*),
   affinity changes, and bounded equal-priority fairness (releases once CORE-INSNS reaches Q).
   Must be called under sched_lock."
  (declare (type (unsigned-byte 32) slot) (type (signed-byte 32) core)
           (type (unsigned-byte 64) core-insns q))
  (and (>= core 0)
       (= (aref *thr-state* slot) thread-ready)
       (= *sched-stop* sched-stop-running)
       (= *sched-world-stop* 0)
       (= *sched-switch* 0)
       (let ((lim (os-host-core-limit)))
         (declare (type (unsigned-byte 32) lim))
         (and (or (= lim 0) (logbitp core (sched-host-core-mask slot lim)))
              (or (not (sched-host-core-waiters-p))
                  (and (< core-insns q)
                       (or (= lim 0)
                           (not (sched-host-core-higher-waiter-p slot core lim)))))))))

(defun sched-host-core-parked (slot parked)
  "Change only SLOT's bit. Other threads may have parked while SLOT slept."
  (declare (type (unsigned-byte 32) slot))
  (let* ((word (ash slot -6)) (bit (ash 1 (logand slot 63)))
         (bits (aref *thr-core-wait* word)))
    (declare (type (unsigned-byte 32) word) (type (unsigned-byte 64) bit bits))
    (setf (aref *thr-core-wait* word)
          (if parked (logior bits bit) (logand bits (lognot bit)))))
  nil)

(defun sched-host-core-waiter (slot core lim)
  "Best ready waiter for CORE other than SLOT, or THREAD-MAX.
   Visit set bits in ascending slot order to preserve ties. Read current
   readiness, affinity and priority under the lock even for parked slots."
  (declare (type (unsigned-byte 32) slot core lim))
  (let ((best thread-max))
    (declare (type (unsigned-byte 32) best))
    (dotimes (word (length *thr-core-wait*) best)
      (let ((bits (aref *thr-core-wait* word)))
        (declare (type (unsigned-byte 64) bits))
        (loop while (/= bits 0) do
          (let ((i (+ (* word 64) (ctz 64 bits))))
            (declare (type (unsigned-byte 32) i))
            (setq bits (logand bits (- bits 1)))
            (when (and (/= i slot) (= (aref *thr-state* i) thread-ready)
                       (= (aref *thr-core-grant* i) 255)
                       (logbitp core (sched-host-core-mask i lim))
                       (or (= best thread-max) (sched-runs-before i best)))
              (setq best i))))))))

(defun sched-host-core-grant-cancel (slot)
  "If SLOT holds a pending direct core grant, clear it and release that core so *SCHED-CORE-BUSY* never leaks."
  (declare (type (unsigned-byte 32) slot))
  (let ((g (aref *thr-core-grant* slot)))
    (declare (type (unsigned-byte 8) g))
    (when (/= g 255)
      (setf (aref *thr-core-grant* slot) 255)
      (sched-host-core-release-raw g slot 0)))
  nil)

(defun sched-host-core-handoff (core slot)
  "On explicit yield-to-any, directly hand CORE to the best parked ready waiter (any priority)
   without clearing *SCHED-CORE-BUSY* bit CORE -> T if handed off, NIL if no waiter."
  (declare (type (signed-byte 32) core) (type (unsigned-byte 32) slot))
  (let ((lim (os-host-core-limit)))
    (declare (type (unsigned-byte 32) lim))
    (when (or (= lim 0) (< core 0) (not (sched-host-core-waiters-p)))
      (return-from sched-host-core-handoff nil))
    (let ((best (sched-host-core-waiter slot core lim)))
      (declare (type (unsigned-byte 32) best))
      (when (= best thread-max)
        (return-from sched-host-core-handoff nil))
      (setq *sched-core-turn* (wrap 64 (+ *sched-core-turn* 1)))
      (setf (aref *thr-stamp* slot) *sched-core-turn*
            (aref *thr-core-grant* best) (ldb (byte 8 0) core))
      (sched-lock-signal best)
      t)))

(defun sched-host-core-better (slot core lim)
  "Only defer acquisition if the best waiter outranks the caller."
  (declare (type (unsigned-byte 32) slot lim) (type (unsigned-byte 8) core))
  (let ((best (sched-host-core-waiter slot core lim)))
    (declare (type (unsigned-byte 32) best))
    (if (and (< best thread-max) (sched-runs-before best slot)) best thread-max)))

(defun sched-host-core-take (slot)
  "Acquire an exclusive virtual guest core for SLOT under host-sched-lock when OS-HOST-CORE-LIMIT > 0.
   Returns the acquired core index (0..lim-1), 0 when core exclusion is disabled, or -1 to park."
  (declare (type (unsigned-byte 32) slot))
  (let ((lim (os-host-core-limit))
        (g (aref *thr-core-grant* slot)))
    (declare (type (unsigned-byte 32) lim) (type (unsigned-byte 8) g))
    (when (/= g 255)
      (setf (aref *thr-core-grant* slot) 255)
      (cond ((= lim 0) (return-from sched-host-core-take 0))
            ((and (< g lim)
                  (= (aref *thr-state* slot) thread-ready)
                  (= *sched-stop* sched-stop-running)
                  (= *sched-world-stop* 0)
                  (logbitp g (sched-host-core-mask slot lim)))
             (setf (aref *thr-core* slot) g)
             (return-from sched-host-core-take g))
            (t
             (sched-host-core-release-raw g slot 0)
             (when (or (/= (aref *thr-state* slot) thread-ready)
                       (/= *sched-stop* sched-stop-running)
                       (/= *sched-world-stop* 0))
               (return-from sched-host-core-take -1)))))
    (when (= lim 0) (return-from sched-host-core-take 0))
    (let* ((mask (sched-host-core-mask slot lim))
           (cur (aref *thr-core* slot))
           (chosen -1)
           (first-defer thread-max))
      (declare (type (unsigned-byte 64) mask) (type (unsigned-byte 8) cur)
               (type (signed-byte 32) chosen) (type (unsigned-byte 32) first-defer))
      (when (and (< cur lim) (logbitp cur mask) (not (logbitp cur *sched-core-busy*)))
        (let ((d (sched-host-core-better slot cur lim)))
          (declare (type (unsigned-byte 32) d))
          (if (= d thread-max)
              (setq chosen cur)
              (setq first-defer d))))
      (when (< chosen 0)
        (dotimes (c lim)
          (when (and (/= c cur) (logbitp c mask) (not (logbitp c *sched-core-busy*)))
            (let ((d (sched-host-core-better slot c lim)))
              (declare (type (unsigned-byte 32) d))
              (cond ((= d thread-max) (setq chosen c) (return))
                    ((= first-defer thread-max) (setq first-defer d)))))))
      (when (< chosen 0)
        (when (< first-defer thread-max)
          (sched-lock-signal first-defer))
        (return-from sched-host-core-take -1))
      (setf (aref *thr-core* slot) chosen)
      (setq *sched-core-busy* (logior *sched-core-busy* (ash 1 chosen)))
      chosen)))

(defun sched-host-core-release-raw (core slot bump-stamp-p)
  "Release virtual guest CORE held/granted to SLOT under host-sched-lock, optionally bumping SLOT's
   turn stamp when BUMP-STAMP-P /= 0, and wake the best parked ready thread for CORE."
  (declare (type (signed-byte 32) core) (type (unsigned-byte 32) slot) (type (unsigned-byte 8) bump-stamp-p))
  (let ((lim (os-host-core-limit)))
    (declare (type (unsigned-byte 32) lim))
    (when (or (= lim 0) (< core 0)) (return-from sched-host-core-release-raw nil))
    (setq *sched-core-busy* (logand *sched-core-busy* (lognot (ash 1 core))))
    (when (/= bump-stamp-p 0)
      (setq *sched-core-turn* (wrap 64 (+ *sched-core-turn* 1)))
      (setf (aref *thr-stamp* slot) *sched-core-turn*))
    (when (sched-host-core-waiters-p)
      (let ((best (sched-host-core-waiter slot core lim)))
        (declare (type (unsigned-byte 32) best))
        (when (and (< best thread-max)
                   (or (/= (aref *thr-state* slot) thread-ready)
                       (/= *sched-stop* sched-stop-running)
                       (/= *sched-world-stop* 0)
                       (os-exit-p)
                       (/= (aref *thr-core* slot) core)
                       (not (logbitp core (sched-host-core-mask slot lim)))
                       (sched-runs-before best slot)))
          (sched-lock-signal best)))))
  nil)

(defun sched-host-core-release (core slot)
  "Release virtual guest CORE held by SLOT under host-sched-lock and wake the best parked ready thread for CORE."
  (declare (type (signed-byte 32) core) (type (unsigned-byte 32) slot))
  (sched-host-core-release-raw core slot 1))

(defun sched-host-need-yield-p ()
  "T when a host thread inside a call must yield before running more guest code (run stopped or world-stop)."
  (and (sched-host-mode-p)
       (or (/= *sched-stop* sched-stop-running) (= *sched-world-stop* 1))))

(defun sched-host-unlock-step ()
  "Release the machine lock for an unlocked guest execution slice inside a host-thread call (host mode only)."
  (setq *sched-unlocked* (+ *sched-unlocked* 1))
  (sched-lock-leave)
  nil)

(defun sched-host-relock-step (slot)
  "Re-acquire the machine lock after an unlocked guest execution slice inside a host-thread call (host mode only)."
  (declare (type (unsigned-byte 32) slot))
  (sched-lock-enter +sched-lc-step+)
  (sched-host-relocked)
  (setq *thr-current* slot *sched-yield-any* 0)
  nil)

(defmacro sched-host-away ((slot) &body body)
  "the lock held, inside a call of thread SLOT's in the host mode: BODY waits for the host (a file's read, a name's
   lookup) without the lock and out of the turn, so neither another thread nor the rest waits for the host with it ->
   BODY's value, the lock held again and the turn gone on with, in a run. SCHED-HOST-UNLOCK-STEP alone is for guest
   code, which the rest has to wait for. BODY must not leave by a RETURN-FROM"
  (let ((cur (gensym "CUR")) (r (gensym "R")))
    `(let ((,cur ,slot))
       (declare (type (unsigned-byte 32) ,cur))
       (sched-host-turn-out)
       (sched-host-unlock-step)
       (let ((,r (without-lock (machine) ,@body)))
         (sched-host-relock-step ,cur)
         (sched-host-turn-in +sched-lc-step+)
         (setq *thr-current* ,cur)
         ,r))))

(defun sched-host-away-wait (usec)
  "the lock held, inside a call in the host mode: wait to be woken, USEC at most (0: for as long as it takes), for a
   thread that is in SCHED-HOST-AWAY, and out of the turn as that one is"
  (declare (type (unsigned-byte 64) usec))
  (let ((cur *thr-current*) (me (host-sched-self)))
    (declare (type (unsigned-byte 32) cur me))
    (sched-host-turn-out)
    (sched-lock-wait (if (< me thread-max) me thread-max) usec +sched-lc-step+)
    (sched-host-turn-in +sched-lc-step+)
    (setq *thr-current* cur))
  nil)

(defun sched-host-yield-wait (slot)
  "Yield SLOT's held virtual core and wait under host-sched-lock while SLOT is waiting, the run is
   stopped, or stop-the-world is active; then re-acquire a virtual core -> T when ready to resume,
   NIL when SLOT or the process exited."
  (declare (type (unsigned-byte 32) slot))
  (unless (sched-host-mode-p)
    (return-from sched-host-yield-wait (= (aref *thr-state* slot) thread-ready)))
  (let ((turn (aref *thr-turn* slot)))
    (declare (type (unsigned-byte 8) turn))
    (sched-host-turn-end slot)
    (let ((on (sched-host-yield-turns slot)))
      ;; a thread that is gone has no turn to go back to: its slot's next one would hold every rest up with it
      (when on (setf (aref *thr-turn* slot) turn))
      on)))

(defun sched-host-yield-turns (slot)
  "SCHED-HOST-YIELD-WAIT's wait, SLOT out of its turn"
  (declare (type (unsigned-byte 32) slot))
  (let ((held (aref *thr-held-core* slot)))
    (declare (type (signed-byte 32) held))
    (setf (aref *thr-held-core* slot) -1)
    (when (>= held 0)
      (sched-host-core-release held slot)))
  (loop
    (let ((state (aref *thr-state* slot)))
      (declare (type (unsigned-byte 8) state))
      (when (or (/= state thread-ready) (/= *sched-stop* sched-stop-running)
                (/= *sched-world-stop* 0) (os-exit-p))
        (sched-host-core-grant-cancel slot))
      (cond
        ((or (os-exit-p) (and (/= state thread-ready) (/= state thread-waiting)))
         (return-from sched-host-yield-turns nil))
        ((and (= state thread-waiting) (/= (aref *thr-deadline* slot) no-deadline)
              (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
         (sched-host-wait-own slot))
        ((and (= state thread-waiting) (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
         (sched-host-wait-sync slot))
        ((= *sched-world-stop* 1)
         (sched-park-world-wait slot +sched-lc-step+))
        ((/= *sched-stop* sched-stop-running)
         (sched-park-stop-wait slot +sched-lc-step+))
        ((= state thread-waiting)
         (sched-lock-wait slot 0 +sched-lc-step+))
        (t
         (let ((core (sched-host-core-take slot)))
           (declare (type (signed-byte 32) core))
           (if (< core 0)
               (progn
                 (sched-host-core-parked slot t)
                 (sched-lock-wait slot 0 +sched-lc-step+)
                 (sched-host-core-parked slot nil))
               (progn
                 (setf (aref *thr-held-core* slot) core)
                 (setq *thr-current* slot)
                 (return-from sched-host-yield-turns t)))))))))

(defun sched-host-thread (slot)
  "the life of the host thread of SLOT"
  (declare (type (unsigned-byte 32) slot))
  (sched-lock-enter +sched-lc-thread+)
  (sched-host-pin-unlocked +cc-role-latency+ +sched-lc-thread+)
  (loop
    (let ((state (aref *thr-state* slot)))
      (when (or (/= state thread-ready) (/= *sched-stop* sched-stop-running)
                (/= *sched-world-stop* 0) (os-exit-p))
        (sched-host-core-grant-cancel slot))
      (cond
        ((and (/= state thread-ready) (/= state thread-waiting)) (return))
        ((and (= state thread-waiting) (/= (aref *thr-deadline* slot) no-deadline)
              (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
         (sched-host-wait-own slot))
        ((and (= state thread-waiting) (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
         (sched-host-wait-sync slot))
        ((= *sched-world-stop* 1)
         (sched-park-world-wait slot +sched-lc-thread+))
        ((/= *sched-stop* sched-stop-running)
         (sched-park-stop-wait slot +sched-lc-thread+))
        ((= state thread-waiting)
         (sched-lock-wait slot 0 +sched-lc-thread+))
        (t
         (let ((core (sched-host-core-take slot)))
           (declare (type (signed-byte 32) core))
           (if (< core 0)
               (progn
                 (sched-host-core-parked slot t)
                 (sched-lock-wait slot 0 +sched-lc-thread+)
                 (sched-host-core-parked slot nil))
               (let* ((core-insns 0)
                      (q (os-host-quantum slot (sched-host-quantum)))
                      (call-charge (max 1 (ash q -9))))
                 (declare (type (unsigned-byte 64) core-insns q call-charge))
                 (setf (aref *thr-held-core* slot) core
                       (aref *thr-turn* slot) 1)
                 (loop
                   (when (= (aref *thr-fresh* slot) 1)
                     (setf (aref *thr-fresh* slot) 0)
                     (os-setup slot))
                   (setf (aref *thr-weak-ok* slot) 0
                         (aref *thr-conc-weak* slot) (if (os-weak-allow-p slot) (sched-conc-try-weak-p slot) 0))
                   (setq *sched-unlocked* (+ *sched-unlocked* 1))
                   (sched-lock-leave)
                   (let ((n (sched-host-run slot)))
                     (declare (type (unsigned-byte 64) n))
                     ;; a call that began without the lock and took it holds it already
                     ;; (and may have set *sched-switch* via sched-wake or sleep-thread)
                     (unless (sched-weak-held-p slot)
                       (sched-lock-enter +sched-lc-thread+)
                       (sched-host-relocked)
                       (setq *sched-switch* 0 *sched-yield-any* 0))
                     (setq *thr-current* slot
                           *sched-steps* (wrap 64 (+ *sched-steps* n)) *sched-ran* (wrap 64 (+ *sched-ran* n)))
                     (os-host-post-turn slot)
                     (let ((wok (aref *thr-weak-ok* slot))
                           (wup (if (sched-weak-held-p slot) 1 0)))
                       (declare (type (unsigned-byte 32) wok wup))
                       (when (or (> wok 0) (/= wup 0))
                         (setf (aref *thr-weak-ok* slot) 0)
                         (sched-conc-observe-lock-turn slot wok wup (max 1 (+ *sched-unlocked* 1)))))
                     (let ((pure-turn nil))
                       (cond ((sched-weak-held-p slot)
                              ;; that call is done (sched-host-weak or os-step counted it): what follows any call
                              (setf (aref *thr-weak* slot) 0)
                              (unless (= (aref *thr-weak-stop* slot) 0) (sched-thread-stop slot (aref *thr-weak-stop* slot)))
                              (sched-host-spawn-unlocked +sched-lc-thread+)
                              (when (os-exit-p) (sched-lock-signal thread-max)))
                             ;; in a stopped run a fault waits as a call does: the thread meets it again in the next
                             ((os-fault-p slot)
                              (when (= *sched-stop* sched-stop-running) (sched-thread-stop slot sched-stop-exception)))
                             ;; a stopped run: the call waits for the next run, the thread at the loop's start
                             ((/= *sched-stop* sched-stop-running) nil)
                             ((os-call-p slot)
                              (setq *sched-steps* (wrap 64 (+ *sched-steps* 1)) *sched-ran* (wrap 64 (+ *sched-ran* 1)))
                              (let ((r (os-call slot)))
                                (unless (= r 0) (sched-thread-stop slot r)))
                              (sched-host-spawn-unlocked +sched-lc-thread+)
                              (when (os-exit-p) (sched-lock-signal thread-max)))
                             (t
                              ;; pure quantum: keep the held virtual core if nobody else is parked for one
                              (setq pure-turn t)))
                       (let ((add (if pure-turn n (wrap 64 (+ n call-charge)))))
                         (declare (type (unsigned-byte 64) add))
                         (setq core-insns (if (>= add (- q core-insns)) q (+ core-insns add))))
                       (let ((yield-any *sched-yield-any*))
                         (declare (type (unsigned-byte 8) yield-any))
                         (setq *sched-yield-any* 0)
                         (unless (and (= yield-any 0)
                                      (sched-host-core-keep-turn-p slot (aref *thr-held-core* slot) core-insns q))
                           (let ((held (aref *thr-held-core* slot)))
                             (declare (type (signed-byte 32) held))
                             (setf (aref *thr-held-core* slot) -1)
                             (when (>= held 0)
                               (if (and (/= yield-any 0)
                                        (= (aref *thr-state* slot) thread-ready)
                                        (= *sched-stop* sched-stop-running)
                                        (= *sched-world-stop* 0)
                                        (sched-host-core-handoff held slot))
                                   nil
                                   (sched-host-core-release held slot))))
                           (sched-host-turn-end slot)
                           (return)))))))))))))
  (sched-host-core-grant-cancel slot)
  (setf (aref *thr-host* slot) 0 (aref *thr-turn* slot) 0)
  (when (/= (aref *thr-state* slot) thread-ready)
    (sched-ready-bit-clear slot))
  (sched-lock-signal thread-max)
  (sched-lock-leave))

;; the C entry of a host thread: the resolute's host-sched-start runs it
(define-entry sched-thread-entry "sched_thread" (slot)
  (declare (type (unsigned-byte 32) slot))
  ;; the calibration's worker is started as slot 0. Another thread may come here while the calibration runs, a unit's that
  ;; was started before the first run: it is the unit's all the same
  (when (and (= slot 0) (= *sched-probe-active* 1))
    (sched-conc-probe-worker)
    (return-from sched-thread-entry nil))
  ;; without the host mode no other host thread starts (sched-host-mode-p is NIL in all that start one): the entry
  ;; would keep the guest's whole step and every call in a program whose main reaches none of them
  (when (build-has :threads-host)
    (if (> slot thread-max)
        (sched-host-unit (- slot thread-max 1))
        (sched-host-thread slot)))
  nil)

(defun sched-ready-p ()
  "T when any thread slot is in THREAD-READY."
  (when (/= *thr-ready-dirty* 0)
    (sched-ready-bits-sync))
  (dotimes (word (length *thr-ready-bits*) nil)
    (let ((bits (aref *thr-ready-bits* word)))
      (declare (type (unsigned-byte 64) bits))
      (loop while (/= bits 0) do
        (let ((i (+ (* word 64) (ctz 64 bits))))
          (declare (type (unsigned-byte 32) i))
          (setq bits (logand bits (- bits 1)))
          (if (= (aref *thr-state* i) thread-ready)
              (return-from sched-ready-p t)
              (sched-ready-bit-clear i)))))))

(defun sched-host-unrest ()
  "the lock held, the machine at rest: the run starts, and who waited for it wakes"
  (setq *sched-rest* 0 *sched-stop-slot* 0 *sched-spawn-pending* 1 *sched-unit-spawn-pending* 1 *thr-ready-dirty* 1)
  ;; wake only parked units, threads parked on *SCHED-STOP*, and any THREAD-READY host threads
  ;; (avoid waking unrelated THREAD-WAITING slots)
  (dotimes (u unit-max)
    (when (and (= (aref *unit-host* u) 1) (= (aref *unit-parked* u) 1))
      (sched-lock-signal (unit-who u))))
  (sched-wmask-wake-all *sched-stop-parked-mask*)
  (sched-ready-bits-sync)
  (dotimes (word (length *thr-ready-bits*))
    (let ((bits (aref *thr-ready-bits* word)))
      (declare (type (unsigned-byte 64) bits))
      (loop while (/= bits 0) do
        (let ((i (+ (* word 64) (ctz 64 bits))))
          (declare (type (unsigned-byte 32) i))
          (setq bits (logand bits (- bits 1)))
          (when (and (= (aref *thr-state* i) thread-ready) (= (aref *thr-host* i) 1))
            (sched-lock-signal i))))))
  nil)

(defun sched-host-park ()
  "the lock held, *SCHED-STOP* set: wait until every unit's thread waits for the next run"
  (dotimes (u unit-max)
    (when (= (aref *unit-host* u) 1) (sched-lock-signal (unit-who u))))
  (loop
    (unless (dotimes (u unit-max nil)
              (when (and (= (aref *unit-host* u) 1) (= (aref *unit-parked* u) 0)) (return t)))
      (return))
    (sched-lock-wait thread-max (os-host-tick) +sched-lc-loop+))
  (setq *sched-rest* 1)
  nil)

(defun sched-host-still ()
  "the lock held, *SCHED-STOP* set, the units parked: wait until no thread is in a turn. One asleep in the middle of a
   call wakes: what it waits for may be a unit's, which does nothing more, and the call's own way on without it is
   what ends the turn"
  (dotimes (i thread-max)
    (when (and (= (aref *thr-turn* i) 1) (= (aref *thr-host* i) 1)) (sched-lock-signal i)))
  (loop
    (unless (dotimes (i thread-max nil)
              (when (and (= (aref *thr-turn* i) 1) (= (aref *thr-host* i) 1)) (return t)))
      (return))
    (sched-lock-wait thread-max (os-host-tick) +sched-lc-loop+))
  (setq *sched-rest* 2)
  nil)

(defun sched-rest ()
  "the driver, between two runs, needs the machine for itself: a run that went on (*SCHED-RUN-ON*) stops, and
   this returns with every unit parked and every thread out of its turn -> the instructions run since that run ended.
   At rest already, and in the deterministic mode: 0"
  (if (or (not (sched-host-mode-p)) (= *sched-rest* 2))
      0
      (let ((n 0))
        (declare (type (unsigned-byte 64) n))
        (sched-lock-enter +sched-lc-loop+)
        (when (= *sched-rest* 0)
          ;; a thread's own stop (its fault, a call it made) that no run has told yet is the next one's to tell
          (setq *sched-owed* *sched-stop*)
          (when (= *sched-stop* sched-stop-running) (setq *sched-stop* sched-stop-max-steps))
          (sched-host-park))
        (sched-host-still)
        (setq n (wrap 64 (- *sched-ran* *sched-told*)) *sched-told* *sched-ran*)
        (sched-lock-leave)
        n)))

(defun sched-loop-host (max)
  "the host mode's loop, on the binary's main thread -> the instructions run since the last run ended"
  (declare (type (unsigned-byte 64) max))
  ;; Calibrate OS sleep lateness once outside the machine lock so worker threads never stall on it.
  (sched-conc-calibrate)
  (sched-lock-enter +sched-lc-loop+)
  ;; what the threads ran since the last run ended is this one's: a thread ends its turn after a stop too
  (setq *sched-ran* (wrap 64 (- *sched-ran* *sched-told*)) *sched-told* 0)
  ;; not at rest, the threads are at work, or one of them has stopped the machine since: *SCHED-STOP* says which
  (unless (= *sched-rest* 0)
    (setq *sched-stop* *sched-owed* *sched-owed* sched-stop-running)
    (when (= *sched-stop* sched-stop-running)
      (sched-host-unrest)))
  (setq *sched-idle* 0)
  (let* ((tick (os-host-tick))
         (slice-usec (os-slice-usec))
         (real-start (if (> slice-usec 0) (host-sched-usec) 0)))
    (declare (type (unsigned-byte 64) tick slice-usec real-start))
    (loop
      (when (os-exit-p)
        (sched-kill-all)
        (setq *sched-stop* sched-stop-exit))
      (when (/= *sched-stop* sched-stop-running) (return))
      (when (or (>= *sched-ran* max)
                (os-slice-stop-p)
                (and (> slice-usec 0)
                     (>= (wrap 64 (- (host-sched-usec) real-start)) slice-usec)))
        (when (= *sched-run-on* 0) (setq *sched-stop* sched-stop-max-steps))
        (return))
    (when (>= (clock-now) *sched-until*)
      ;; the run's time is over, but a wait that expired at the same instant still has to be handled, and a
      ;; machine with no unit ready has to be waited on: a run that neither runs an instruction nor waits
      ;; reports no progress, and the caller that asks again for this instant gets the same nothing (the
      ;; watchdog then reports the same instruction count, forever)
      (os-tick)
      (sched-expire (clock-now))
      (sched-host-spawn-unlocked +sched-lc-loop+)
      (unless (or (os-slice-stop-p) (sched-ready-p) (os-busy-p))
        (let ((now (clock-now)) (next (sched-next-deadline)))
          (declare (type (unsigned-byte 64) now next))
          (cond ((/= next no-deadline)
                 (sched-lock-wait thread-max (if (> next now) (min tick (- next now)) 1) +sched-lc-loop+))
                ((sched-waiting-p) (setq *sched-stop* sched-stop-deadlock))
                (t (setq *sched-stop* sched-stop-exit)))))
      (when (and (= *sched-stop* sched-stop-running) (= *sched-run-on* 0)) (setq *sched-stop* sched-stop-max-steps))
      (return))
    (os-tick)
    (sched-expire (clock-now))
    (sched-host-spawn-unlocked +sched-lc-loop+)
    (when (/= *sched-stop* sched-stop-running) (return))
    (when (os-slice-stop-p)
      (when (= *sched-run-on* 0) (setq *sched-stop* sched-stop-max-steps))
      (return))
    ;; asked for between runs, the dump waits for a turn that follows a wait: by then the units the run's start
    ;; woke run again
    (when (= *sched-dump* 2)
      (setq *sched-dump* 0)
      (os-stall-dump))
    (when (= *sched-dump* 1) (setq *sched-dump* 2))
    (let ((now (clock-now)) (next (sched-next-deadline)))
      (declare (type (unsigned-byte 64) now next))
      (cond
        ((or (sched-ready-p) (os-busy-p))
         (sched-lock-wait thread-max (if (> next now) (min tick (- next now)) 1) +sched-lc-loop+))
        ((/= next no-deadline)
         (sched-lock-wait thread-max (if (> next now) (min tick (- next now)) 1) +sched-lc-loop+))
        ((sched-waiting-p) (setq *sched-stop* sched-stop-deadlock))
        (t (setq *sched-stop* sched-stop-exit))))))
  ;; still RUNNING: the threads go on (*SCHED-RUN-ON*)
  (let ((on (= *sched-stop* sched-stop-running)) (n 0))
    (declare (type (unsigned-byte 64) n))
    (when (and (not on) (= *sched-rest* 0)) (sched-host-park))
    (setq n *sched-ran* *sched-told* n *sched-end* (if on sched-stop-max-steps *sched-stop*))
    (sched-lock-leave)
    n))
