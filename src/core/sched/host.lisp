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
;;;;     lock runs before the thread takes it (sched-host-weak, os-call-weak):
;;;;     the uncontended lock of a guest mutex, as on the console, where it
;;;;     does not enter the kernel. The call takes the lock itself where it
;;;;     reaches a STRONGLY (sched-strengthen), and the thread then goes on
;;;;     as after any call.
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
  "U may have become ready (the lock held): wake its host thread, or start it"
  (declare (type (unsigned-byte 32) u))
  ;; a stopped run wakes nobody: the loop's start does, so that what the
  ;; machine's owner changes between runs no unit sees half done
  (when (and (sched-host-mode-p) (= *sched-stop* sched-stop-running))
    (if (= (aref *unit-host* u) 1)
        (host-sched-signal (unit-who u))
        (when (and (os-unit-ready-p u) (>= (host-sched-start (unit-who u)) 0))
          (setf (aref *unit-host* u) 1))))
  nil)

(defmacro sched-unit-locked (&body body)
  "BODY with the machine lock, from a unit's code (its lock let go, the
   host mode); BODY alone in the deterministic mode"
  `(if (sched-host-mode-p)
       (progn (host-sched-lock)
              (let ((r (progn ,@body))) (host-sched-unlock) r))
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
  (dotimes (u unit-max)
    (when (and (= (aref *unit-host* u) 0) (os-unit-ready-p u))
      (when (>= (host-sched-start (unit-who u)) 0)
        (setf (aref *unit-host* u) 1)))))

(defun sched-host-unit (u)
  "the life of the host thread of unit U: a turn of its code whenever it is
   ready and the run goes on, the lock let go during the code"
  (declare (type (unsigned-byte 32) u))
  (host-sched-lock)
  (sched-conc-pin-thread +cc-role-compute+)
  (loop
    (cond
      ((/= *sched-stop* sched-stop-running)
       (setf (aref *unit-parked* u) 1)
       (host-sched-signal thread-max)
       (host-sched-wait (unit-who u) 0)
       (setf (aref *unit-parked* u) 0))
      ((= *sched-world-stop* 1) (host-sched-wait (unit-who u) 0))
      ((not (os-unit-ready-p u))
       (host-sched-wait (unit-who u) (os-unit-recheck u)))
      (t
       (os-unit-begin u)
       (setf (aref *unit-running* u) 1)
       (let ((q (sched-host-quantum)))
         (declare (type (unsigned-byte 64) q))
         (setq *sched-unlocked* (+ *sched-unlocked* 1))
         (host-sched-unlock)
         (let ((n (os-unit-run u q)))
           (declare (type (unsigned-byte 64) n))
           (host-sched-lock)
           (sched-host-relocked)
           (setf (aref *unit-running* u) 0)
           (setq *sched-ran* (wrap 64 (+ *sched-ran* n)))
           (os-unit-end u n)
           ;; a stopping loop waits for the units' turns to end
           (unless (= *sched-stop* sched-stop-running) (host-sched-signal thread-max))))))))

(defun sched-host-relocked ()
  "a host thread back from its code holds the lock again (a safe point): one fewer runs unlocked, and
   a thread that waits to run alone hears of it"
  (setq *sched-unlocked* (- *sched-unlocked* 1))
  (when (= *sched-world-stop* 1) (host-sched-signal *sched-world-who*))
  nil)

(defun sched-stop-world ()
  "the calling host thread, in its code (guest code or a unit's, the lock let go), runs alone until
   sched-resume-world: every other one stops at its next safe point (the end of its run or of the
   unit's turn) and none starts again; another thread's stop first ends. The deterministic mode has
   one thread: nothing to do"
  (when (sched-host-mode-p)
    (let ((me (host-sched-self)))
      (declare (type (unsigned-byte 32) me))
      (host-sched-lock)
      ;; at a safe point itself while it waits: counted out, so that another stop can finish
      (sched-host-relocked)
      (loop (when (= *sched-world-stop* 0) (return)) (host-sched-wait me 0))
      (setq *sched-world-stop* 1 *sched-world-who* me)
      (loop (when (= *sched-unlocked* 0) (return)) (host-sched-wait me 0))
      (host-sched-unlock)))
  nil)

(defun sched-resume-world ()
  "the end of the caller's sched-stop-world: the others go on"
  (when (sched-host-mode-p)
    (host-sched-lock)
    (setq *sched-world-stop* 0 *sched-unlocked* (+ *sched-unlocked* 1))
    (host-sched-broadcast)
    (host-sched-unlock))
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

(defun sched-strengthen ()
  "the machine lock's upgrade (STRONGLY): a guest thread in a call that began
   without the lock takes it, and holds it as one back from its guest code
   does; anyone else holds it already, or runs where there is none"
  (when (sched-host-mode-p)
    (let ((me (host-sched-self)))
      (declare (type (unsigned-byte 32) me))
      (when (and (< me thread-max) (= (aref *thr-weak* me) 1))
        (host-sched-lock)
        (sched-host-relocked)
        ;; a stopped run: the call goes on in the next one
        (loop (when (= *sched-stop* sched-stop-running) (return)) (host-sched-wait me 0))
        (setf (aref *thr-weak* me) 2)
        (setq *thr-current* me))))
  nil)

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
      (when (or (>= n left) (os-fault-p slot) (not (os-call-p slot))) (return))
      (setf (aref *thr-weak* slot) 1)
      (let ((r (weak-section (machine) (os-call-weak slot) os-call-not-weak)))
        (declare (type (unsigned-byte 16) r))
        (when (= r os-call-not-weak)
          (setf (aref *thr-weak* slot) 0)
          (return))
        (setq n (+ n 1))
        ;; a call that ends the run does so with the lock
        (unless (= r 0) (sched-strengthen))
        (when (= (aref *thr-weak* slot) 2)
          (setf (aref *thr-weak-stop* slot) (ldb (byte 8 0) r))
          (return))
        (setf (aref *thr-weak-ok* slot) (+ (aref *thr-weak-ok* slot) 1)
              (aref *thr-weak* slot) 0)))
    n))

(defun sched-host-run (slot)
  "run guest code of SLOT, the lock not held, until a call, a fault or a
   quantum -> the instructions run. Where the build weakens the lock, the
   calls that need none run here too, each counted as an instruction; the
   run then also ends after a call that took the lock (sched-weak-held-p)"
  (declare (type (unsigned-byte 32) slot))
  (let ((n 0) (q (sched-host-quantum)))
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
          (setq n (+ n (os-step slot (- q n))))))
    n))

(defun sched-host-stop (code)
  "the run stops with CODE: the loop learns it"
  (declare (type (unsigned-byte 8) code))
  (when (= *sched-stop* sched-stop-running)
    (setq *sched-stop* code))
  (host-sched-signal thread-max))

(defun sched-thread-stop (slot code)
  "the run stops with CODE, thread SLOT's own (its fault, a call it made): SLOT is kept when the stop is the first"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) code))
  (when (= *sched-stop* sched-stop-running)
    (setq *sched-stop-slot* (+ slot 1)))
  (sched-host-stop code))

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
        (cond ((= way wait-way-sleep) (host-sched-wait slot (- d now)))
              ((or (= way wait-way-sleep-pause) (= way wait-way-sleep-mwaitx))
               (when (> ns (+ late 1000))
                 (host-sched-wait slot (floor (- ns late) 1000)))))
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
              (host-sched-unlock)
              (host-wait-run (* 1000 (min (- d now2) #xFFFFFFFF))
                             (if (or (= way wait-way-spin-mwaitx) (= way wait-way-sleep-mwaitx))
                                 wait-way-spin-mwaitx wait-way-spin-pause)
                             (wait-price (guest-timeout) :mhz))
              (host-sched-lock)
              (setq *thr-current* slot))))))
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
            (host-sched-unlock)
            (host-wait-run slice way mhz)
            (host-sched-lock)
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
      (host-sched-wait slot 0)))
  nil)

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
       (not (sched-host-core-waiters-p))))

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
                       (logbitp core (sched-host-core-mask i lim))
                       (or (= best thread-max) (sched-runs-before i best)))
              (setq best i))))))))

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
  (let ((lim (os-host-core-limit)))
    (declare (type (unsigned-byte 32) lim))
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
          (host-sched-signal first-defer))
        (return-from sched-host-core-take -1))
      (setf (aref *thr-core* slot) chosen)
      (setq *sched-core-busy* (logior *sched-core-busy* (ash 1 chosen)))
      chosen)))

(defun sched-host-core-release (core slot)
  "Release virtual guest CORE held by SLOT under host-sched-lock and wake the best parked ready thread for CORE."
  (declare (type (signed-byte 32) core) (type (unsigned-byte 32) slot))
  (let ((lim (os-host-core-limit)))
    (declare (type (unsigned-byte 32) lim))
    (when (or (= lim 0) (< core 0)) (return-from sched-host-core-release nil))
    (setq *sched-core-busy* (logand *sched-core-busy* (lognot (ash 1 core)))
          *sched-core-turn* (wrap 64 (+ *sched-core-turn* 1)))
    (setf (aref *thr-stamp* slot) *sched-core-turn*)
    (when (sched-host-core-waiters-p)
      (let ((best (sched-host-core-waiter slot core lim)))
        (declare (type (unsigned-byte 32) best))
        (when (< best thread-max)
          (host-sched-signal best)))))
  nil)

(defun sched-host-need-yield-p ()
  "T when a host thread inside a call must yield before running more guest code (run stopped or world-stop)."
  (and (sched-host-mode-p)
       (or (/= *sched-stop* sched-stop-running) (= *sched-world-stop* 1))))

(defun sched-host-unlock-step ()
  "Release the machine lock for an unlocked guest execution slice inside a host-thread call."
  (when (sched-host-mode-p)
    (setq *sched-unlocked* (+ *sched-unlocked* 1))
    (host-sched-unlock))
  nil)

(defun sched-host-relock-step (slot)
  "Re-acquire the machine lock after an unlocked guest execution slice inside a host-thread call."
  (declare (type (unsigned-byte 32) slot))
  (when (sched-host-mode-p)
    (host-sched-lock)
    (sched-host-relocked)
    (setq *thr-current* slot))
  nil)

(defun sched-host-yield-wait (slot)
  "Yield SLOT's held virtual core and wait under host-sched-lock while SLOT is waiting, the run is
   stopped, or stop-the-world is active; then re-acquire a virtual core -> T when ready to resume,
   NIL when SLOT or the process exited."
  (declare (type (unsigned-byte 32) slot))
  (unless (sched-host-mode-p)
    (return-from sched-host-yield-wait (= (aref *thr-state* slot) thread-ready)))
  (let ((held (aref *thr-held-core* slot)))
    (declare (type (signed-byte 32) held))
    (setf (aref *thr-held-core* slot) -1)
    (when (>= held 0)
      (sched-host-core-release held slot)))
  (loop
    (let ((state (aref *thr-state* slot)))
      (declare (type (unsigned-byte 8) state))
      (cond
        ((or (os-exit-p) (and (/= state thread-ready) (/= state thread-waiting)))
         (return-from sched-host-yield-wait nil))
        ((and (= state thread-waiting) (/= (aref *thr-deadline* slot) no-deadline)
              (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
         (sched-host-wait-own slot))
        ((and (= state thread-waiting) (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
         (sched-host-wait-sync slot))
        ((or (= state thread-waiting) (/= *sched-stop* sched-stop-running) (= *sched-world-stop* 1))
         (host-sched-wait slot 0))
        (t
         (let ((core (sched-host-core-take slot)))
           (declare (type (signed-byte 32) core))
           (if (< core 0)
               (progn
                 (sched-host-core-parked slot t)
                 (host-sched-wait slot 0)
                 (sched-host-core-parked slot nil))
               (progn
                 (setf (aref *thr-held-core* slot) core)
                 (setq *thr-current* slot)
                 (return-from sched-host-yield-wait t)))))))))

(defun sched-host-thread (slot)
  "the life of the host thread of SLOT"
  (declare (type (unsigned-byte 32) slot))
  (host-sched-lock)
  (sched-conc-pin-thread +cc-role-latency+)
  (loop
    (let ((state (aref *thr-state* slot)))
      (cond
        ((and (/= state thread-ready) (/= state thread-waiting)) (return))
        ((and (= state thread-waiting) (/= (aref *thr-deadline* slot) no-deadline)
              (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
         (sched-host-wait-own slot))
        ((and (= state thread-waiting) (= *sched-stop* sched-stop-running) (= *sched-world-stop* 0))
         (sched-host-wait-sync slot))
        ((or (= state thread-waiting) (/= *sched-stop* sched-stop-running) (= *sched-world-stop* 1))
         (host-sched-wait slot 0))
        (t
         (let ((core (sched-host-core-take slot)))
           (declare (type (signed-byte 32) core))
           (if (< core 0)
               (progn
                 (sched-host-core-parked slot t)
                 (host-sched-wait slot 0)
                 (sched-host-core-parked slot nil))
               (progn
                 (setf (aref *thr-held-core* slot) core)
                 (loop
                   (when (= (aref *thr-fresh* slot) 1)
                     (setf (aref *thr-fresh* slot) 0)
                     (os-setup slot))
                   (setf (aref *thr-weak-ok* slot) 0
                         (aref *thr-conc-weak* slot) (sched-conc-try-weak-p slot))
                   (setq *sched-unlocked* (+ *sched-unlocked* 1))
                   (host-sched-unlock)
                   (let ((n (sched-host-run slot)))
                     ;; a call that began without the lock and took it holds it already
                     (unless (sched-weak-held-p slot)
                       (host-sched-lock)
                       (sched-host-relocked))
                     (setq *thr-current* slot *sched-switch* 0
                           *sched-steps* (wrap 64 (+ *sched-steps* n)) *sched-ran* (wrap 64 (+ *sched-ran* n))))
                   (let ((wok (aref *thr-weak-ok* slot))
                         (wup (if (sched-weak-held-p slot) 1 0)))
                     (declare (type (unsigned-byte 32) wok wup))
                     (when (or (> wok 0) (/= wup 0))
                       (setf (aref *thr-weak-ok* slot) 0)
                       (sched-conc-observe-lock-turn slot wok wup (max 1 (+ *sched-unlocked* 1)))))
                   (let ((pure-turn nil))
                     (cond ((sched-weak-held-p slot)
                            ;; that call is done (sched-host-weak counted it): what follows any call
                            (setf (aref *thr-weak* slot) 0)
                            (unless (= (aref *thr-weak-stop* slot) 0) (sched-thread-stop slot (aref *thr-weak-stop* slot)))
                            (sched-host-spawn)
                            (when (os-exit-p) (host-sched-signal thread-max)))
                           ((os-fault-p slot) (sched-thread-stop slot sched-stop-exception))
                           ;; a stopped run: the call waits for the next run, the thread at the loop's start
                           ((/= *sched-stop* sched-stop-running) nil)
                           ((os-call-p slot)
                            (setq *sched-steps* (wrap 64 (+ *sched-steps* 1)) *sched-ran* (wrap 64 (+ *sched-ran* 1)))
                            (let ((r (os-call slot)))
                              (unless (= r 0) (sched-thread-stop slot r)))
                            (sched-host-spawn)
                            (when (os-exit-p) (host-sched-signal thread-max)))
                           (t
                            ;; pure quantum: keep the held virtual core if nobody else is parked for one
                            (setq pure-turn t)))
                     (unless (and pure-turn (sched-host-core-keep-p slot (aref *thr-held-core* slot)))
                       (let ((held (aref *thr-held-core* slot)))
                         (declare (type (signed-byte 32) held))
                         (setf (aref *thr-held-core* slot) -1)
                         (when (>= held 0)
                           (sched-host-core-release held slot)))
                       (return)))))))))))
  (setf (aref *thr-host* slot) 0)
  (when (/= (aref *thr-state* slot) thread-ready)
    (sched-ready-bit-clear slot))
  (host-sched-signal thread-max)
  (host-sched-unlock))

;; the C entry of a host thread: the resolute's host-sched-start runs it
(define-entry sched-thread-entry "sched_thread" (slot)
  (declare (type (unsigned-byte 32) slot))
  (if (> slot thread-max)
      (sched-host-unit (- slot thread-max 1))
      (sched-host-thread slot))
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

(defun sched-loop-host (max)
  "the host mode's loop, on the binary's main thread"
  (declare (type (unsigned-byte 64) max))
  ;; Calibrate OS sleep lateness once outside the machine lock so worker threads never stall on it.
  (sched-conc-calibrate)
  (host-sched-lock)
  (setq *sched-stop* sched-stop-running *sched-stop-slot* 0 *sched-ran* 0 *sched-idle* 0
        *sched-spawn-pending* 1 *thr-ready-dirty* 1)
  (host-sched-broadcast)                  ; the threads a previous stop put to sleep go on
  (loop
    (when (os-exit-p)
      (sched-kill-all)
      (setq *sched-stop* sched-stop-exit))
    (when (/= *sched-stop* sched-stop-running) (return))
    (when (>= *sched-ran* max)
      (setq *sched-stop* sched-stop-max-steps)
      (return))
    (when (>= (clock-now) *sched-until*)
      ;; the run's time is over, but a wait that expired at the same instant still has to be handled, and a
      ;; machine with no unit ready has to be waited on: a run that neither runs an instruction nor waits
      ;; reports no progress, and the caller that asks again for this instant gets the same nothing (the
      ;; watchdog then reports the same instruction count, forever)
      (os-tick)
      (sched-expire (clock-now))
      (sched-host-spawn)
      (unless (or (sched-ready-p) (os-busy-p))
        (let ((next (sched-next-deadline)))
          (declare (type (unsigned-byte 64) next))
          (cond ((/= next no-deadline)
                 (host-sched-wait thread-max (if (> next (clock-now)) (min sched-host-tick (- next (clock-now))) 1)))
                ((sched-waiting-p) (setq *sched-stop* sched-stop-deadlock))
                (t (setq *sched-stop* sched-stop-exit)))))
      (setq *sched-stop* (if (= *sched-stop* sched-stop-running) sched-stop-max-steps *sched-stop*))
      (return))
    (os-tick)
    (sched-expire (clock-now))
    (sched-host-spawn)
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
         (host-sched-wait thread-max (if (> next now) (min sched-host-tick (- next now)) 1)))
        ((/= next no-deadline)
         (host-sched-wait thread-max (if (> next now) (min sched-host-tick (- next now)) 1)))
        ((sched-waiting-p) (setq *sched-stop* sched-stop-deadlock))
        (t (setq *sched-stop* sched-stop-exit)))))
  ;; every unit's thread waits for the next run before this one returns:
  ;; what changes the machine after it (a test, a save state) is alone
  (dotimes (u unit-max)
    (when (= (aref *unit-host* u) 1) (host-sched-signal (unit-who u))))
  (loop
    (unless (dotimes (u unit-max nil)
              (when (and (= (aref *unit-host* u) 1) (= (aref *unit-parked* u) 0)) (return t)))
      (return))
    (host-sched-wait thread-max sched-host-tick))
  (host-sched-unlock))
