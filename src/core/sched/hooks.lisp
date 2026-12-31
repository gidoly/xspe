;;;; hooks.lisp - the policy of a system, which the machinery calls: the OS- hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A system that uses the machinery defines each of these again in its own
;;;; files (docs/lisp.md, "Packages": a function another file defines again
;;;; is NOTINLINE). The defaults below are a system with no threads. SLOT is a
;;;; thread's slot; the system finds the thread's registers by it.
;;;;
;;;;   (os-setup slot)            the first registers of a thread that starts
;;;;   (os-call-p slot)           T when the thread is at a call (an SVC, a
;;;;                              syscall, an HLE function) and not at guest code
;;;;   (os-call slot)             run that call -> 0, or a SCHED-STOP- code
;;;;                              that ends the run. In the host mode the
;;;;                              caller holds the machine lock.
;;;;   (os-call-weak slot)        the host mode, a build with the weak-locks
;;;;                              switch, the machine lock NOT held: when the
;;;;                              call the thread is at has a path that needs
;;;;                              no lock, run the call -> what os-call
;;;;                              returns; else nothing, -> OS-CALL-NOT-WEAK.
;;;;                              It runs inside a weak section
;;;;                              (src/core/lock.lisp): ctil checks that what
;;;;                              it reaches touches nothing the lock guards
;;;;                              outside a STRONGLY, which takes the lock
;;;;                              for the rest of the call.
;;;;   (os-weak-allow-p slot)     the host mode, the lock held, before each
;;;;                              unlocked turn: T when SLOT may dispatch
;;;;                              calls through os-call-weak during that turn
;;;;                              (NIL when the system must intercept the next
;;;;                              call under the lock, e.g. Horizon's
;;;;                              SetThreadActivity pause). Default: T.
;;;;   (os-step slot max)         run guest code, at least one instruction and
;;;;                              at most MAX, none of them a call -> how many.
;;;;                              In the host mode no lock is held: it reads
;;;;                              and writes only the thread's registers and
;;;;                              guest memory.
;;;;   (os-fault-p slot)          T when the guest code faulted
;;;;   (os-set-result slot r)     a wait ends with result R: the system puts it
;;;;                              where its call returns it (before the wait
;;;;                              record is cleared: the hook can read it)
;;;;   (os-timeout slot)          the deadline of the wait of SLOT has passed
;;;;   (os-pick)                  the ready thread to run next, THREAD-MAX
;;;;                              for none (deterministic mode)
;;;;   (os-tick)                  before each pick: the platform's devices
;;;;   (os-expire now)            after the waits due at NOW: the timers
;;;;   (os-next-deadline)         the earliest deadline of the system's own
;;;;                              (timers, devices), or NO-DEADLINE
;;;;   (os-slice-begin)           before a slice -> a mark for os-slice-done
;;;;   (os-slice-done slot n m)   after a slice of N instructions of SLOT
;;;;   (os-slice-stop-p)          T when the run ends for its driver's turn; the
;;;;                              lock is held, and T is asked for once a turn
;;;;   (os-slice-usec)            microseconds of real time after which the run
;;;;                              ends for its driver's turn, 0 for none
;;;;   (os-exit-p)                T when the process asked to end
;;;;   (os-busy-p)                T when something runs without a thread
;;;;                              (the PS3's SPUs)
;;;;   (os-idle-run)              run it a turn, with no thread ready -> the
;;;;                              instructions it ran
;;;;
;;;; The units (table.lisp; the PS3's SPUs) in the host mode, U a unit, each
;;;; on its host thread:
;;;;
;;;;   (os-units-dispatch)        the lock held: give the units their work
;;;;                              (the PS3's SPURS dispatch); the machinery
;;;;                              then starts or wakes each ready unit
;;;;   (os-unit-ready-p u)        the lock held: T when U has code to run
;;;;   (os-unit-recheck u)        the lock held, U not ready: the microseconds
;;;;                              after which it may be ready with nobody
;;;;                              waking it (an event of time), 0 for none,
;;;;                              or UNIT-RECHECK-READY when the check itself
;;;;                              made U ready to run immediately without sleep
;;;;                              (requires (os-unit-ready-p u) to be true
;;;;                              under the held lock)
;;;;   (os-unit-begin u)          the lock held, before a turn
;;;;   (os-unit-run u max)        no lock held: run U's code, at most MAX
;;;;                              instructions -> how many. It reads and
;;;;                              writes only U's own state and guest memory
;;;;   (os-unit-end u n)          the lock held, after a turn of N instructions
;;;;                              (where U's calls to the system run)
;;;;   (os-unit-role u)           the CORE:CONCPLAN role (+CC-ROLE-*+) used to pin
;;;;                              unit U's host thread (default +CC-ROLE-COMPUTE+)
;;;;
;;;; Who makes a unit ready (a start, a resume, a write to a channel it waits
;;;; on) calls sched-unit-wake with the lock held.
;;;;
;;;;   (os-stall-dump)            the host mode's loop, the lock held, the
;;;;                              units where they are: the system's dump of
;;;;                              its threads that *SCHED-DUMP* asked for

(in-package :sched)

(declaim (notinline os-setup os-call-p os-call os-call-weak os-weak-allow-p os-step os-step-host os-fault-p os-set-result os-timeout os-pick os-tick
                    os-expire os-next-deadline os-slice-begin os-slice-done os-slice-stop-p os-slice-usec os-host-tick os-exit-p os-busy-p os-idle-run
                    os-units-dispatch os-unit-count os-unit-ready-p os-unit-recheck os-unit-begin os-unit-run os-unit-end os-unit-role
                    os-unit-worker-init os-unit-urgent-p os-unit-urgent-run
                    os-stall-dump os-host-core-limit os-host-quantum os-host-post-turn os-wait-word-ea sched-units-say-plan))

(defun os-setup (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) nil)
(defun os-call-p (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) nil)
(defun os-call (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) 0)
(defconstant os-call-not-weak #x100)       ; os-call-weak ran nothing: the call takes the machine lock
(defun os-call-weak (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) os-call-not-weak)
(defun os-weak-allow-p (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) t)
(defun os-step (slot max)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max) (ignorable slot max))
  1)
(defun os-step-host (slot max)
  "host-mode unlocked guest step (defaults to OS-STEP); may invoke SCHED-HOST-WEAK-ONE directly"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max))
  (os-step slot max))
(defun os-fault-p (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) nil)
(defun os-set-result (slot result)
  (declare (type (unsigned-byte 32) slot result) (ignorable slot result))
  nil)
(defun os-timeout (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) nil)
(defun os-pick () thread-max)
(defun os-tick () nil)
(defun os-expire (now) (declare (type (unsigned-byte 64) now) (ignorable now)) nil)
(defun os-next-deadline () no-deadline)
(defun os-slice-begin () 0)
(defun os-slice-done (slot n mark)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) n mark) (ignorable slot n mark))
  nil)
(defun os-slice-stop-p () nil)
(defun os-slice-usec () 0)
(defun os-host-tick () 1000)
(defun os-exit-p () nil)
(defun os-busy-p () nil)
(defun os-idle-run () 0)
(defun os-stall-dump () nil)
(defun os-units-dispatch () nil)
(defun os-unit-count () unit-max)
(defun os-unit-ready-p (u) (declare (type (unsigned-byte 32) u) (ignorable u)) nil)
(defun os-unit-recheck (u) (declare (type (unsigned-byte 32) u) (ignorable u)) 0)
(defun os-unit-begin (u) (declare (type (unsigned-byte 32) u) (ignorable u)) nil)
(defun os-unit-run (u max)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) max) (ignorable u max))
  0)
(defun os-unit-end (u n)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) n) (ignorable u n))
  nil)
(defun os-unit-role (u)
  (declare (type (unsigned-byte 32) u) (ignorable u))
  +cc-role-compute+)
(defun os-unit-worker-init (w who)
  (declare (type (unsigned-byte 32) w who) (ignorable w who))
  nil)
(defun os-unit-urgent-p (w)
  (declare (type (unsigned-byte 32) w) (ignorable w))
  nil)
(defun os-unit-urgent-run (w)
  (declare (type (unsigned-byte 32) w) (ignorable w))
  nil)
(defun os-host-core-limit () 0)
(defun os-host-quantum (slot default)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) default) (ignorable slot))
  default)
(defun os-host-post-turn (slot)
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)
(defun os-wait-word-ea (slot)
  "guest 32-bit word address monitored during a timed spin wait for SLOT, or 0 for none;
   when nonzero and host-wait-word detects a change before the deadline, sched-host-wait-own
   calls (os-timeout slot) under the lock to end the wait"
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  0)
(defun sched-units-say-plan ()
  "log startup unit-to-worker layout (redefined by DEFINE-UNIT-RUNS when units are declared)"
  nil)
