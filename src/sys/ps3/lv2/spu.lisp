;;;; spu.lisp - the SPUs: a pool of SPU contexts the HLE runs beside the PPU threads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Cell's SPUs run guest SPU programs (src/isa/spu, interpreted) for
;;;; the HLE libraries that use them (cellSpurs, spurs.lisp) and for the
;;;; threads of SPU thread groups (sputhr.lisp). A pool slot
;;;; is one SPU context, its local store and MFC; the library that takes
;;;; one (SPU-ALLOC) loads it and starts it, and the scheduler runs every
;;;; running slot after each PPU slice, for as many instructions as the
;;;; slice ran (sched.lisp): the SPUs keep pace with the PPU. When no PPU
;;;; thread is ready the SPUs run alone, a quantum at a time, and the
;;;; virtual clock moves with them.
;;;;
;;;; A stop (or stopd) ends the SPU's run; the slot's owner decides what it
;;;; means (SPURS-SPU-STOP for a SPURS task). A slot the owner PARKs waits
;;;; for it (a task waiting for a signal) and does not run. An SPU that
;;;; halts (an invalid instruction, a halt instruction, an MFC error) is
;;;; said with its pc and status, and its owner is told.
;;;;
;;;; A reservation store ends a reservation from GETLLAR [CBEPH],
;;;; even before the SPU sleeps and even if the bytes stay the same.
;;;; The pool also compares the line between runs for ordinary stores.
;;;; SPU_RdEventStat reports the loss as SPU_EVENT_LR.
;;;;
;;;; The host mode (XSPE_THREADS=host): each slot is a unit of the thread
;;;; machinery (src/core/sched), its SPU on a host thread of its own. A turn is
;;;; spu-slot-before, then the SPU's code without the machine lock, then
;;;; spu-slot-after: what the SPU asked of its owner, the counts and the
;;;; state change run with the lock, as every PPU thread's call does. The
;;;; deterministic mode runs the same three in a row (spu-run-slot). Only
;;;; the SPU's own thread runs or reads its context while it is running; the
;;;; HLE writes a slot's local store and registers only while it is parked,
;;;; and starts it with spu-go, which wakes its thread (spu-wake).

(in-package :sys.ps3.lv2)

(defconstant spu-max 16)
(defconstant spu-quantum 10000)          ; instructions an SPU runs alone per scheduler turn

(defconstant spu-free 0)
(defconstant spu-running 1)              ; runs on the next turns
(defconstant spu-parked 2)               ; waits for its owner
(defconstant spu-dead 3)                 ; halted; kept for the report until freed

(defconstant spu-owner-none 0)
(defconstant spu-owner-spurs 1)          ; a SPURS task (spurs.lisp)
(defconstant spu-owner-job 2)            ; a job of a SPURS job chain (spursjob.lisp)
(defconstant spu-owner-thread 3)         ; a thread of an SPU thread group (sputhr.lisp)
(defconstant spu-owner-wkl 4)            ; a SPURS instance's SPU, in a game's policy module (spurswkl.lisp)

(declaim (type (simple-array isa.spu:spu (16)) *spu*)
         (type (simple-array (unsigned-byte 8) (16)) *spu-state* *spu-owner*)
         (type (simple-array (unsigned-byte 32) (16)) *spu-tag*)
         (type (unsigned-byte 64) *spu-ran*))
(defparameter *spu* (let ((v (make-array 16))) (dotimes (i 16 v) (setf (aref v i) (isa.spu:make-spu)))))
(defparameter *spu-state* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *spu-owner* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
;; the owner's name for the slot's work (a SPURS task's index in spurs.lisp, a job chain's in spursjob.lisp)
(defparameter *spu-tag* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-ran* 0)                ; SPU instructions run since the reset

(defmacro spu-cpu (slot) `(aref *spu* ,slot))

;; the SPU's decrementer counts by the PPU's time base (ppu-timebase,
;; sched.lisp: the Cell's 79.8 MHz, the virtual clock's on the
;; deterministic scheduler, the host's on host threads)
(defun isa.spu:spu-timebase (cpu)
  (declare (type isa.spu:spu cpu) (ignore cpu))
  (ppu-timebase))

(defun spu-clear (cpu)
  "an SPU context as after a reset: registers, LS, MFC and channels zero, not running"
  (declare (type isa.spu:spu cpu))
  (dotimes (i 128) (setf (aref (isa.spu:spu-gpr cpu) i) 0))
  (dotimes (i 262144) (setf (aref (isa.spu:spu-ls cpu) i) 0))
  (setf (isa.spu:spu-pc cpu) 0 (isa.spu:spu-npc cpu) 0 (isa.spu:spu-fpscr cpu) 0 (isa.spu:spu-srr0 cpu) 0
        (isa.spu:spu-ie cpu) 0 (isa.spu:spu-dec-tb cpu) 0 (isa.spu:spu-dec-frozen cpu) 0
        (isa.spu:spu-status cpu) 0 (isa.spu:spu-stop-code cpu) 0 (isa.spu:spu-wait-ch cpu) 0
        (isa.spu:spu-event-stat cpu) 0 (isa.spu:spu-event-mask cpu) 0
        (isa.spu:spu-sig1 cpu) 0 (isa.spu:spu-sig1-count cpu) 0 (isa.spu:spu-sig2 cpu) 0
        (isa.spu:spu-sig2-count cpu) 0 (isa.spu:spu-dec cpu) 0
        (isa.spu:spu-in-mbox-count cpu) 0 (isa.spu:spu-out-mbox-count cpu) 0
        (isa.spu:spu-out-intr-mbox-count cpu) 0
        (isa.spu:spu-mfc-tag-mask cpu) 0 (isa.spu:spu-mfc-tag-update cpu) 0 (isa.spu:spu-mfc-tag-req cpu) 0
        (isa.spu:spu-mfc-tag-busy cpu) 0 (isa.spu:spu-mfc-stall-stat cpu) 0
        (isa.spu:spu-mfc-atomic-stat cpu) 0 (isa.spu:spu-mfc-atomic-count cpu) 0
        (isa.spu:spu-mfc-error cpu) 0 (isa.spu:spu-mfc-qcount cpu) 0 (isa.spu:spu-llr-valid cpu) 0)
  nil)

;; the SPU printf server's callbacks (_sys_spu_printf_initialize): attach
;; group, detach group, attach thread, detach thread
(declaim (type (simple-array (unsigned-byte 32) (4)) *spu-printf-cb*))
(defparameter *spu-printf-cb* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))

;; sys_spu_initialize's raw SPU count (no raw SPU is ever made here)
(declaim (type (unsigned-byte 32) *spu-max-raw*))
(defparameter *spu-max-raw* 0)

;; the wait for a lost reservation and proved DMA-poll waits on host threads
(defconstant spu-no-line #xFFFFFFFFFFFFFFFF)
(defconstant +spu-line-watch-max+ 16)   ; max 128-byte watched lines per SPU slot (1 for LR, up to 16 for wait-turn)
(defconstant +spu-watch-none+ 0)
(defconstant +spu-watch-lr+ 1)          ; sleeping on SPU_RdEventStat waiting for SPU_EVENT_LR
(defconstant +spu-watch-turn+ 2)        ; sleeping on a proved wait-turn (spuwaits.lisp)
(declaim (type (simple-array (unsigned-byte 64) (256)) *spu-line-watch*)
         (type (simple-array (unsigned-byte 8) (16)) *spu-line-watch-n* *spu-line-watch-kind*
               *spu-wait-sleeping* *spu-wait-want-sleep*)
         (type (simple-array (unsigned-byte 64) (16)) *spu-line-looked* *spu-ls-gen*
               *spu-lr-spin-budget* *spu-lr-spin-hit-ns*)
         (type (simple-array (unsigned-byte 8) (16)) *spu-lr-spin-way*)
         (type (simple-array (unsigned-byte 32) (16)) *spu-lr-spin-mhz* *spu-lr-spin-hits-turn*)
         (type (unsigned-byte 32) *spu-line-watching*)
         (type (unsigned-byte 64) *spu-line-wakes* *spu-wait-wakes* *spu-line-late* *spu-line-late-most* *spu-lr-spin-hits*))
(defparameter *spu-line-watch* (make-array 256 :element-type '(unsigned-byte 64) :initial-element spu-no-line)
  "by SPU slot (stride +spu-line-watch-max+): 128-byte lines watched while sleeping, or SPU-NO-LINE")
(defparameter *spu-line-watch-n* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
  "by SPU slot: count of active lines in *spu-line-watch*")
(defparameter *spu-line-watch-kind* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
  "by SPU slot: +spu-watch-none+, +spu-watch-lr+, or +spu-watch-turn+")
(defparameter *spu-wait-sleeping* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
  "by SPU slot: 1 while sleeping after a proved wait-turn (spuwaits.lisp; written only under sched_lock)")
(defparameter *spu-wait-want-sleep* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
  "by SPU slot: worker-private request set unlocked by spu-wait-try-host and committed in spu-slot-after")
(defparameter *spu-ls-gen* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "by SPU slot: the PPU's and the HLE's writes into SLOT's local store, counted with the machine lock held; another
   SPU's are *spu-far-hi*'s")
(defparameter *spu-line-watching* 0 "how many slots watch at least one line")
(defparameter *spu-line-wakes* 0 "the sleeps for a lost reservation that a store ended")
(defparameter *spu-wait-wakes* 0 "SPU host-thread proved wait sleeps woken by store/LS/wake")
(defparameter *spu-lr-spin-budget* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "by SPU slot: CONCPLAN-priced lock-free spin budget (ns) snapshot for the current turn")
(defparameter *spu-lr-spin-hit-ns* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "by SPU slot: elapsed ns of the last lock-free spin hit during the current turn (0 if none)")
(defparameter *spu-lr-spin-way* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
  "by SPU slot: WAIT-WAY- spin mechanism snapshot for the current turn")
(defparameter *spu-lr-spin-mhz* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
  "by SPU slot: declared TSC MHz snapshot for the current turn")
(defparameter *spu-lr-spin-hits-turn* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
  "by SPU slot: number of lock-free spin hits accumulated during the current turn")
(defparameter *spu-lr-spin-hits* 0 "SPU stalls/wait-turns resolved lock-free without taking sched_lock")
;; A store that wakes nobody is a wake that is lost: the sleeper finds the change at its next look by the clock
;; (spu-recheck-usec), and only these say so
(defparameter *spu-line-looked* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "by SPU slot: when it looked last at the lines it sleeps on, microseconds")
(defparameter *spu-line-late* 0 "the sleeps for a lost reservation that no store ended: a look by the clock did")
(defparameter *spu-line-late-most* 0 "the longest that one of them can have been late, microseconds")

;; Hooks defined in spuwaits.lisp (loaded right after this file)
(declaim (notinline spu-wait-reset spu-wait-slot-clear spu-wait-clear-pending spu-wait-try-det spu-wait-try-host
                    spu-wait-wake-needed-p spu-wait-watch-fill spu-wait-dec-tracked-p spu-wait-dec-usec
                    spu-wait-wake-external spu-wait-fold-stats spu-wait-refresh-dec))
(defun spu-wait-reset () nil)
(defun spu-wait-slot-clear (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
(defun spu-wait-clear-pending (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
(defun spu-wait-try-det (slot cpu budget)
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (type (unsigned-byte 64) budget)
           (ignore slot cpu budget))
  0)
(defun spu-wait-try-host (slot cpu budget)
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (type (unsigned-byte 64) budget)
           (ignore slot cpu budget))
  0)
(defun spu-wait-wake-needed-p (slot cpu)
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (ignore slot cpu))
  t)
(defun spu-wait-watch-fill (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) 0)
(defun spu-wait-dec-tracked-p (slot cpu)
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (ignore slot cpu))
  nil)
(defun spu-wait-dec-usec (slot cpu)
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (ignore slot cpu))
  1000)
(defun spu-wait-wake-external (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
(defun spu-wait-fold-stats (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
(defun spu-wait-refresh-dec (slot cpu)
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (ignore slot cpu))
  nil)

(defun spu-line-unwatch (slot)
  "SLOT's SPU sleeps on no line (the machine lock held)"
  (declare (type (unsigned-byte 32) slot))
  (let ((n (aref *spu-line-watch-n* slot)))
    (declare (type (unsigned-byte 32) n))
    (unless (= n 0)
      (setf (aref *spu-line-watch-n* slot) 0
            (aref *spu-line-watch-kind* slot) +spu-watch-none+)
      (let ((wbase (* slot +spu-line-watch-max+)))
        (declare (type (unsigned-byte 32) wbase))
        (dotimes (k n) (setf (aref *spu-line-watch* (+ wbase k)) spu-no-line)))
      (setq *spu-line-watching* (- *spu-line-watching* 1))))
  nil)

(defun spu-wait-loaded ()
  "Clear all transient SPU line watches and wait-turn state after loading a save state."
  (dotimes (i 256) (setf (aref *spu-line-watch* i) spu-no-line))
  (dotimes (i spu-max)
    (setf (aref *spu-line-watch-n* i) 0
          (aref *spu-line-watch-kind* i) +spu-watch-none+
          (aref *spu-wait-sleeping* i) 0
          (aref *spu-wait-want-sleep* i) 0
          (aref *spu-ls-gen* i) 0))
  (setq *spu-line-watching* 0)
  (spu-wait-reset)
  nil)

(defun spu-reset ()
  (setq *spu-ran* 0 *spu-max-raw* 0)
  (dotimes (i 4) (setf (aref *spu-printf-cb* i) 0))
  (dotimes (i 256) (setf (aref *spu-line-watch* i) spu-no-line))
  (dotimes (i spu-max)
    (setf (aref *spu-state* i) spu-free (aref *spu-owner* i) spu-owner-none (aref *spu-tag* i) 0
          (aref *spu-line-watch-n* i) 0 (aref *spu-line-watch-kind* i) +spu-watch-none+
          (aref *spu-wait-sleeping* i) 0 (aref *spu-wait-want-sleep* i) 0 (aref *spu-ls-gen* i) 0
          (aref *spu-lr-spin-budget* i) 0 (aref *spu-lr-spin-hit-ns* i) 0
          (aref *spu-lr-spin-way* i) 0 (aref *spu-lr-spin-mhz* i) 0
          (aref *spu-lr-spin-hits-turn* i) 0
          (aref *rsx-spu-count* i) 0))
  (setq *spu-line-watching* 0 *spu-line-wakes* 0 *spu-wait-wakes* 0 *spu-line-late* 0 *spu-line-late-most* 0 *spu-lr-spin-hits* 0
        *rsx-spu-owed* 0 *rsx-spu-since* 0 *rsx-spu-waits* 0 *rsx-spu-gaveup* 0
        *rsx-spu-wait-most* 0 *rsx-spu-gaveup-most* 0 *rsx-spu-gaveup-slots* 0
        *rsx-spu-gaveup-last-mask* 0 *rsx-spu-wait-limit-us* 0)
  (spu-wait-reset))

(defun spu-alloc (owner tag)
  "a free slot, cleared, for OWNER's work TAG -> the slot, or SPU-MAX when every SPU is taken"
  (declare (type (unsigned-byte 8) owner) (type (unsigned-byte 32) tag))
  (dotimes (i spu-max spu-max)
    (when (= (aref *spu-state* i) spu-free)
      (spu-clear (spu-cpu i))
      (spu-wait-slot-clear i)
      (spu-ls-changed i 0 #x40000)
      (setf (aref *spu-state* i) spu-parked (aref *spu-owner* i) owner (aref *spu-tag* i) tag)
      (return i))))

(defun spu-release (slot)
  (declare (type (unsigned-byte 32) slot))
  (spu-line-unwatch slot)
  (spu-wait-slot-clear slot)
  (setf (aref *spu-state* slot) spu-free (aref *spu-owner* slot) spu-owner-none (aref *spu-tag* slot) 0))

(defmacro spu-shared-stripe (ea &body body)
  "BODY with the stripe of EA's line, in a build that has stripes (spu-cas)"
  (if (build-has :spu-cas) `(line-locked ,ea ,@body) `(progn ,@body)))

;; (spu-shared-line ea body...): BODY with the stripe of the 128-byte line
;; holding EA taken, in a build whose SPUs run beside the HLE (spu-cas): for
;; the HLE's read-modify-writes of guest memory that SPU code updates with
;; getllar and putllc (a queue's or a flag's control words, a taskset's
;; bits), which a putllc of a running SPU would otherwise lose or undo
(defmacro spu-shared-line (ea &body body)
  (if (build-has :spu-cas)
      (let ((line (gensym "LINE")) (h0 (gensym "H0")) (r (gensym "R")) (chg (gensym "CHG")))
        ;; Only commit and wake watchers when the 128-byte line actually mutated.
        `(let ((,line (logand (wrap 64 ,ea) (lognot 127)))
               (,chg 0))
           (declare (type (unsigned-byte 64) ,line) (type (unsigned-byte 8) ,chg))
           (let ((,r (line-locked ,line
                       (let* ((,h0 (host-mem-hash (wrap 32 ,line) 128))
                              (,r (progn ,@body)))
                         (declare (type (unsigned-byte 64) ,h0))
                         (when (/= (host-mem-hash (wrap 32 ,line) 128) ,h0)
                           (setq ,chg 1)
                           (core::line-committed ,line))
                         ,r))))
             (when (= ,chg 1) (line-stored ,line))
             ,r)))
      `(progn ,@body)))

(defun spu-wake (slot)
  "SLOT may have work again (a start, a write to a channel it waits on): its
   host thread looks again (the host mode)"
  (declare (type (unsigned-byte 32) slot))
  (when (= (aref *spu-wait-sleeping* slot) 1)
    (setf (aref *spu-wait-sleeping* slot) 0)
    (spu-line-unwatch slot)
    (setq *spu-wait-wakes* (wrap 64 (+ *spu-wait-wakes* 1))))
  (sched-unit-wake slot))

(defun spu-go (slot pc)
  "start or resume SLOT at LS address PC"
  (declare (type (unsigned-byte 32) slot pc))
  (spu-wait-clear-pending slot)
  (isa.spu:spu-start (spu-cpu slot) pc)
  (setf (aref *spu-state* slot) spu-running)
  (spu-wake slot))

(defun spu-park (slot)
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *spu-wait-sleeping* slot) 0
        (aref *spu-wait-want-sleep* slot) 0)
  (spu-wait-clear-pending slot)
  (spu-line-unwatch slot)
  (setf (aref *spu-state* slot) spu-parked))

;; Every write of the HLE into the local store of a slot (a job's code and
;; its parameters, the codec's output, a cleared slot) goes through the
;; functions below, which end with this, once per write, with its range.
;; Nothing here: a recompiler that keeps blocks of LS code redefines it to
;; see the writes that change them (src/rec, lcode.lisp). The SPU's own
;; writes reach it through the local store's write hook (defmem spu).
(declaim (notinline spu-ls-changed))
(defun spu-ls-changed (slot addr nbytes)
  (declare (type (unsigned-byte 32) slot addr nbytes) (ignore slot addr nbytes))
  nil)

(defun spu-ls-note-write (slot)
  "Record a host/HLE write into SLOT's local store without taking locks (safe under LINE)."
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *spu-ls-gen* slot) (wrap 64 (+ (aref *spu-ls-gen* slot) 1)))
  nil)

(defun spu-ls-external-wrote (slot)
  "An external writer (PPU/peer SPU, outside LINE) modified SLOT's local store: bump generation and wake any proved wait-turn sleep."
  (declare (type (unsigned-byte 32) slot))
  (spu-ls-note-write slot)
  (order-accesses :sl)
  (spu-wait-wake-external slot)
  nil)

(defun spu-ls-u32 (slot addr)
  (declare (type (unsigned-byte 32) slot addr))
  (isa.spu:spu-ls-load (spu-cpu slot) addr 4))

(defun spu-ls-put16 (slot addr v)
  (declare (type (unsigned-byte 32) slot addr v))
  (isa.spu:spu-ls-store (spu-cpu slot) addr 2 (ldb (byte 16 0) v))
  (spu-ls-changed slot addr 2)
  (spu-ls-note-write slot))

(defun spu-ls-put32 (slot addr v)
  (declare (type (unsigned-byte 32) slot addr v))
  (isa.spu:spu-ls-store (spu-cpu slot) addr 4 v)
  (spu-ls-changed slot addr 4)
  (spu-ls-note-write slot))

(defun spu-ls-put64 (slot addr v)
  (declare (type (unsigned-byte 32) slot addr) (type (unsigned-byte 64) v))
  (isa.spu:spu-ls-store (spu-cpu slot) addr 8 v)
  (spu-ls-changed slot addr 8)
  (spu-ls-note-write slot))

(defun spu-ls-from-mem (slot lsa ea n)
  "copy N bytes of guest memory at EA to the LS of SLOT at LSA"
  (declare (type (unsigned-byte 32) slot lsa ea n))
  (let ((ls (isa.spu:spu-ls (spu-cpu slot))))
    (dotimes (i n) (setf (aref ls (logand (+ lsa i) #x3FFFF)) (mem-read 8 (+ ea i)))))
  (spu-ls-changed slot lsa n)
  (spu-ls-note-write slot))

(defun spu-reg-word (slot r)
  "the preferred word of register R of SLOT"
  (declare (type (unsigned-byte 32) slot r))
  (ldb (byte 32 96) (aref (isa.spu:spu-gpr (spu-cpu slot)) r)))

(defun spu-set-reg-word (slot r v)
  "register R of SLOT holds V in its preferred word, zero elsewhere"
  (declare (type (unsigned-byte 32) slot r v))
  (setf (aref (isa.spu:spu-gpr (spu-cpu slot)) r) (ash v 96)))

(defun spu-set-reg (slot r v)
  (declare (type (unsigned-byte 32) slot r) (type (unsigned-byte 128) v))
  (setf (aref (isa.spu:spu-gpr (spu-cpu slot)) r) v))

;; [CBEPH] GETLLAR / lwarx / ldarx capture the 128-byte stripe's lock-free
;; 64-bit generation counter (line_stripe[4096].gen). Any committing store
;; (stwcx., stdcx., putllc, putlluc, DMA put) bumps that stripe's generation
;; atomically in O(1), with no global mutex and no scan over CPU contexts.
(defvar *ref-line-gen* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))

(defhost host-line-gen ((ea (unsigned-byte 64))) (unsigned-byte 64)
  (let ((idx (logand (ash ea -7) 4095)))
    (declare (type (unsigned-byte 32) idx))
    (wrap 64 (+ (aref *ref-line-gen* idx) 1))))

(defhost host-line-bump ((ea (unsigned-byte 64))) (unsigned-byte 64)
  (let* ((idx (logand (ash ea -7) 4095))
         (next (wrap 64 (+ (aref *ref-line-gen* idx) 1))))
    (declare (type (unsigned-byte 32) idx) (type (unsigned-byte 64) next))
    (setf (aref *ref-line-gen* idx) next)
    (wrap 64 (1+ next))))

(lock-free-hosts host-line-gen host-line-bump)

(defun isa.spu::mfc-reserve (cpu line)
  (declare (type isa.spu:spu cpu) (type (unsigned-byte 32) line))
  (setf (isa.spu::spu-llr-monitor cpu) (wrap 32 (host-line-gen line)))
  nil)

(defun isa.spu::mfc-reserved-p (cpu)
  (declare (type isa.spu:spu cpu))
  (and (= (isa.spu:spu-llr-valid cpu) 1)
       (= (isa.spu::spu-llr-monitor cpu) (wrap 32 (host-line-gen (isa.spu:spu-llr-ea cpu))))))

(defun isa.ppc::ppc-reserve (cpu line)
  (declare (type ppu cpu) (type (unsigned-byte 64) line))
  (setf (isa.ppc::ppu-reserve-monitor cpu) (host-line-gen line))
  nil)

(defun isa.ppc::ppc-reserved-p (cpu)
  (declare (type ppu cpu))
  (and (= (isa.ppc:ppu-reserve-valid cpu) 1)
       (= (isa.ppc::ppu-reserve-monitor cpu) (host-line-gen (isa.ppc:ppu-reserve-addr cpu)))))

(defun core::line-committed (ea)
  (declare (type (unsigned-byte 64) ea))
  (host-line-bump ea)
  nil)

(defun spu-lose-reservation (cpu)
  (declare (type isa.spu:spu cpu))
  (setf (isa.spu:spu-llr-valid cpu) 0
        (isa.spu:spu-event-stat cpu) (logior (isa.spu:spu-event-stat cpu) isa.spu:+spu-event-lr+))
  nil)

(defun spu-line-lost (cpu)
  "A store bumped the line's stripe generation or the bytes changed (SPU_EVENT_LR)."
  (declare (type isa.spu:spu cpu))
  (when (= (isa.spu:spu-llr-valid cpu) 1)
    (when (or (not (isa.spu::mfc-reserved-p cpu))
              (not (isa.spu::mfc-line-same cpu (isa.spu:spu-llr-ea cpu))))
      (spu-lose-reservation cpu))))

;;; ---- the wait for a lost reservation, on host threads ---------------------------------------
;;;; An SPU that reads SPU_RdEventStat with nothing pending sleeps until an
;;;; event comes, and one of them is the loss of its reservation
;;;; (SPU_EVENT_LR): another processor stored into the line. In the
;;;; deterministic mode it sees that at its next turn (spu-slot-before). On
;;;; host threads its thread sleeps, and nobody would tell it: so before it
;;;; sleeps it names the line it waits on (spu-line-watch), and every
;;;; reservation store, which takes the line's stripe (the PPU's stwcx. and
;;;; stdcx., another SPU's putllc and putlluc, the HLE's spu-shared-line and
;;;; cellSync), looks for a watcher of its line once the stripe is let go and
;;;; wakes it (line-stored, core's hook). The watch is set, and the line
;;;; checked under the stripe. An earlier store has cleared the monitor.
;;;; A later store finds the watch after it releases the stripe. An SPU's
;;;; put takes no stripe but looks for a watcher too, once its bytes are
;;;; written (bytes-stored). A PPU thread's plain store wakes nobody; the
;;;; look of spu-recheck-usec stays for it.

(defun spu-line-begin (slot)
  "SLOT's turn begins (the machine lock held): it sleeps on no line. The watch still set and the reservation gone, its
   line changed and no store woke it"
  (declare (type (unsigned-byte 32) slot))
  (let ((kind (aref *spu-line-watch-kind* slot))
        (cpu (spu-cpu slot)))
    (declare (type (unsigned-byte 8) kind))
    (cond ((and (= kind +spu-watch-lr+) (= (isa.spu:spu-llr-valid cpu) 0))
           (let ((dt (wrap 64 (- (host-sched-usec) (aref *spu-line-looked* slot)))))
             (declare (type (unsigned-byte 64) dt))
             (setq *spu-line-late* (wrap 64 (+ *spu-line-late* 1))
                   *spu-line-late-most* (max *spu-line-late-most* dt))
             (when (sched-host-mode-p)
               (sched-conc-observe-wait (sched-conc-unit-wait-kind slot) (* 1000 (min dt #xFFFFFFFF)) 1))))
          ((= kind +spu-watch-turn+)
           (let ((dt (wrap 64 (- (host-sched-usec) (aref *spu-line-looked* slot)))))
             (declare (type (unsigned-byte 64) dt))
             (when (sched-host-mode-p)
               (sched-conc-observe-wait (sched-conc-unit-wait-kind slot) (* 1000 (min dt #xFFFFFFFF)) 1)))))
    (setf (aref *spu-wait-sleeping* slot) 0)
    (spu-line-unwatch slot)
    (spu-wait-refresh-dec slot cpu))
  nil)

(defun spu-line-watch (slot)
  "SLOT's SPU, not ready, is about to sleep (the machine lock held): when it
   waits on a proved DMA-poll turn, or on SPU_RdEventStat (or has interrupts
   enabled) with SPU_EVENT_LR unmasked and a valid reservation, stores to its
   watched lines wake it from now on -> T when one has changed already (it is
   ready)"
  (declare (type (unsigned-byte 32) slot))
  (let ((cpu (spu-cpu slot)))
    (when (/= (aref *spu-line-watch-n* slot) 0)
      (spu-line-unwatch slot))
    (cond ((and (= (aref *spu-state* slot) spu-running)
                (= (aref *spu-wait-sleeping* slot) 1))
           (setf (aref *spu-line-looked* slot) (host-sched-usec))
           (let ((n (spu-wait-watch-fill slot)))
             (declare (type (unsigned-byte 32) n))
             (when (> n 0)
               (order-accesses :ss)
               (setf (aref *spu-line-watch-kind* slot) +spu-watch-turn+
                     (aref *spu-line-watch-n* slot) (wrap 8 n))
               (order-accesses :ss)
               (setq *spu-line-watching* (+ *spu-line-watching* 1))))
           ;; order watch / sleeping publication before re-checking memory and *spu-ls-gen*
           ;; against concurrent line-stored / bytes-stored / spu-ls-external-wrote
           (order-accesses :sl)
           (cond ((spu-wait-wake-needed-p slot cpu)
                  (setf (aref *spu-wait-sleeping* slot) 0)
                  (spu-line-unwatch slot)
                  (spu-wait-refresh-dec slot cpu)
                  t)
                 (t nil)))
          ((and (= (aref *spu-state* slot) spu-running)
                (logtest (isa.spu:spu-status cpu) isa.spu:+spu-waiting+)
                (or (= (isa.spu:spu-wait-ch cpu) 0) (= (isa.spu:spu-ie cpu) 1))
                (= (isa.spu:spu-llr-valid cpu) 1)
                (logtest (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+))
           (let ((line (isa.spu:spu-llr-ea cpu))
                 (wbase (* slot +spu-line-watch-max+)))
             (declare (type (unsigned-byte 64) line) (type (unsigned-byte 32) wbase))
             (setf (aref *spu-line-looked* slot) (host-sched-usec))
             (spu-shared-stripe line
               (setf (aref *spu-line-watch* wbase) line)
               (order-accesses :ss)
               (setf (aref *spu-line-watch-kind* slot) +spu-watch-lr+
                     (aref *spu-line-watch-n* slot) 1)
               (order-accesses :ss)
               (setq *spu-line-watching* (+ *spu-line-watching* 1))
               ;; a put takes no stripe (bytes-stored): it sees this watch, or the look below sees its bytes
               (order-accesses :sl)
               (spu-line-lost cpu)
               0))
           (cond ((= (isa.spu:spu-llr-valid cpu) 0) (spu-line-unwatch slot) t)
                 (t nil)))
          (t nil))))

(defun spu-line-watches-p (slot line)
  "Under sched_lock: T when SLOT currently watches 128-byte LINE."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) line))
  (let ((n (aref *spu-line-watch-n* slot))
        (wbase (* slot +spu-line-watch-max+)))
    (declare (type (unsigned-byte 32) n wbase))
    (dotimes (k n nil)
      (when (= (aref *spu-line-watch* (+ wbase k)) line)
        (return t)))))

(defun spu-line-woken (slot line)
  "Check the watch again with the machine lock held. SLOT could have
   started another wait while the store waited for the lock."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) line))
  (when (spu-line-watches-p slot line)
    (let ((kind (aref *spu-line-watch-kind* slot))
          (cpu (spu-cpu slot)))
      (declare (type (unsigned-byte 8) kind))
      (cond ((= kind +spu-watch-lr+)
             ;; An old notification may reach a new reservation of this line.
             (spu-line-lost cpu)
             (when (= (isa.spu:spu-llr-valid cpu) 0)
               (let ((dt (wrap 64 (- (host-sched-usec) (aref *spu-line-looked* slot)))))
                 (declare (type (unsigned-byte 64) dt))
                 (when (sched-host-mode-p)
                   (sched-conc-observe-wait (sched-conc-unit-wait-kind slot) (* 1000 (min dt #xFFFFFFFF)) 1)))
               (spu-line-unwatch slot)
               (setq *spu-line-wakes* (wrap 64 (+ *spu-line-wakes* 1)))
               (sched-unit-wake slot)))
            ((= kind +spu-watch-turn+)
             (let ((dt (wrap 64 (- (host-sched-usec) (aref *spu-line-looked* slot)))))
               (declare (type (unsigned-byte 64) dt))
               (when (sched-host-mode-p)
                 (sched-conc-observe-wait (sched-conc-unit-wait-kind slot) (* 1000 (min dt #xFFFFFFFF)) 1)))
             (setf (aref *spu-wait-sleeping* slot) 0)
             (spu-line-unwatch slot)
             (setq *spu-wait-wakes* (wrap 64 (+ *spu-wait-wakes* 1)))
             (sched-unit-wake slot)))))
  nil)

(defun spu-lines-stored (first last)
  "wake who sleeps on a line that starts from FIRST to LAST"
  (declare (type (unsigned-byte 64) first last))
  ;; order *spu-line-watching* check before *spu-line-watch-n* reads on weakly-ordered hosts (AArch64)
  (order-accesses :ll)
  (dotimes (slot spu-max)
    (let ((n (min (aref *spu-line-watch-n* slot) +spu-line-watch-max+)))
      (declare (type (unsigned-byte 32) n))
      (when (> n 0)
        (order-accesses :ll)
        (let ((wbase (* slot +spu-line-watch-max+)))
          (declare (type (unsigned-byte 32) wbase))
          (dotimes (k n)
            (let ((line (aref *spu-line-watch* (+ wbase k))))
              (declare (type (unsigned-byte 64) line))
              (when (and (/= line spu-no-line) (<= first line) (<= line last))
                (if (= (host-sched-held) 1)
                    (spu-line-woken slot line)
                    (progn (sched-lock-enter +sched-lc-unit-wake+)
                           (spu-line-woken slot line)
                           (sched-lock-leave)))
                (return))))))))
  nil)

(defun hle-retry-lines-stored (first last)
  "wake PPU threads waiting in WAIT-RETRY whose guest object lies in [FIRST, LAST]"
  (declare (type (unsigned-byte 64) first last))
  (if (= (host-sched-held) 1)
      (hle-retry-wake-range first last)
      (progn (sched-lock-enter +sched-lc-unit-wake+)
             (when (> *hle-retry-waiting* 0)
               (hle-retry-wake-range first last))
             (sched-lock-leave)))
  nil)

(defun line-stored (ea)
  "A reservation store or possible HLE write touched EA."
  (declare (type (unsigned-byte 64) ea))
  (ll-note-store ea)
  ;; order guest store / stripe unlock before reading *spu-line-watching* on weakly-ordered hosts (AArch64)
  (order-accesses :sl)
  (let ((line (logand ea (lognot 127))))
    (declare (type (unsigned-byte 64) line))
    (unless (= *spu-line-watching* 0)
      (spu-lines-stored line line))
    (unless (= *hle-retry-waiting* 0)
      (hle-retry-lines-stored line (+ line 127))))
  nil)

(defun bytes-stored (ea bytes)
  "An SPU's put wrote BYTES from EA. Bump each touched 128-byte stripe's generation so equal-value
   DMA puts break reservations [CBEPH], order against spu-line-watch, and wake watchers."
  (declare (type (unsigned-byte 64) ea bytes))
  (when (> bytes 0)
    (let ((first (logand ea (lognot 127)))
          (last (logand (+ ea bytes -1) (lognot 127))))
      (declare (type (unsigned-byte 64) first last))
      (let ((cur first))
        (declare (type (unsigned-byte 64) cur))
        (loop while (<= cur last) do
          (host-line-bump cur)
          (setq cur (+ cur 128))))
      (order-accesses :sl)
      (unless (= *spu-line-watching* 0)
        (spu-lines-stored first last))
      (unless (= *hle-retry-waiting* 0)
        (hle-retry-lines-stored first (+ last 127)))))
  nil)

(defun spu-report-halt (slot)
  (declare (type (unsigned-byte 32) slot))
  (let ((cpu (spu-cpu slot)))
    (lib:say 1 "spu " (udec slot) ": halted at pc " (hex (isa.spu:spu-pc cpu) 5) ", status "
             (hex (isa.spu:spu-status cpu) 4) ", MFC error " (hex (isa.spu:spu-mfc-error cpu) 4))
    (when (and (>= lib:*fmt-verbose* 1) (/= (isa.spu:spu-mfc-error cpu) 0))
      (host-write-string "spu ") (host-write-udec slot) (host-write-string ": MFC ")
      (isa.spu:mfc-error-say cpu)
      (host-newline))
    ;; no command refused: a compare of the program's own, an assertion of it more often than not
    (when (and (>= lib:*fmt-verbose* 1) (= (isa.spu:spu-mfc-error cpu) 0)) (isa.spu:spu-halt-say cpu))))

;; SLOT's SPU for at most BUDGET instructions -> how many ran: the
;; interpreter here; a recompiler of SPU code redefines it (src/rec)
(declaim (notinline spu-exec-slice))
(defun spu-exec-slice (slot cpu budget)
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (type (unsigned-byte 64) budget)
           (ignore slot))
  (isa.spu:spu-run cpu budget))

;; what other SPUs wrote into SLOT's local store since its last turn (sputhr.lisp, MFC-SPU-SPACE): one range over
;; all of it, empty when HI is 0. Written by their host threads and read by SLOT's, with the stripe of the slot.
(declaim (type (simple-array (unsigned-byte 32) (16)) *spu-far-lo* *spu-far-hi*))
(defparameter *spu-far-lo* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *spu-far-hi* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

(defun spu-far-wrote (slot at size)
  "SIZE bytes at AT of SLOT's local store came from another SPU"
  (declare (type (unsigned-byte 32) slot at size))
  (spu-shared-stripe (* slot 128)
    (setf (aref *spu-far-lo* slot) (if (= (aref *spu-far-hi* slot) 0) at (min at (aref *spu-far-lo* slot)))
          (aref *spu-far-hi* slot) (max (+ at size) (aref *spu-far-hi* slot)))
    0)
  (order-accesses :sl)
  (spu-wait-wake-external slot)
  nil)

(defun spu-far-told (slot)
  "SLOT's recompiler hears of what came into its local store from other SPUs"
  (declare (type (unsigned-byte 32) slot))
  (unless (= (aref *spu-far-hi* slot) 0)
    (let ((lo 0) (hi 0))
      (declare (type (unsigned-byte 32) lo hi))
      (spu-shared-stripe (* slot 128)
        (setq lo (aref *spu-far-lo* slot) hi (aref *spu-far-hi* slot))
        (setf (aref *spu-far-hi* slot) 0)
        0)
      (when (> hi lo) (isa.spu::spu-mem-wrote (spu-cpu slot) lo (- hi lo)))))
  nil)

(defun spu-slot-before (slot)
  "before a turn of SLOT's SPU: what other SPUs wrote into it, the reservation it may have lost, what it
   wrote for its owner, and its CONCPLAN-priced lock-free SPU_EVENT_LR spin parameters"
  (declare (type (unsigned-byte 32) slot))
  (spu-far-told slot)
  (spu-line-lost (spu-cpu slot))
  (spu-owner-events slot)
  (when (sched-host-mode-p)
    (setf (aref *spu-lr-spin-budget* slot) (sched-conc-sync-spin-budget (sched-conc-unit-wait-kind slot))
          (aref *spu-lr-spin-way* slot) (if (> (ccrt-mwait-turn-ns *sched-conc-table*) 0)
                                            wait-way-spin-mwaitx
                                            wait-way-spin-pause)
          (aref *spu-lr-spin-mhz* slot) (wait-price (sched::guest-timeout) :mhz)
          (aref *spu-lr-spin-hit-ns* slot) 0
          (aref *spu-lr-spin-hits-turn* slot) 0))
  nil)

(defun spu-lr-spin-wait (slot cpu)
  "Lock-free bounded spin (CONCPLAN-priced) when SLOT's SPU stalled on SPU_RdEventStat waiting for
   SPU_EVENT_LR, avoiding sched_lock + cond_timedwait on short reservation waits -> T when woken."
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (when (and (= *watch-len* 0)
             (logtest (isa.spu:spu-status cpu) isa.spu:+spu-waiting+)
             (= (isa.spu:spu-wait-ch cpu) 0)
             (= (isa.spu:spu-llr-valid cpu) 1)
             (logtest (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-lr+))
    (let ((budget (aref *spu-lr-spin-budget* slot))
          (way (aref *spu-lr-spin-way* slot))
          (mhz (aref *spu-lr-spin-mhz* slot)))
      (declare (type (unsigned-byte 64) budget) (type (unsigned-byte 8) way) (type (unsigned-byte 32) mhz))
      (when (> budget 0)
        (let* ((left budget) (spent 0) (llr (isa.spu:spu-llr-data cpu))
               (w0 (logior (ash (aref llr 0) 24) (ash (aref llr 1) 16)
                           (ash (aref llr 2) 8) (aref llr 3))))
          (declare (type (unsigned-byte 64) left spent) (type (unsigned-byte 32) w0))
          (loop
            (spu-line-lost cpu)
            (when (or (/= (isa.spu::spu-events cpu) 0) (isa.spu:spu-interrupt-pending cpu))
              (setf (aref *spu-lr-spin-hit-ns* slot) (max 1 spent)
                    (aref *spu-lr-spin-hits-turn* slot) (+ (aref *spu-lr-spin-hits-turn* slot) 1))
              (return-from spu-lr-spin-wait t))
            (when (or (= left 0) (= mhz 0))
              (return-from spu-lr-spin-wait nil))
            (let ((slice (min left 500))
                  (ea (isa.spu:spu-llr-ea cpu)))
              (declare (type (unsigned-byte 64) slice) (type (unsigned-byte 32) ea))
              (without-lock (machine)
                (host-wait-word ea w0 slice way mhz))
              (setq left (- left slice) spent (+ spent slice))))))))
  nil)

(defun spu-slot-run (slot budget)
  "SLOT's SPU for at most BUDGET instructions -> how many ran. At the entry of our flash codec (codec.lisp) the frame is
   decoded and it goes on"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) budget))
  (let ((cpu (spu-cpu slot)) (n 0))
    (declare (type (unsigned-byte 64) n))
    (when (and (= *watch-len* 0) (not (sched-host-mode-p)))
      (isa.spu:spu-resume cpu)
      (setq n (spu-wait-try-det slot cpu budget)))
    (loop
      (when (< n budget)
        (setq n (+ n (if (= *watch-len* 0)
                         (spu-exec-slice slot cpu (- budget n))
                         (spu-run-watched slot (- budget n))))))
      (unless (and (codec-turn slot cpu) (< n budget)) (return n)))))

;; the host mode: the time of each slot's last run, written by its own thread
(declaim (type (simple-array (unsigned-byte 64) (16)) *spu-run-us*))
(defparameter *spu-run-us* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))

(defun spu-slot-timed-run (slot budget)
  "spu-slot-run, its time kept in *spu-run-us* for spu-slot-after's thread; absorbs short
   SPU_EVENT_LR and proved wait-turn stalls lock-free via CONCPLAN-priced spin before returning to sched_lock."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) budget))
  (let ((t0 (time-mark)) (cpu (spu-cpu slot)) (n 0) (tried 0))
    (declare (type (unsigned-byte 64) t0 n) (type (unsigned-byte 8) tried))
    (loop
      (when (and (= tried 0) (= *watch-len* 0) (< n budget))
        (setq tried 1)
        (isa.spu:spu-resume cpu)
        (let ((w (spu-wait-try-host slot cpu (- budget n))))
          (declare (type (unsigned-byte 64) w))
          (setq n (+ n w))
          (when (or (= (aref *spu-wait-want-sleep* slot) 1)
                    (/= *sched-stop* sched-stop-running)
                    (/= *sched-world-stop* 0))
            (return))))
      (when (< n budget)
        (let ((ran (spu-slot-run slot (- budget n))))
          (declare (type (unsigned-byte 64) ran))
          (setq n (+ n ran))))
      (unless (and (< n budget) (spu-lr-spin-wait slot cpu))
        (return)))
    (setf (aref *spu-run-us* slot) (- (time-mark) t0))
    n))

;; the threads of SPU thread groups (sputhr.lisp defines both again): the SPU of thread T1 (its tag) ended a turn; and,
;; before a tick of the deterministic scheduler, the first instructions of the SPUs that ran none yet -> the most any ran
(declaim (notinline spt-turn-done spt-first-steps))
(defun spt-turn-done (slot t1)
  (declare (type (unsigned-byte 32) slot t1) (ignore slot t1))
  nil)
(defun spt-first-steps () 0)

(defun spu-slot-after (slot n)
  "after a turn of N instructions of SLOT's SPU: what it wrote for its owner,
   the count, and a halt or a stop for its owner -> N"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) n))
  (let* ((cpu (spu-cpu slot)) (status (isa.spu:spu-status cpu)) (owner (aref *spu-owner* slot)) (tag (aref *spu-tag* slot)))
    (spu-wait-fold-stats slot)
    (when (and (sched-host-mode-p) (/= (aref *spu-lr-spin-hits-turn* slot) 0))
      (setq *spu-lr-spin-hits* (wrap 64 (+ *spu-lr-spin-hits* (aref *spu-lr-spin-hits-turn* slot))))
      (sched-conc-observe-wait (sched-conc-unit-wait-kind slot) (aref *spu-lr-spin-hit-ns* slot) 1)
      (setf (aref *spu-lr-spin-hit-ns* slot) 0
            (aref *spu-lr-spin-hits-turn* slot) 0))
    (spu-owner-events slot)
    (setq *spu-ran* (wrap 64 (+ *spu-ran* n)))
    (cond ((logtest status isa.spu:+spu-halted+)
           (setf (aref *spu-state* slot) spu-dead)
           (spu-report-halt slot)
           (spu-owner-stop slot 1))
          ((logtest status isa.spu:+spu-stopped+)
           (setf (aref *spu-state* slot) spu-parked)
           (spu-owner-stop slot 0)))
    (when (= (aref *spu-wait-want-sleep* slot) 1)
      (setf (aref *spu-wait-want-sleep* slot) 0)
      (when (= (aref *spu-state* slot) spu-running)
        (setf (aref *spu-wait-sleeping* slot) 1)))
    (unless (= (aref *spu-state* slot) spu-running)
      (spu-wait-clear-pending slot))
    (when (= owner spu-owner-thread) (spt-turn-done slot tag))
    n))

(defun spu-run-slot (slot budget)
  "run SLOT for at most BUDGET instructions -> how many ran"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) budget))
  (spu-slot-before slot)
  (spu-slot-after slot (spu-slot-run slot budget)))

(defun spu-runnable-p (slot)
  "T when SLOT's SPU has code to run: it is running, not in a proved wait-turn sleep
   (whose watched lines and wake sources are checked purely here), and not blocked on a
   channel whose count is still 0, or blocked with an interrupt to take."
  (declare (type (unsigned-byte 32) slot))
  (and (= (aref *spu-state* slot) spu-running)
       (or (= (aref *unit-running* slot) 1)
           (let ((cpu (spu-cpu slot)))
             (cond ((= (aref *spu-wait-sleeping* slot) 1)
                    (spu-wait-wake-needed-p slot cpu))
                   ((not (logtest (isa.spu:spu-status cpu) isa.spu:+spu-waiting+)) t)
                   (t
                    ;; a lost reservation is an event too, and may be the interrupt
                    (when (or (= (isa.spu:spu-wait-ch cpu) 0) (= (isa.spu:spu-ie cpu) 1)) (spu-line-lost cpu))
                    (or (/= (isa.spu::spu-chcnt cpu (isa.spu:spu-wait-ch cpu)) 0)
                        (isa.spu:spu-interrupt-pending cpu))))))))

;;; ---- the RSX's signals and SPUs on host threads -------------------------------------------------------
;;;; An SPU that wrote the label an acquire of the RSX's waited for may have more to do before the RSX's next signal
;;;; comes: a SPURS task signal is one bit, and one given before the last was taken is lost, on a console too. There
;;;; the RSX's work takes longer than that; here a report follows in a millisecond or two, and an SPU's host thread
;;;; stands still for longer (it waits for the machine lock, or has no CPU). So after an acquire the RSX signals once
;;;; each SPU with code to run has run RSX-SPU-LEAD instructions more. An SPU that slept then and was woken counts too.
(defconstant rsx-spu-lead 20000)
(defconstant rsx-spu-wait-max 50000) ; microseconds: default floor for the SPU-RSX sync wait bound
(defconstant rsx-spu-wait-frames 3)  ; display frames allowed before giving up when no explicit override is set
(declaim (type (simple-array (unsigned-byte 64) (16)) *rsx-spu-count*)
         (type (unsigned-byte 64) *rsx-spu-since* *rsx-spu-waits* *rsx-spu-gaveup*
               *rsx-spu-wait-most* *rsx-spu-gaveup-most* *rsx-spu-wait-limit-us*)
         (type (unsigned-byte 32) *rsx-spu-gaveup-slots* *rsx-spu-gaveup-last-mask*)
         (type (unsigned-byte 1) *rsx-spu-owed*))
(defparameter *rsx-spu-count* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "each SPU's instruction count at the last acquire")
(defparameter *rsx-spu-since* 0 "when that was")
(defparameter *rsx-spu-owed* 0 "1 from an acquire until the RSX may signal again")
(defparameter *rsx-spu-waits* 0 "how many RSX-SPU sync waits were started")
(defparameter *rsx-spu-gaveup* 0 "how many times the wait bound ended an RSX-SPU sync wait")
(defparameter *rsx-spu-wait-most* 0 "longest satisfied RSX-SPU sync wait in microseconds")
(defparameter *rsx-spu-gaveup-most* 0 "longest elapsed time (us) when an RSX-SPU sync wait gave up")
(defparameter *rsx-spu-gaveup-slots* 0 "bitmask of SPU slots that lagged past the wait bound")
(defparameter *rsx-spu-gaveup-last-mask* 0 "lagging SPU slot mask of the most recent give-up")
(defparameter *rsx-spu-wait-limit-us* 0
  "explicit RSX-SPU sync wait bound in microseconds, or 0 to derive from RSX-SPU-WAIT-FRAMES vblanks")
;; the run's, not the machine's: a load finds them as they are, and the wait they stand for ends by itself
(define-run-variables *rsx-spu-count* *rsx-spu-since* *rsx-spu-owed* *rsx-spu-waits*
                      *rsx-spu-gaveup* *rsx-spu-wait-most* *rsx-spu-gaveup-most*
                      *rsx-spu-gaveup-slots* *rsx-spu-gaveup-last-mask* *rsx-spu-wait-limit-us*)

(defun rsx-spu-wait-limit ()
  "Current RSX-SPU sync wait bound in microseconds: *RSX-SPU-WAIT-LIMIT-US* when non-zero,
   else RSX-SPU-WAIT-FRAMES display frame periods (at least RSX-SPU-WAIT-MAX)."
  (if (/= *rsx-spu-wait-limit-us* 0)
      *rsx-spu-wait-limit-us*
      (let* ((rate (video-refresh-rate))
             (per (vblank-per rate))
             (sec (vblank-seconds rate))
             (derived (if (/= per 0)
                          (floor (* rsx-spu-wait-frames 1000000 sec) per)
                          rsx-spu-wait-max)))
        (declare (type (unsigned-byte 32) rate)
                 (type (unsigned-byte 64) per sec derived))
        (if (> derived rsx-spu-wait-max) derived rsx-spu-wait-max))))

(defun rsx-acquired-record ()
  "Record SPU instruction counts at an RSX acquire; returns 0 for ctil type inference under sched-unit-locked."
  (setq *rsx-spu-owed* 1
        *rsx-spu-since* (clock-now)
        *rsx-spu-waits* (wrap 64 (+ *rsx-spu-waits* 1)))
  (dotimes (i spu-max) (setf (aref *rsx-spu-count* i) (isa.spu:spu-insn-count (spu-cpu i))))
  0)

(defun isa.rsx::rsx-acquired (rsx)
  (declare (type rsx rsx) (ignore rsx))
  (when (sched-host-mode-p)
    (if (= (host-sched-held) 0)
        (sched-unit-locked (rsx-acquired-record))
        (rsx-acquired-record)))
  nil)

(defun rsx-signal-due-check ()
  "Check SPU lead and wait bound for pending RSX signal; returns 1 when the wait bound just gave up, else 0."
  (let ((lagging 0)
        (gaveup 0))
    (declare (type (unsigned-byte 32) lagging)
             (type (unsigned-byte 8) gaveup))
    (dotimes (i spu-max)
      (when (and (spu-runnable-p i)
                 (< (wrap 64 (- (isa.spu:spu-insn-count (spu-cpu i)) (aref *rsx-spu-count* i))) rsx-spu-lead))
        (setq lagging (logior lagging (ash 1 i)))))
    (let ((elapsed (wrap 64 (- (clock-now) *rsx-spu-since*))))
      (declare (type (unsigned-byte 64) elapsed))
      (cond ((= lagging 0)
             (when (> elapsed *rsx-spu-wait-most*) (setq *rsx-spu-wait-most* elapsed))
             (setq *rsx-spu-owed* 0))
            ((>= elapsed (rsx-spu-wait-limit))
             (setq *rsx-spu-owed* 0
                   *rsx-spu-gaveup* (wrap 64 (+ *rsx-spu-gaveup* 1))
                   *rsx-spu-gaveup-slots* (logior *rsx-spu-gaveup-slots* lagging)
                   *rsx-spu-gaveup-last-mask* lagging
                   gaveup 1)
             (when (> elapsed *rsx-spu-gaveup-most*) (setq *rsx-spu-gaveup-most* elapsed)))))
    gaveup))

(defun isa.rsx::rsx-signal-due-p (rsx)
  (declare (type rsx rsx) (ignore rsx))
  (when (= *rsx-spu-owed* 1)
    (let ((gaveup (if (and (sched-host-mode-p) (= (host-sched-held) 0))
                      (sched-unit-locked (rsx-signal-due-check))
                      (rsx-signal-due-check))))
      (declare (type (unsigned-byte 8) gaveup))
      (when (/= gaveup 0)
        (let ((n *rsx-spu-gaveup*))
          (declare (type (unsigned-byte 64) n))
          ;; Log on first give-up and power-of-2 milestones so timeouts are never silent without flooding stdout.
          (when (= (logand n (wrap 64 (- n 1))) 0)
            (lib:say 0 "rsx-spu: sync wait gave up after " (udec (rsx-spu-wait-limit))
                     " us (count " (udec n) ", spu mask 0x" (hex *rsx-spu-gaveup-last-mask* 4) ")"))))))
  (= *rsx-spu-owed* 0))

(defun rsx-spu-wait-summary ()
  "Log RSX-SPU sync wait statistics and any timeout give-ups for the run summary."
  (cond ((/= *rsx-spu-gaveup* 0)
         (lib:say 0 "run: rsx-spu sync gave up " (udec *rsx-spu-gaveup*)
                  " of " (udec *rsx-spu-waits*)
                  " waits (limit " (udec (rsx-spu-wait-limit))
                  " us, max wait " (udec *rsx-spu-wait-most*)
                  " us, max give-up " (udec *rsx-spu-gaveup-most*)
                  " us, spu mask 0x" (hex *rsx-spu-gaveup-slots* 4) ")"))
        ((/= *rsx-spu-waits* 0)
         (lib:say 1 "run: rsx-spu sync waits " (udec *rsx-spu-waits*)
                  ", max wait " (udec *rsx-spu-wait-most*)
                  " us (limit " (udec (rsx-spu-wait-limit)) " us)")))
  nil)

(defconstant spu-lr-recheck-usec 1000) ; fallback look for a PPU plain store to a watched line (a reservation's or a proved wait's)

(defun spu-dec-recheck-usec (cpu)
  "Microseconds until CPU's running decrementer underflows (at least 1), or
   UNIT-RECHECK-READY when it has already passed 0. Pure (does not mutate CPU)."
  (declare (type isa.spu:spu cpu))
  (let* ((elapsed (wrap 64 (- (isa.spu:spu-timebase cpu) (isa.spu:spu-dec-tb cpu))))
         (rem (wrap 64 (- (isa.spu:spu-dec cpu) elapsed))))
    (declare (type (unsigned-byte 64) elapsed rem))
    (if (/= (ash rem -32) 0)
        unit-recheck-ready
        (let* ((ticks (wrap 64 (1+ rem)))
               (num (wrap 64 (+ (wrap 64 (* ticks 1000000)) (- +ppu-timebase-hz+ 1))))
               (us (floor num +ppu-timebase-hz+)))
          (declare (type (unsigned-byte 64) ticks num us))
          us))))

(defun spu-tm-wait-p (slot cpu)
  "T when SLOT's SPU waits on a channel and the running decrementer's event (SPU_EVENT_TM) would end that: it reads
   SPU_RdEventStat, or has its interrupts enabled"
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu))
  (and (= (aref *spu-state* slot) spu-running)
       (logtest (isa.spu:spu-status cpu) isa.spu:+spu-waiting+)
       (or (= (isa.spu:spu-wait-ch cpu) 0) (= (isa.spu:spu-ie cpu) 1))
       (logtest (isa.spu:spu-event-mask cpu) isa.spu:+spu-event-tm+)
       (= (isa.spu:spu-dec-frozen cpu) 0)))

(defun spu-recheck-usec (slot)
  "SLOT's SPU waits on a proved wait-turn: look again after SPU-LR-RECHECK-USEC (for plain
   PPU/RSX stores) and before the decrementer passes 0. Or it waits on a channel: when it is
   SPU_RdEventStat, or the SPU has its interrupts enabled, ask for a deadline only when a decrementer runs
   (TM unmasked and not frozen) or an active lock-line reservation is watched
   (LR unmasked and valid, for a PPU plain store that wakes nobody). Returns
   UNIT-RECHECK-READY when the decrementer already underflowed, the smallest
   deadline in microseconds when either is active, or 0 otherwise."
  (declare (type (unsigned-byte 32) slot))
  (let ((cpu (spu-cpu slot)))
    (when (and (= (aref *spu-state* slot) spu-running) (= (aref *spu-wait-sleeping* slot) 1))
      (return-from spu-recheck-usec (spu-wait-dec-usec slot cpu)))
    (if (and (= (aref *spu-state* slot) spu-running)
             (logtest (isa.spu:spu-status cpu) isa.spu:+spu-waiting+)
             (or (= (isa.spu:spu-wait-ch cpu) 0) (= (isa.spu:spu-ie cpu) 1)))
        (let* ((mask (isa.spu:spu-event-mask cpu))
               (lr-on (and (logtest mask isa.spu:+spu-event-lr+)
                           (= (isa.spu:spu-llr-valid cpu) 1)))
               (tm-us (if (spu-tm-wait-p slot cpu) (spu-dec-recheck-usec cpu) 0)))
          (declare (type (unsigned-byte 32) mask) (type (unsigned-byte 64) tm-us))
          (cond ((= tm-us unit-recheck-ready) unit-recheck-ready)
                ((and (> tm-us 0) lr-on) (min tm-us spu-lr-recheck-usec))
                ((> tm-us 0) tm-us)
                (lr-on spu-lr-recheck-usec)
                (t 0)))
        0)))

(defun spu-next-deadline ()
  "Earliest clock-now deadline for an SPU whose wait a decrementer ends, or NO-DEADLINE: it sleeps in a proved
   wait-turn with a tracked decrementer, or waits for the decrementer's event. The look of SPU-LR-RECHECK-USEC by itself
   is none: it finds what somebody else did, and a deadlock must still be said (the machine lock held)."
  (let ((best no-deadline)
        (now (clock-now)))
    (declare (type (unsigned-byte 64) best now))
    (dotimes (slot spu-max best)
      (when (and (= (aref *spu-state* slot) spu-running) (= (aref *unit-running* slot) 0))
        (let* ((cpu (spu-cpu slot)) (asleep (aref *spu-wait-sleeping* slot)))
          (declare (type (unsigned-byte 8) asleep))
          (when (if (= asleep 1) (spu-wait-dec-tracked-p slot cpu) (spu-tm-wait-p slot cpu))
            (let* ((us (if (= asleep 1) (spu-wait-dec-usec slot cpu) (spu-dec-recheck-usec cpu)))
                   (dl (if (= us unit-recheck-ready) now (wrap 64 (+ now us)))))
              (declare (type (unsigned-byte 64) us dl))
              (when (< dl best) (setq best dl)))))))))

(defun spu-run-watched (slot budget)
  "run SLOT an instruction at a time for at most BUDGET, checking the watch
   (watch.lisp) after each -> how many ran"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) budget))
  (let ((cpu (spu-cpu slot)) (n 0) (more 1))
    (declare (type (unsigned-byte 64) n) (type (unsigned-byte 1) more))
    (loop while (and (= more 1) (< n budget)) do
      ;; in the host mode the instruction and its check hold the machine
      ;; lock: no other check (a PPU thread's call, the platform's turn) sees
      ;; the SPU's write first and names another writer
      (let* ((pc (isa.spu:spu-pc cpu))
             (k (sched-unit-locked
                  (let ((k (isa.spu:spu-run cpu 1)))
                    (watch-check watch-spu slot pc)
                    k))))
        (setq n (+ n k))
        (when (or (= k 0) (not (logtest (isa.spu:spu-status cpu) isa.spu:+spu-running+))) (setq more 0))))
    n))

(defun spu-owner-stop (slot halted)
  "tell SLOT's owner that its SPU stopped (HALTED 0) or halted (1)"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 1) halted))
  (cond ((= (aref *spu-owner* slot) spu-owner-spurs) (spurs-spu-stop slot halted))
        ((= (aref *spu-owner* slot) spu-owner-job) (jc-spu-stop slot halted))
        ((= (aref *spu-owner* slot) spu-owner-thread) (sputhr-spu-stop slot halted))
        ((= (aref *spu-owner* slot) spu-owner-wkl) (wkl-spu-stop slot halted))
        (t nil)))

(defun spu-owner-events (slot)
  "what SLOT's SPU wrote for its owner to see (the SPU events of a SPURS task or job)"
  (declare (type (unsigned-byte 32) slot))
  (when (/= (aref *spu-state* slot) spu-free)
    (cond ((or (= (aref *spu-owner* slot) spu-owner-spurs) (= (aref *spu-owner* slot) spu-owner-job)
               (= (aref *spu-owner* slot) spu-owner-wkl))
           (spurs-spu-events slot))
          ((= (aref *spu-owner* slot) spu-owner-thread) (sputhr-spu-events slot)))))

(defun spu-busy-p ()
  "T when an SPU has code to run: another SPU's signal ends a wait too, so the channel is looked at, not the status"
  (dotimes (i spu-max nil)
    (when (spu-runnable-p i) (return t))))

(defun spu-tick (budget)
  "run every running SPU for at most BUDGET instructions -> the most any ran"
  (declare (type (unsigned-byte 64) budget))
  (spurs-dispatch)
  (sputhr-dispatch)
  (let ((most (spt-first-steps)))
    (declare (type (unsigned-byte 64) most))
    (dotimes (i spu-max)
      (when (= (aref *spu-state* i) spu-running)
        (setq most (max most (spu-run-slot i budget)))
        ;; what the SPU's owner (the HLE's SPU kernel) wrote for it
        (unless (= *watch-len* 0) (watch-check watch-platform 0 0))))
    most))

(defun spu-report ()
  "a line per SPU in use: its state, owner tag, pc and status, the channel it waits on, its
   reserved line, its pending events with their mask, its decrementer"
  (dotimes (i spu-max)
    (unless (= (aref *spu-state* i) spu-free)
      (let ((cpu (spu-cpu i)))
        (lib:say 0 "  spu " (udec i) " state " (udec (aref *spu-state* i)) " tag " (udec (aref *spu-tag* i))
                 " pc " (hex (isa.spu:spu-pc cpu) 5) " status " (hex (isa.spu:spu-status cpu) 4)
                 " channel " (udec (isa.spu:spu-wait-ch cpu)) " instructions " (udec (isa.spu:spu-insn-count cpu))
                 " reserved line " (hex (isa.spu:spu-llr-ea cpu) 8) " (" (udec (isa.spu:spu-llr-valid cpu)) ")"
                 " events " (hex (isa.spu:spu-event-stat cpu) 4) " mask " (hex (isa.spu:spu-event-mask cpu) 4)
                 " decrementer " (hex (isa.spu:spu-dec cpu) 8))))))

;;; ---- LV2 ------------------------------------------------------------------------------------------

;; The SPUs a process may use, and how many of them raw (RPCS3's sys_spu.cpp
;; [RPCS3], facts only): at most 5 raw. The HLE makes no raw SPU and does not
;; count the SPUs its thread groups use (sputhr.lisp), so the call takes the new one.
(deflv2 "sys_spu_initialize" ; max-usable max-raw
  (cond ((> max-raw 5) cell_einval)
        (t (setq *spu-max-raw* max-raw) cell_ok)))

;; sysPrxForUser keeps the SPU printf server's four callbacks (RPCS3's
;; sys_spu_.cpp [RPCS3], facts only); they are called when an SPU thread
;; group or thread is attached (sys_spu_printf_attach_group and the others),
;; which the HLE does not do yet.
(defhle "sysPrxForUser" "_sys_spu_printf_initialize" ((agcb u32) (dgcb u32) (atcb u32) (dtcb u32))
  (setf (aref *spu-printf-cb* 0) agcb (aref *spu-printf-cb* 1) dgcb
        (aref *spu-printf-cb* 2) atcb (aref *spu-printf-cb* 3) dtcb)
  cell_ok)

(defhle "sysPrxForUser" "_sys_spu_printf_finalize" ()
  (dotimes (i 4) (setf (aref *spu-printf-cb* i) 0))
  cell_ok)
