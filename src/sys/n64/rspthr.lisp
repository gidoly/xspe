;;;; rspthr.lisp - the RSP on a host thread of its own: windows of time, one behind the CPU, and what it leaves the CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In a run on host threads (a build with the threads-host switch, run
;;;; without --deterministic: src/core/sched's *SCHED-HOST*) the RSP runs on a
;;;; host thread of its own, a unit of src/core/sched (as the PS3's SPUs and
;;;; Horizon's GPU thread), while the CPU and the devices run on the
;;;; binary's thread. Time is cut into windows at edges +RSP-WINDOW+
;;;; PClocks apart. When the CPU's time reaches an edge (N64-BUDGET stops
;;;; it there), it waits for the RSP to finish the window it has, takes
;;;; what the RSP left it (below), and gives it the PClocks the CPU has run
;;;; since the last edge: the RSP runs them as in step (RSP-RUN-CYCLES,
;;;; sp.lisp) while the CPU runs the next window. Before the CPU's thread
;;;; touches what the RSP shares (the SP and DP registers, DMEM and IMEM,
;;;; the MI's registers: bus.lisp; an HLE task's end: loop.lisp) it waits
;;;; for the RSP's window to end (RSP-SYNC): it sees the RSP as at that
;;;; edge, and the RSP sees the change from the next window on.
;;;;
;;;; What the RSP's thread leaves the CPU's, the state only the CPU's
;;;; thread changes: an MI line raised or cleared (the SP's, the DP's: the
;;;; window's last change of each line), the RDRAM lines its DMA wrote, for
;;;; the recompiler's code lines and the Voodoo pair's copies (CODE-WRITE),
;;;; and the graphics HLE's take of a task (its event, EV-SP-TASK). The CPU
;;;; takes them at the edge after the window, so the CPU sees an RSP
;;;; interrupt up to two windows after the RSP raised it. The RDP runs
;;;; where DPC_END is written (dp.lisp): on the RSP's thread for a list the
;;;; RSP's microcode sends. A read of DPC_CLOCK there gives the RSP's
;;;; window's start.
;;;;
;;;; A run is the same each time unless the game has the CPU and the RSP
;;;; race on RDRAM inside a window (the CPU writes what the RSP's DMA or the
;;;; RDP reads while they run, or reads what they write). --deterministic
;;;; keeps the RSP in step on the CPU's thread (RSP-ADVANCE, loop.lisp), the
;;;; references' and the tests' way, the same run every time; so does a
;;;; host that starts no thread for it, which the run says (RSP-THREAD-START).
;;;; Save states need the RSP in step (the run refuses them otherwise:
;;;; MACHINE-DETERMINISTIC-P).

(in-package :sys.n64)

(defconstant +rsp-unit+ 0)                 ; src/core/sched's unit the RSP runs as
(defconstant +rsp-window+ 16384)           ; PClocks from one edge to the next (175 us of the console's time)
(defconstant +rsp-lines+ 512)              ; RDRAM lines a window's DMA writes that the CPU checks one by one

(declaim (type u8 *rsp-thread* *rsp-due* *rsp-hle-take* *rsp-lines-full*)
         (type u64 *rsp-edge* *rsp-given* *rsp-from* *rsp-quota* *rsp-windows*)
         (type u32 *rsp-nlines*)
         (type (simple-array u8 (6)) *rsp-mi*)
         (type (simple-array u32 (512)) *rsp-line*))
(defparameter *rsp-thread* 0 "0: the RSP in step on the CPU's thread; 1: on its own; 2: the host started none")
(defparameter *rsp-due* 0 "1: a window given to the RSP that it has not finished (the machine lock guards it)")
(defparameter *rsp-edge* +rsp-window+ "the CPU's time at the next edge")
(defparameter *rsp-given* 0 "the CPU's time up to which the RSP has its PClocks")
(defparameter *rsp-from* 0 "the start of the RSP's window: its DPC_CLOCK")
(defparameter *rsp-quota* 0 "the PClocks of the RSP's window")
(defparameter *rsp-windows* 0 "windows the RSP's thread ran")
(defparameter *rsp-mi* (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0)
  "per MI line, the RSP's window's last change of it: 0 none, 1 raised, 2 cleared")
(defparameter *rsp-line* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
  "the RDRAM lines (their first address) the RSP's DMA wrote in its window")
(defparameter *rsp-nlines* 0)
(defparameter *rsp-lines-full* 0 "1: more lines than *RSP-LINE* holds: the CPU checks every line")
(defparameter *rsp-hle-take* 0 "1: the graphics HLE took a task in the RSP's window: its event at the edge")

(defmacro rsp-threaded-p ()
  "T in a run whose RSP is on its own thread"
  (if (build-has :threads-host) '(= *rsp-thread* 1) nil))

(defmacro rsp-side-p ()
  "T on the RSP's thread: what it changes of the CPU's state waits for the edge"
  (if (build-has :threads-host)
      '(and (= *rsp-thread* 1) (= (sched:host-sched-self) (sched::unit-who +rsp-unit+)))
      nil))

;;; ---- the RSP's side ------------------------------------------------------------------------------

(defun rsp-mi-change (line op)
  "on the RSP's thread: MI line LINE raised (OP 1) or cleared (2), for the CPU at the edge"
  (declare (type u8 line op))
  (setf (aref *rsp-mi* line) op)
  nil)

(defun rsp-line-written (p)
  "on the RSP's thread: RDRAM at physical P written, for the CPU's CODE-WRITE at the edge"
  (declare (type u32 p))
  (let ((line (logand p #xFFFFFF00)))
    (declare (type u32 line))
    (unless (and (> *rsp-nlines* 0) (= (aref *rsp-line* (- *rsp-nlines* 1)) line))
      (if (< *rsp-nlines* +rsp-lines+)
          (progn (setf (aref *rsp-line* *rsp-nlines*) line)
                 (setq *rsp-nlines* (+ *rsp-nlines* 1)))
          (setq *rsp-lines-full* 1))))
  nil)

(defmacro rsp-code-write (p)
  "a DMA's write to RDRAM at P (sp.lisp): CODE-WRITE now, or at the edge from the RSP's thread"
  `(if (rsp-side-p) (rsp-line-written ,p) (code-write ,p)))

(defun rsp-hle-event ()
  "the graphics HLE took the RSP's task (gfx/task.lisp): its event one PClock on, from the RSP's thread at the edge"
  (if (rsp-side-p)
      (setq *rsp-hle-take* 1)
      (sched-in ev-sp-task 1))
  nil)

(defmacro rsp-sync ()
  "before the CPU's thread touches what the RSP shares (header): RSP-WAIT, loop.lisp"
  (if (build-has :threads-host) '(when (= *rsp-thread* 1) (rsp-wait)) nil))
