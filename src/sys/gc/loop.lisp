;;;; loop.lisp - the GameCube's run loop: interrupts taken, the Gekko's steps and exceptions, the devices' events.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A step: while MSR[EE] is set, a pending interrupt is taken first, the
;;;; external one (the PI's line: its causes with their mask, pi.lisp)
;;;; before the decrementer's ([DOLPHIN] PowerPC.cpp
;;;; CheckExternalExceptions); else the instruction at pc runs, and an
;;;; exception it raises is delivered to its vector (src/isa/ppc/oea.lisp
;;;; PPC-TAKE-EXCEPTION). Then *CPI* core cycles pass, and the events due
;;;; run (RUN-EVENTS), each with *NOW* at its own deadline. The run stops at
;;;; a limit (frames: present.lisp; instructions here) or a fault said by
;;;; whoever found it (*GC-STOP* 3).
;;;;
;;;; In a build with the recompiler GC-STEPS runs the instructions at the pc a block at a time, up to the next
;;;; event: what the machine declares of itself for that is src/rec/gc.lisp's DEFINE-REC-MACHINE. A run is the
;;;; same recompiled and interpreted (--interp).

(in-package :sys.gc)

(defun cpu-reset (cpu)
  "the Gekko's registers 0 (the machine has one, made once: no struct is made at run time)"
  (declare (type ppu cpu))
  (dotimes (i 32)
    (setf (aref (ppu-gpr cpu) i) 0 (aref (ppu-fpr cpu) i) 0 (aref (ppu-ps1 cpu) i) 0))
  (dotimes (i 1024) (setf (aref (ppu-spr cpu) i) 0))
  (dotimes (i 16) (setf (aref (ppu-sr cpu) i) 0))
  (setf (ppu-cr cpu) 0 (ppu-lr cpu) 0 (ppu-ctr cpu) 0 (ppu-xer cpu) 0 (ppu-fpscr cpu) 0 (ppu-pc cpu) 0
        (ppu-npc cpu) 0 (ppu-reserve-valid cpu) 0 (ppu-exc cpu) 0 (ppu-msr cpu) 0 (ppu-tbo cpu) 0
        (ppu-dec-tb cpu) 0)
  nil)

(defun gc-reset ()
  "power on: the CPU and the devices; memory (MEM1, ARAM, the locked cache) holds what it holds, 0 in a
   fresh process (the console's would be undefined)"
  (cpu-reset *cpu*)
  (setq *now* 0 *insns* 0 *frames* 0 *gc-stop* 0 *frame-done* 0 *dec-pending* 0 *io-unknown-count* 0 *exc-said* 0
        *idle-skips* 0 *idle-insns* 0 *wait-last-pc* 0 *wait-cap* 0
        core::*wait-pause* 0 core::*wait-pass* 0)
  (dotimes (i core::+wait-places+) (setf (aref core::*wait-place-pc* i) #xFFFFFFFF))
  (dotimes (i 64) (setf (aref *io-unknown-seen* i) 0))
  (sched-reset)
  (pi-reset)
  (bus-reset)
  (hw-reset)
  (exi-reset)
  (si-reset)
  (dsp-reset)
  (ai-reset)
  (di-reset)
  (gx-reset)
  (vi-reset)
  nil)

(defun run-event (slot)
  (declare (type u8 slot))
  (case slot
    (0 (vi-half-line-event))
    (1 (dec-event))
    (2 (aram-dma-event))
    (3 (ai-event))
    (4 (aid-dma-event))
    (t (dsp-mail-event)))
  nil)

(defun interrupt-due-p (cpu)
  "would the CPU take an interrupt before its next instruction?"
  (declare (type ppu cpu))
  (and (= (ldb (byte 1 15) (ppu-msr cpu)) 1) (or (pi-pending-p) (= *dec-pending* 1))))

(defun take-interrupt (cpu)
  "an interrupt the CPU takes now -> 1, or 0 (none pending, or MSR[EE] clear)"
  (declare (type ppu cpu))
  (cond ((not (interrupt-due-p cpu)) 0)
        ((pi-pending-p) (ppc-interrupt cpu #x500))
        (t (setq *dec-pending* 0) (ppc-interrupt cpu #x900))))

(declaim (type u32 *exc-said*))
(defparameter *exc-said* 0)

(defun say-exception (cpu)
  "with --log 2 or more: the first 32 exceptions the program raises, each with its instruction"
  (declare (type ppu cpu))
  (when (and (>= *fmt-verbose* 2) (< *exc-said* 32))
    (setq *exc-said* (+ *exc-said* 1))
    (say 2 "gc: exception " (udec (ppu-exc cpu)) " at " (hex (wrap 32 (ppu-pc cpu)) 8) " (word "
         (hex (ppc-bus-fetch32 (wrap 32 (ppu-pc cpu))) 8) "), msr " (hex (ppu-msr cpu) 8) ", lr "
         (hex (wrap 32 (ppu-lr cpu)) 8) ", r3 " (hex (wrap 32 (aref (ppu-gpr cpu) 3)) 8)))
  nil)

(defun cpu-exception (cpu)
  "after the Gekko ran: an exception it raised said and delivered"
  (declare (type ppu cpu))
  (unless (= (ppu-exc cpu) 0) (say-exception cpu) (ppc-take-exception cpu))
  nil)

(defun gc-step-one (cpu cpi)
  "the instruction at the pc interpreted, its CPI cycles passed"
  (declare (type ppu cpu) (type u32 cpi))
  (ppu-step cpu)
  (cpu-exception cpu)
  (setq *insns* (+ *insns* 1) *now* (+ *now* cpi))
  nil)

;;; ---- waiting loops (core/waitturn.lisp): one turn run and proved, the others counted -------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ppu-expanded (form)
    "FORM with ISA.PPC's own macros expanded for PPU, keeping BRANCH-TO (core/waitturn.lisp)"
    (let ((*isa-context* 'isa.ppc::ppu) (pkg (find-package :isa.ppc)))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote) (cdr (last x))) x)
                       ((member (car x) '(let let*))
                        (list* (car x)
                               (mapcar (lambda (b) (if (consp b) (list (first b) (walk (second b))) b))
                                       (second x))
                               (mapcar #'walk (cddr x))))
                       ((and (symbolp (car x)) (eq (symbol-package (car x)) pkg)
                             (not (eq (car x) 'branch-to)) (macro-function (car x)))
                        (walk (macroexpand-1 x)))
                       (t (mapcar #'walk x)))))
        (walk form)))))

(define-wait-insns ppu-waits-p isa.ppc::ppu :files (gpr cr xer lr ctr)
  :decode isa.ppc::ppu-decode :expand ppu-expanded)

(defun gc-wait-word (cpu)
  "the instruction word at the pc when it translates to RAM (MEM1, MEM2, or LC); 0 (illegal, refused) otherwise"
  (declare (type ppu cpu))
  (let ((pa (ppc-translate cpu (wrap 32 (ppu-pc cpu)) 1)))
    (declare (type u64 pa))
    (if (and (/= pa +ppc-no-bat+) (/= (gc-flat (wrap 32 pa)) #xFFFFFFFF))
        (gc-read32 (wrap 32 pa))
        0)))

(defun gc-wait-stop-p (cpu)
  "stop a wait turn on an exception (delivered as in GC-STEP-ONE), a fault, or a pending interrupt"
  (declare (type ppu cpu))
  (cond ((/= (ppu-exc cpu) 0) (cpu-exception cpu) t)
        ((/= *gc-stop* 0) t)
        (t (interrupt-due-p cpu))))

(define-wait-turn ppu-wait-turn (cpu ppu) isa.ppc::ppu :files (gpr cr xer lr ctr)
  :pc (wrap 32 (ppu-pc cpu)) :fetch (gc-wait-word cpu) :insns ppu-waits-p
  :step (ppu-step cpu) :stop (gc-wait-stop-p cpu))

(declaim (type u8 *idle-skip*) (type u32 *wait-last-pc*) (type u64 *idle-skips* *idle-insns* *wait-cap*))
(defparameter *idle-skip* 1 "1: a waiting loop's turns up to the next event are counted at once")
(defparameter *idle-skips* 0 "how often waiting turns were counted")
(defparameter *idle-insns* 0 "the waiting instructions counted without running")
(defparameter *wait-last-pc* 0 "previous pc in interpreter stepping, to detect backward branches")
(defparameter *wait-cap* 0 "optional cycle ceiling (Wii LLE Starlet slice); 0: none")
(define-run-variables *idle-skip* *idle-skips* *idle-insns* *wait-last-pc* *wait-cap*)

(defun gc-self-loop-p (cpu)
  "1 when the instruction at the pc in RAM is a branch to itself (b ., bc .)"
  (declare (type ppu cpu))
  (let ((w (gc-wait-word cpu)))
    (declare (type u32 w))
    (if (or (= w #x48000000) (= (logand w #xFC00FFFF) #x40000000)) 1 0)))

(defun gc-wait-budget (cpi)
  "how many instructions of CPI cycles fit before *NEXT-EVENT*, *WAIT-CAP* (if set), and *INSN-LIMIT* (if set)"
  (declare (type u32 cpi))
  (let* ((until (if (and (/= *wait-cap* 0) (< *wait-cap* *next-event*)) *wait-cap* *next-event*))
         (time (if (> until *now*) (floor (- until *now*) cpi) 0))
         (left (cond ((= *insn-limit* 0) time)
                     ((> *insn-limit* *insns*) (min time (- *insn-limit* *insns*)))
                     (t 0))))
    (declare (type u64 until time left))
    (wrap 32 (min #xFFFFFFFF left))))

(defun gc-wait-try (cpu budget)
  "try a proven wait turn at the pc (self-loop immediately, or a repeated pc via WAIT-PLACE-WORTH-P) ->
   instructions run or counted, 0 for none"
  (declare (type ppu cpu) (type u32 budget))
  (let ((cap (if (= *wait-cap* 0)
                 budget
                 (if (> *wait-cap* *now*)
                     (min budget (wrap 32 (min #xFFFFFFFF (floor (- *wait-cap* *now*) *cpi*))))
                     0))))
    (declare (type u32 cap))
    (when (or (= *idle-skip* 0) (< cap 2) (/= *gc-stop* 0) (interrupt-due-p cpu))
      (return-from gc-wait-try 0))
    (let* ((pc (wrap 32 (ppu-pc cpu)))
           (self (= (gc-self-loop-p cpu) 1)))
      (declare (type u32 pc))
      (when (or self (wait-place-worth-p pc))
        (let ((n (ppu-wait-turn cpu cap)))
          (declare (type u32 n))
          (unless self (wait-place-ended pc))
          (when (and (> n 0) (> *wait-counted* 0))
            (setq *idle-skips* (wrap 64 (+ *idle-skips* 1))
                  *idle-insns* (wrap 64 (+ *idle-insns* *wait-counted*))))
          (return-from gc-wait-try n)))))
  0)

(defun gc-interp-step (cpu cpi)
  "interpreted step with wait-turn fast-forwarding on self-loops and backward-branch RAM wait loops"
  (declare (type ppu cpu) (type u32 cpi))
  (let ((pc (wrap 32 (ppu-pc cpu))) (ran 0))
    (declare (type u32 pc ran))
    (when (and (= *idle-skip* 1) (or (= (gc-self-loop-p cpu) 1) (<= pc *wait-last-pc*)))
      (setq ran (gc-wait-try cpu (gc-wait-budget cpi)))
      (when (> ran 0)
        (setq *insns* (wrap 64 (+ *insns* ran))
              *now* (+ *now* (* (the u64 ran) (the u64 cpi))))))
    (when (= ran 0)
      (gc-step-one cpu cpi))
    (setq *wait-last-pc* pc))
  nil)

(declaim (notinline gc-steps gc-run-bucket))
(defun gc-steps (cpu cpi)
  "the instructions at the pc, CPI cycles each: one interpreted (or a proven wait loop); with a recompiler,
   a block of them where one runs (src/rec/gc.lisp defines this again)"
  (declare (type ppu cpu) (type u32 cpi))
  (gc-interp-step cpu cpi)
  nil)

(defun gc-run-bucket ()
  "the time bucket that GC-RUN bills CPU execution to: :step without a recompiler"
  +tb-step+)

(defun gc-run-alone ()
  "run the machine until a field ends, a limit is reached, or a fault stops it"
  (with-time-bucket-id-void ((gc-run-bucket))
    (let ((cpu *cpu*) (cpi *cpi*))
      (declare (type u32 cpi))
      (run-until-frame-end (*gc-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
          (progn
            (if (= (take-interrupt cpu) 0)
                (gc-steps cpu cpi)
                (setq *now* (+ *now* cpi)))
            (when (and (= *gc-stop* 0) (>= *now* *next-event*))
              (with-time-bucket-void (:other)
                (run-events)))))))
  nil)

(declaim (notinline gc-run gc-say-other))
(defun gc-run ()
  "GC-RUN-ALONE; a machine whose other CPU runs beside this one defines it again (src/sys/wii/lle/run.lisp)"
  (gc-run-alone)
  nil)

(defun gc-say-other ()
  "the summary's line of the machine's other CPU: none here"
  nil)
