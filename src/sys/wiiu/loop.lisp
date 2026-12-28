;;;; loop.lisp - Wii U reset, Cafe OS HLE syscall dispatch and Espresso run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(defconstant +exc-syscall-code+ 4)
(defconstant +wiiu-default-quantum+ 9973)

(defun vsync-event ()
  "Periodic 60 Hz TV VSync event: updates VBL count, wakes GX2WaitForVsync waiters, schedules next VSync, mixes AX audio and runs frame hook."
  (latte-raise-vsync)
  (cafe-sched-wake-vsync)
  (sched-in ev-vsync +frame-cycles+)
  (setq *frames* (+ *frames* 1)
        *frame-done* 1)
  (os.cafe:cafe-ax-vsync-mix)
  (wiiu-frame)
  nil)

(defun wiiu-quantum-cycles ()
  "Preemptive slice length in cycles: prime 9973 for the default quantum so spin loops never phase-lock."
  (if (= sched:*sched-quantum* 10000) +wiiu-default-quantum+ sched:*sched-quantum*))

(defun quantum-event ()
  "Preemptive tri-core scheduler quantum tick for CPU-bound guest loops and timed sleepers."
  (cafe-sched-wake-due)
  (when (> (cafe-sched-ready-count) 1)
    (setq sched:*sched-switch* 1))
  (when (> *cafe-threads-created* 0)
    (sched-in ev-quantum (wiiu-quantum-cycles)))
  nil)

(defun wiiu-arm-quantum ()
  "Schedule ev-quantum while worker threads exist, else cancel it."
  (if (> *cafe-threads-created* 0)
      (when (= (aref *ev-at* ev-quantum) #xFFFFFFFFFFFFFFFF)
        (sched-in ev-quantum (wiiu-quantum-cycles)))
      (when (/= (aref *ev-at* ev-quantum) #xFFFFFFFFFFFFFFFF)
        (sched-cancel ev-quantum)))
  nil)

(defun run-event (slot)
  (declare (type u8 slot))
  (case slot
    (0 (vsync-event))
    (1 (dec-event))
    (t (quantum-event)))
  nil)

(defun wiiu-reset ()
  "Power-on reset of all three Espresso cores, Latte/Hollywood MMIO, bus, Cafe OS HLE and scheduler."
  (setq *now* 0 *insns* 0 *frames* 0 *wiiu-stop* 0 *frame-done* 0 *exit-code* 0 *dec-pending* 0)
  (sched-reset)
  (bus-reset)
  (latte-reset)
  (cafe-reset)
  (wiiu-gpu-reset)
  (init-espresso-core *core0* 0)
  (init-espresso-core *core1* 1)
  (init-espresso-core *core2* 2)
  (wiiu-select-core 1)
  (sched-in ev-vsync +frame-cycles+)
  nil)

(defun wiiu-irq-due-p (cpu)
  "1 when an external (Latte) or decrementer interrupt is pending and MSR[EE] is set, else 0."
  (declare (type ppu cpu))
  (cond ((= (ldb (byte 1 15) (ppu-msr cpu)) 0) 0)
        ((and (/= (latte-irq-pending-p) 0) (/= (wiiu-read32 #x00000500) 0)) 1)
        ((and (= *dec-pending* 1) (/= (wiiu-read32 #x00000900) 0)) 1)
        (t 0)))

(defun wiiu-take-interrupt (cpu)
  "Deliver pending external (Latte) or decrementer interrupt when MSR[EE] is set -> 1, else 0."
  (declare (type ppu cpu))
  (cond ((= (ldb (byte 1 15) (ppu-msr cpu)) 0) 0)
        ((and (/= (latte-irq-pending-p) 0) (/= (wiiu-read32 #x00000500) 0))
         (ppc-interrupt cpu #x500))
        ((and (= *dec-pending* 1) (/= (wiiu-read32 #x00000900) 0))
         (setq *dec-pending* 0)
         (ppc-interrupt cpu #x900))
        (t 0)))

(defun wiiu-handle-exception (cpu)
  "Handle Espresso exception: intercept Cafe OS HLE thunks on +exc-syscall+, else deliver vector."
  (declare (type ppu cpu))
  (let ((exc (ppu-exc cpu))
        (pc (wrap 32 (ppu-pc cpu))))
    (declare (type u8 exc) (type u32 pc))
    (cond ((= exc 0) nil)
          ((and (= exc +exc-syscall-code+)
                (>= pc +hle-thunk-base+)
                (< pc (+ +hle-thunk-base+ +hle-thunk-size+)))
           (let ((id (ash (- pc +hle-thunk-base+) -3)))
             (declare (type u32 id))
             (setf (ppu-exc cpu) 0
                   (ppu-pc cpu) (wrap 32 (+ pc 4))
                   (ppu-npc cpu) (wrap 32 (+ pc 4)))
             (cafe-dispatch cpu id)
             (when (/= (cafe-sched-need-switch-p) 0)
               (cafe-sched-wake-due)
               (cafe-sched-switch cpu))
             (wiiu-arm-quantum)))
          ((and (= exc +exc-syscall-code+)
                (= (wiiu-read32 #x00000C00) 0))
           ;; Direct HLE syscall convention: r0 holds Cafe OS function ID
           (let ((id (wrap 32 (aref (ppu-gpr cpu) 0))))
             (declare (type u32 id))
             (setf (ppu-exc cpu) 0
                   (ppu-pc cpu) (wrap 32 (+ pc 4))
                   (ppu-npc cpu) (wrap 32 (+ pc 4)))
             (cafe-dispatch cpu id)))
          ((and (/= exc 0) (= (wiiu-read32 #x00000700) 0))
           (say 0 "wiiu: unhandled exception " (udec exc) " at pc " (hex pc 8)
                " insn " (hex (wiiu-peek32 pc) 8) " lr " (hex (wrap 32 (ppu-lr cpu)) 8))
           (setf (ppu-exc cpu) 0)
           (setq *wiiu-stop* 3))
          (t
           (ppc-take-exception cpu))))
  nil)

(defun wiiu-step-one (cpu cpi)
  "Execute one Espresso instruction interpreted and advance its CPI cycles."
  (declare (type ppu cpu) (type u32 cpi))
  (ppu-step cpu)
  (wiiu-handle-exception cpu)
  (setq *insns* (+ *insns* 1)
        *now* (+ *now* cpi))
  nil)

(declaim (notinline wiiu-steps))
(defun wiiu-steps (cpu cpi)
  "Run Espresso at pc, CPI cycles per instruction (redefined by src/rec/wiiu.lisp)."
  (declare (type ppu cpu) (type u32 cpi))
  (wiiu-step-one cpu cpi)
  nil)

(defun wiiu-run ()
  "Run Espresso until a frame ends, *frame-limit*, *insn-limit*, guest exit (*wiiu-stop*=2) or fault (*wiiu-stop*=3)."
  (let ((cpi *cpi*))
    (declare (type u32 cpi))
    (run-until-frame-end (*wiiu-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (let ((cpu (cur-cpu)))
          (declare (type ppu cpu))
          (if (= (cafe-sched-ready-count) 0)
              (progn
                (cafe-sched-wake-due)
                (if (> (cafe-sched-ready-count) 0)
                    (cafe-sched-switch cpu)
                    (let ((dl (cafe-sched-next-deadline)))
                      (declare (type u64 dl))
                      (if (= dl 0)
                          (if (/= (cafe-sched-has-vsync-waiter-p) 0)
                              (progn
                                (when (> *next-event* *now*) (setq *now* *next-event*))
                                (run-events)
                                (when (> (cafe-sched-ready-count) 0)
                                  (cafe-sched-switch cpu)))
                              (progn
                                (cafe-sched-say-deadlock)
                                (setq *wiiu-stop* 3)))
                          (let ((at (if (> dl #x0CCCCCCCCCCCCCCC) #xFFFFFFFFFFFFFFFF (wrap 64 (* dl +tb-ratio+)))))
                            (declare (type u64 at))
                            (if (and (> *next-event* *now*) (< *next-event* at))
                                (progn
                                  (setq *now* *next-event*)
                                  (run-events)
                                  (when (> (cafe-sched-ready-count) 0)
                                    (cafe-sched-switch cpu)))
                                (progn
                                  (when (> at *now*) (setq *now* at))
                                  (cafe-sched-wake-due)
                                  (when (> (cafe-sched-ready-count) 0)
                                    (cafe-sched-switch cpu)))))))))
              (progn
                (if (= (wiiu-take-interrupt cpu) 0)
                    (wiiu-steps cpu cpi)
                    (setq *insns* (+ *insns* 1)
                          *now* (+ *now* cpi)))
                (when (and (= *wiiu-stop* 0) (>= *now* *next-event*))
                  (run-events))
                (when (and (= *wiiu-stop* 0) (/= (cafe-sched-need-switch-p) 0))
                  (cafe-sched-wake-due)
                  (cafe-sched-switch cpu))))
          (wiiu-arm-quantum))))
  nil)
