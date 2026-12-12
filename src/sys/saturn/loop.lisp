;;;; loop.lisp - Saturn reset, scanline/VBlank scheduling and dual SH-2 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(defun scanline-event ()
  (setq *scanline* (+ *scanline* 1))
  (cond ((= *scanline* +vblank-start+)
         (vdp2-render-frame)
         (setq *frames* (+ *frames* 1)
               *frame-done* 1)
         (saturn-frame)
         (scu-raise-irq +scu-irq-vbl-in+))
        ((>= *scanline* +lines-per-frame+)
         (setq *scanline* 0)
         (when (= (logand *vdp1-ptmr* 3) 2)
           (vdp1-exec))
         (scu-raise-irq +scu-irq-vbl-out+))
        (t
         (scu-raise-irq +scu-irq-hbl-in+)))
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun run-event (slot)
  (declare (type u8 slot) (ignore slot))
  (scanline-event)
  nil)

(defun saturn-reset ()
  (setq *now* 0 *insns* 0 *frames* 0 *scanline* 0 *saturn-stop* 0 *frame-done* 0
        *active-sh2* 0 *ssh2-on* 0)
  (sched-reset)
  (bus-reset)
  (scu-reset)
  (vdp-reset)
  (isa.sh::sh2-start *msh2* +default-load+ +default-sp+)
  (isa.sh::sh2-start *ssh2* +default-load+ #x060FC000)
  (setf (sh-vbr *msh2*) #x06000000
        (sh-vbr *ssh2*) #x06000000)
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun saturn-step (cpi)
  "step Master SH-2 (and Slave SH-2 when enabled), advance the clock, and run due events"
  (declare (type u32 cpi))
  (setq *active-sh2* 0)
  (isa.sh::sh2-step *msh2*)
  (when (>= (sh-stop *msh2*) 2)
    (setq *saturn-stop* 2)
    (return-from saturn-step nil))
  (when (= *ssh2-on* 1)
    (setq *active-sh2* 1)
    (isa.sh::sh2-step *ssh2*)
    (setq *active-sh2* 0))
  (setq *insns* (wrap 64 (+ *insns* 1))
        *now* (+ *now* cpi))
  (when (>= *now* *next-event*)
    (run-events))
  nil)

(defun saturn-run-frame ()
  "run dual SH-2 until a frame ends, a limit is reached, or Master SH-2 faults"
  (let ((cpi *cpi*))
    (declare (type u32 cpi))
    (run-until-frame-end (*saturn-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (saturn-step cpi)
          (when (/= *saturn-stop* 0) (return))))))

(defun saturn-run ()
  "run dual SH-2 until a limit (*FRAME-LIMIT*, *INSN-LIMIT*) or Master SH-2 fault stops it"
  (loop while (= *saturn-stop* 0) do (saturn-run-frame))
  nil)
