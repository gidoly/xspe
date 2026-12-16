;;;; loop.lisp - Nintendo Virtual Boy reset, V810 IRQ delivery and deterministic run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vb)

(defun vb-boot ()
  "Reset V810 + VUE registers and PC to *ENTRY-PC* (FFFFFFF0h reset vector)."
  (let ((cpu *cpu*))
    (declare (type v810 cpu))
    (dotimes (i 32)
      (setf (aref (v810-r cpu) i) 0
            (aref (v810-sr cpu) i) 0))
    (setf (aref (v810-sr cpu) +sr-psw+) +psw-id+
          (aref (v810-sr cpu) +sr-ecr+) #x0000FFF0)
    (v810-reset-pc cpu *entry-pc*))
  nil)

(defun vb-reset ()
  "Reset clocks, WRAM, HW control, VIP, VSU, and V810 CPU."
  (setq *now* 0 *insns* 0 *frames* 0 *vb-stop* 0 *frame-done* 0
        *unmapped* 0 *irq-pend* 0 *vsu-samples* 0 *vsu-last-l* 0 *vsu-last-r* 0
        *vip-frames* 0)
  (dotimes (i #x10000) (mem-write 8 (+ +wram+ i) 0))
  (sched-reset)
  (hw-reset)
  (vip-reset)
  (vsu-reset)
  (vb-boot)
  nil)

(defun vb-step (cpu cpi)
  (declare (type v810 cpu) (type u32 cpi))
  (let ((lvl (vb-pending-irq-level)))
    (declare (type u8 lvl))
    (when (<= lvl 4)
      (v810-interrupt cpu lvl)))
  (if (= (v810-exc cpu) +exc-halt+)
      (when (> *next-event* *now*) (setq *now* *next-event*))
      (progn
        (v810-step cpu)
        (setq *insns* (wrap 64 (+ *insns* 1))
              *now* (+ *now* cpi))))
  (when (>= *now* *next-event*) (run-events))
  nil)

(defun vb-run ()
  (let ((cpu *cpu*) (cpi *cpi*))
    (declare (type v810 cpu) (type u32 cpi))
    (run-until-frame-end (*vb-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (vb-step cpu cpi)
          (let ((exc (v810-exc cpu)))
            (declare (type u8 exc))
            (when (and (/= exc 0) (/= exc +exc-halt+))
              (setq *vb-stop* 2)
              (return)))))))
