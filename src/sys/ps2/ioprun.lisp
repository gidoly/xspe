;;;; ioprun.lisp - the IOP's reset and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps2)

;;; ---- the run loop ------------------------------------------------------------------------------

(defun iop-cpu-reset ()
  "the IOP at reset with the kernel's vector in place: interrupts off, nothing to run"
  (r3000a-reset *iop*)
  (setq *iop-istat* 0 *iop-imask* 0 *iop-ictrl* 0 *iop-cont-depth* 0 *iop-halt* 0 *iop-idle* 1
        *iop-intr-idle* 0 *iop-intr-lines* 0 *iop-insns* 0 *iop-intrs* 0 *iop-syscalls* 0
        *iop-intr-nohandler* 0 *iop-intr-said* 0 *iop-dma-said* 0)
  (dotimes (i 65) (setf (aref *iop-dma* i) 0))
  (dotimes (i 48) (setf (aref *iop-intr-func* i) 0))
  (icnt-reset)
  (sio2-reset)
  (iop-spu2-reset)
  (iop-usb-reset)
  (ilink-reset)
  ;; the exception vector, #x80000080: j #x1000; nop
  (iop-bus-write 32 #x80 (logior #x08000000 (ash +iop-trap-exception+ -2)))
  (iop-bus-write 32 #x84 0)
  ;; kernel mode with SR.BEV clear, so exceptions go to #x80000080
  (setf (aref (mips-cop0 *iop*) 12) 0)
  nil)

(declaim (type (unsigned-byte 32) *iop-prev-pc*))
(defparameter *iop-prev-pc* 0)           ; the physical pc of the last instruction IOP-RUN ran, or of its run of blocks

(defun iop-low-jump (pc)
  "the IOP about to run at physical PC, under the exception vector, where no code is: a jump through a null or
   lost address, which would run on into the vector as an exception that never happened"
  (declare (type (unsigned-byte 32) pc))
  (say 0 "iop: a jump to " (hex pc 8) ", under the exception vector where no code is, after the code from "
       (hex *iop-prev-pc* 8) " (thread " (udec *iop-cur*) ", ra " (hex (iop-gpr 31) 8) ", sp " (hex (iop-gpr 29) 8)
       "): the IOP stops")
  (setq *iop-halt* 1)
  nil)

;; The IOP's instructions at its pc, at most MAX, with nothing due before their end -> how many ran, 0 where no block
;; may: the recompiler's (src/rec/ps2.lisp, loaded after this, redefines it), asked where *IOP-BLOCKS* is 1.
(declaim (notinline iop-block-steps) (type (unsigned-byte 8) *iop-blocks*))
(defparameter *iop-blocks* 0)            ; 1: the IOP runs in recompiled blocks (main.lisp's options)
(defun iop-block-steps (cpu max)
  (declare (type mips cpu) (type (unsigned-byte 32) max) (ignore cpu max))
  0)

(defun iop-run (n)
  "the IOP for N of its cycles, a step a cycle (a trap a step), or until it stops (*IOP-HALT*); idle, its clock
   goes on to the next thing due -> the steps run"
  (declare (type (unsigned-byte 32) n))
  (let ((cpu *iop*) (k 0) (end (+ *iop-cycles* n)))
    (declare (type (unsigned-byte 32) k) (type (unsigned-byte 64) end))
    (setq *iop-bus* 1)
    (with-time-bucket-id-void ((if (= *iop-blocks* 1) +tb-cpu+ +tb-step+))
      (loop while (and (< *iop-cycles* end) (= *iop-halt* 0)) do
        (when (>= *iop-cycles* *icnt-next*)
          (with-time-bucket-void (:other) (icnt-due)))
        (if (= *iop-idle* 1)
            (cond ((and (logbitp 0 *iop-ictrl*) (/= (logand *iop-istat* *iop-imask*) 0)) (iop-idle-interrupt))
                  ((/= (iop-best-ready) 0) (iop-schedule))
                  (t (setq *iop-cycles* (min end (max *icnt-next* (+ *iop-cycles* 1))))))
            (let ((pc (logand (mips-pc cpu) #x1FFFFFFF)) (ran 0))
              (declare (type (unsigned-byte 32) pc ran))
              (cond ((and (>= pc +iop-trap-base+) (< pc +iop-trap-end+))
                     (with-time-bucket-void (:other) (iop-trap pc)))
                    ((< pc #x80) (iop-low-jump pc))
                    (t (setq *iop-prev-pc* pc)
                       (when (= *iop-blocks* 1)
                         ;; up to the next thing due, or the end
                         (let ((until (min end *icnt-next*)))
                           (declare (type (unsigned-byte 64) until))
                           (setq ran (iop-block-steps cpu (if (> until *iop-cycles*) (- until *iop-cycles*) 1)))))
                       (when (= ran 0)
                         (with-time-bucket-void (:step) (r3000a-sys-step cpu)))))
              (setq ran (max ran 1) k (+ k ran) *iop-cycles* (+ *iop-cycles* ran))))))
    (setq *iop-bus* 0 *iop-insns* (+ *iop-insns* k))
    k))

(defun iop-call (addr a0 a1 sp n)
  "call the guest function at ADDR (a0, a1, its stack at SP) and run the IOP until it returns, N steps at most
   -> its result (v0), or #xFFFFFFFF with a word said when it did not return"
  (declare (type (unsigned-byte 32) addr a0 a1 sp n))
  (setq *iop-halt* 0)
  (iop-call-guest addr a0 a1 sp +iop-cont-test+)
  (iop-run n)
  (if (= *iop-halt* 1)
      (progn (setq *iop-halt* 0) *iop-result*)
      (progn (say 0 "iop: the call of " (hex addr 8) " did not return in " (udec n) " steps")
             #xFFFFFFFF)))
