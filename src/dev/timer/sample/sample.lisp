;;;; sample.lisp - instructional timer device: deterministic cycle-driven countdown + IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a timer, counter, or RTC under src/dev/timer/:
;;;;   - Derive from DEV (:include dev) for reload/count/control/status MMIO.
;;;;   - Advance purely from virtual guest cycles passed to SAMPLE-TIMER-TICK
;;;;     (never reading host wall clocks or sleeping).

(in-package :dev.timer.sample)

(defconstant +reg-ctrl+ #x00)       ; bit 0: enable, bit 1: periodic, bit 2: irq-enable
(defconstant +reg-reload+ #x04)     ; reload value
(defconstant +reg-count+ #x08)      ; current countdown value
(defconstant +reg-status+ #x0C)     ; bit 0: expired (W1C)

(defstruct (sample-timer (:include dev) (:conc-name stim-))
  (ticks 0 :type u64))

(defun sample-timer-reset (tm)
  (declare (type sample-timer tm))
  (dev-reset tm)
  (setf (stim-ticks tm) 0)
  nil)

(defun sample-timer-tick (tm cycles)
  "Advance timer by CYCLES of the machine's virtual clock."
  (declare (type sample-timer tm) (type u32 cycles))
  (setf (stim-ticks tm) (+ (stim-ticks tm) cycles))
  (when (logbitp 0 (dev-reg tm +reg-ctrl+))
    (let ((cnt (dev-reg tm +reg-count+)))
      (declare (type u32 cnt))
      (if (> cnt cycles)
          (setf (dev-reg tm +reg-count+) (- cnt cycles))
          (progn
            (dev-set-bits tm +reg-status+ 1)
            (when (logbitp 2 (dev-reg tm +reg-ctrl+))
              (setf (dev-irq tm) 1))
            (if (logbitp 1 (dev-reg tm +reg-ctrl+))
                (setf (dev-reg tm +reg-count+) (dev-reg tm +reg-reload+))
                (progn
                  (setf (dev-reg tm +reg-count+) 0)
                  (dev-clear-bits tm +reg-ctrl+ 1)))))))
  nil)

(defun sample-timer-read (tm off)
  (declare (type sample-timer tm) (type u32 off))
  (dev-read tm off))

(defun sample-timer-write (tm off v mask)
  (declare (type sample-timer tm) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-status+
     (dev-w1c tm +reg-status+ v mask)
     (when (= (logand (dev-reg tm +reg-status+) 1) 0)
       (setf (dev-irq tm) 0)))
    (otherwise
     (dev-store tm off v mask)))
  nil)
