;;;; clkrst.lisp - Horizon clkrst IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for clkrst promoted from service/stubs.

(in-package :os.horizon.service)

;;;; UNVERIFIED: clkrst HLE rate/parent/possible-rates tables without retail Switch 1 HW validation.
(declaim (type (simple-array (unsigned-byte 32) (128))
               *clkrst-rates* *clkrst-min-volt* *clkrst-parent* *clkrst-module*))
(declaim (type (simple-array (unsigned-byte 8) (128)) *clkrst-enabled* *clkrst-reset* *clkrst-power*))
(declaim (type (unsigned-byte 32) *clkrst-mgr-tbl-ev* *clkrst-imm-tbl-ev*))

(defparameter *clkrst-rates* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *clkrst-min-volt* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *clkrst-parent* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *clkrst-module* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *clkrst-enabled* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *clkrst-reset* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *clkrst-power* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *clkrst-mgr-tbl-ev* event-max)
(defparameter *clkrst-imm-tbl-ev* event-max)

(defun clkrst-reset ()
  "reset clkrst rate/enable/reset/power/parent/module tables at boot (services-reset, hooks.lisp)"
  (dotimes (i 128)
    (setf (aref *clkrst-rates* i) 0 (aref *clkrst-min-volt* i) 0
          (aref *clkrst-parent* i) 0 (aref *clkrst-module* i) 0
          (aref *clkrst-enabled* i) 1 (aref *clkrst-reset* i) 0 (aref *clkrst-power* i) 1))
  (setq *clkrst-mgr-tbl-ev* event-max *clkrst-imm-tbl-ev* event-max)
  nil)

(defmacro clkrst-give-event (out-handle slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

(defipc-command "nn::clkrst::IArbitrationManager" 0 "ReleaseControl_2"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 1 "GetTemperatureThresholds"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 2 "NotifyTemperature"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 3 "GetClkrstStateTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::clkrst::IClkrstManager" 4 "GetClkrstStateTableUpdateEvent"
  :out-handles ((out-handle0 copy))
  (clkrst-give-event out-handle0 *clkrst-mgr-tbl-ev*))

(defipc-command "nn::clkrst::IClkrstManager" 5 "GetClkrstStateTableCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 6 "PrintClockTree"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 2 "AssertReset"
  (when (< self 128) (setf (aref *clkrst-reset* self) 1))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 3 "DeassertReset"
  (when (< self 128) (setf (aref *clkrst-reset* self) 0))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 4 "EnablePower"
  (when (< self 128) (setf (aref *clkrst-power* self) 1))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 5 "DisablePower"
  (when (< self 128) (setf (aref *clkrst-power* self) 0))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 9 "SetMinimumVoltageClockRate"
  :args ((in-raw (bytes #x4 4)))
  (when (< self 128) (setf (aref *clkrst-min-volt* self) (wr32 in-raw)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 10 "GetPossibleClockRates"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysh-zero-out out-raw 8)
  (let* ((req (wr32 in-raw))
         (cap (truncate buf0-size 4))
         (n (min req (min cap 4))))
    (declare (type (unsigned-byte 32) req cap n))
    ;; UNVERIFIED: synthetic standard Switch clock table (307.2, 612, 1020, 1581 MHz).
    (when (>= n 1) (ww32 buf0 307200000))
    (when (>= n 2) (ww32 (+ buf0 4) 612000000))
    (when (>= n 3) (ww32 (+ buf0 8) 1020000000))
    (when (>= n 4) (ww32 (+ buf0 12) 1581000000))
    (out-put out-raw 4 n)
    (out-put (+ out-raw 4) 4 1))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 11 "GetDvfsTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22) (buf1 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 12 "IsParentClock"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (let ((q (wr32 in-raw))
        (cur (if (< self 128) (aref *clkrst-parent* self) 0)))
    (declare (type (unsigned-byte 32) q cur))
    (out-put out-raw 1 (if (and (/= cur 0) (= cur q)) 1 0)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 13 "SetParentClock"
  :args ((in-raw (bytes #x4 4)))
  (when (< self 128)
    (setf (aref *clkrst-parent* self) (wr32 in-raw)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 14 "Cmd14"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 15 "Cmd15"
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::clkrst::IClkrstManager" 0 "OpenSession"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::clkrst::IClkrstSession"))
  (let ((r (misc-give out-obj0 "nn::clkrst::IClkrstSession"))
        (mod (wr32 in-raw)))
    (declare (type (unsigned-byte 32) r mod))
    (when (= r rc-ok)
      (let ((slot (- out-obj0 1)))
        (declare (type (unsigned-byte 32) slot))
        (when (< slot 128)
          (setf (aref *clkrst-rates* slot) #x60000000 (aref *clkrst-min-volt* slot) 0
                (aref *clkrst-parent* slot) 0 (aref *clkrst-module* slot) mod
                (aref *clkrst-enabled* slot) 1 (aref *clkrst-reset* slot) 0 (aref *clkrst-power* slot) 1))))
    r))

(defipc-command "nn::clkrst::IClkrstSession" 0 "EnableClock"
  (when (< self 128) (setf (aref *clkrst-enabled* self) 1))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 1 "DisableClock"
  (when (< self 128) (setf (aref *clkrst-enabled* self) 0))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 6 "GetModuleState"
  :outs ((out-raw (bytes #xC 4)))
  ;; UNVERIFIED: flags layout beyond clock_enabled(+0) and clock_rate(+4)
  (misc-zero-raw out-raw 12)
  (out-put out-raw 1 (if (< self 128) (aref *clkrst-enabled* self) 1))
  (out-put (+ out-raw 1) 1 (if (< self 128) (aref *clkrst-reset* self) 0))
  (out-put (+ out-raw 2) 1 (if (< self 128) (aref *clkrst-power* self) 1))
  (out-put (+ out-raw 4) 4 (if (< self 128) (aref *clkrst-rates* self) #x60000000))
  (out-put (+ out-raw 8) 4 (if (< self 128) (aref *clkrst-min-volt* self) 0))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 7 "SetClockRate"
  :args ((in-raw (bytes #x4 4)))
  (when (< self 128) (setf (aref *clkrst-rates* self) (wr32 in-raw)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 8 "GetClockRate"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (< self 128) (aref *clkrst-rates* self) #x60000000))
  rc-ok)

;; UNVERIFIED: IImmediateManager commands promoted from stubs/clkrst.lisp
(defipc-interface "nn::clkrst::IImmediateManager" :prefix "clkrstimm" :fallback "stub_ok")

(defipc-command "nn::clkrst::IImmediateManager" 0 "OpenSession"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::clkrst::IClkrstSession"))
  (let ((r (misc-give out-obj0 "nn::clkrst::IClkrstSession"))
        (mod (wr32 in-raw)))
    (declare (type (unsigned-byte 32) r mod))
    (when (= r rc-ok)
      (let ((slot (- out-obj0 1)))
        (declare (type (unsigned-byte 32) slot))
        (when (< slot 128)
          (setf (aref *clkrst-rates* slot) #x60000000 (aref *clkrst-min-volt* slot) 0
                (aref *clkrst-parent* slot) 0 (aref *clkrst-module* slot) mod
                (aref *clkrst-enabled* slot) 1 (aref *clkrst-reset* slot) 0 (aref *clkrst-power* slot) 1))))
    r))

(defipc-command "nn::clkrst::IImmediateManager" 1 "GetTemperatureThresholds"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IImmediateManager" 2 "NotifyTemperature"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IImmediateManager" 3 "GetClkrstStateTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::clkrst::IImmediateManager" 4 "GetClkrstStateTableUpdateEvent"
  :out-handles ((out-handle0 copy))
  (clkrst-give-event out-handle0 *clkrst-imm-tbl-ev*))

(defipc-command "nn::clkrst::IImmediateManager" 5 "GetClkrstStateTableCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IImmediateManager" 6 "PrintClockTree"
  rc-ok)
