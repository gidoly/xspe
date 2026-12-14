;;;; clkrst.lisp - Horizon clkrst IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for clkrst promoted from service/stubs.

(in-package :os.horizon.service)

(declaim (type (simple-array (unsigned-byte 32) (128)) *clkrst-rates* *clkrst-min-volt*))

(declaim (type (simple-array (unsigned-byte 8) (128)) *clkrst-enabled* *clkrst-reset* *clkrst-power*))

(defparameter *clkrst-rates* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *clkrst-min-volt* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))

(defparameter *clkrst-enabled* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *clkrst-reset* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *clkrst-power* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 1))

(defun clkrst-reset ()
  "reset clkrst rate/enable/reset/power tables at boot (services-reset, hooks.lisp)"
  (dotimes (i 128)
    (setf (aref *clkrst-rates* i) 0 (aref *clkrst-min-volt* i) 0
          (aref *clkrst-enabled* i) 1 (aref *clkrst-reset* i) 0 (aref *clkrst-power* i) 1))
  nil)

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

(defipc-command "nn::clkrst::IClkrstManager" 4 "GetClkrstStateTableUpdateEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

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
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 11 "GetDvfsTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22) (buf1 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 12 "IsParentClock"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 13 "SetParentClock"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 14 "Cmd14"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 15 "Cmd15"
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::clkrst::IClkrstManager" 0 "OpenSession"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::clkrst::IClkrstSession"))
  (let ((r (misc-give out-obj0 "nn::clkrst::IClkrstSession")))
    (when (= r rc-ok)
      (let ((slot (- out-obj0 1)))
        (declare (type (unsigned-byte 32) slot))
        (when (< slot 128)
          (setf (aref *clkrst-rates* slot) #x60000000 (aref *clkrst-min-volt* slot) 0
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
  (let ((r (misc-give out-obj0 "nn::clkrst::IClkrstSession")))
    (when (= r rc-ok)
      (let ((slot (- out-obj0 1)))
        (declare (type (unsigned-byte 32) slot))
        (when (< slot 128)
          (setf (aref *clkrst-rates* slot) #x60000000 (aref *clkrst-min-volt* slot) 0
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

(defipc-command "nn::clkrst::IImmediateManager" 4 "GetClkrstStateTableUpdateEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::clkrst::IImmediateManager" 5 "GetClkrstStateTableCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IImmediateManager" 6 "PrintClockTree"
  rc-ok)
