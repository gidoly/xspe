;;;; tc.lisp - Horizon tc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for tc promoted from service/stubs.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 8) *tc-mode* *tc-fan-ctrl*)
         (type (unsigned-byte 32) *tc-cmd11-ev*))

(defparameter *tc-mode* 0)

(defparameter *tc-fan-ctrl* 1)

(defparameter *tc-cmd11-ev* event-max)

(defun tc-reset ()
  "reset tc mode and fan control flag at boot (services-reset, hooks.lisp)"
  (setq *tc-mode* 0 *tc-fan-ctrl* 1 *tc-cmd11-ev* event-max)
  nil)

(defmacro tc-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::tc::IManager" 1 "GetThermalEvent"
  rc-ok)

(defipc-command "nn::tc::IManager" 2 "IsActionAllowed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::tc::IManager" 3 "EnableVirtualTemperature"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-tc-virt-en* 1) rc-ok)

(defipc-command "nn::tc::IManager" 4 "DisableVirtualTemperature"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-tc-virt-en* 0) rc-ok)

(defipc-command "nn::tc::IManager" 5 "SetVirtualTemperature"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-tc-virt-temp* (wr32 (+ in-raw 4))) rc-ok)

(defipc-command "nn::tc::IManager" 6 "EnableFanControl"
  (setq *tc-fan-ctrl* 1) rc-ok)

(defipc-command "nn::tc::IManager" 7 "DisableFanControl"
  (setq *tc-fan-ctrl* 0) rc-ok)

(defipc-command "nn::tc::IManager" 10 "LoadAndApplySettings"
  rc-ok)

(defipc-command "nn::tc::IManager" 11 "Cmd11"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (tc-give-event *tc-cmd11-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::tc::IManager" 12 "Cmd12"
  :outs ((out-raw (bytes #x20 8)))
  (sysg-zero-out out-raw 32)
  rc-ok)

(defipc-command "nn::tc::IManager" 13 "Cmd13"
  :outs ((out-raw (bytes #x70 8)))
  (sysg-zero-out out-raw 112)
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::tc::IManager" 0 "SetOperationMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *tc-mode* (logand (wr32 in-raw) #xFF))
  rc-ok)

(defipc-command "nn::tc::IManager" 8 "IsFanControlEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *tc-fan-ctrl*)
  rc-ok)

(defipc-command "nn::tc::IManager" 9 "GetSkinTemperatureMilliC"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 35000)
  rc-ok)
