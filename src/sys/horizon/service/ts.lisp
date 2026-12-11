;;;; ts.lisp - Horizon ts IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ts promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *sg-ts-alert* *sg-ts-therm*)
  (type (unsigned-byte 8) *sg-ts-mode*)
)

(defparameter *sg-ts-alert* 85000)
(defparameter *sg-ts-mode* 0)
(defparameter *sg-ts-therm* 95000)

(defun ts-reset ()
  "reset ts batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-ts-alert* 85000 *sg-ts-mode* 0 *sg-ts-therm* 95000)
  nil)

(defipc-command "nn::ts::server::IMeasurementServer" 0 "GetTemperatureRange"
  rc-ok)

(defipc-command "nn::ts::server::IMeasurementServer" 1 "GetTemperature"
  rc-ok)

(defipc-command "nn::ts::server::IMeasurementServer" 2 "SetMeasurementMode"
  rc-ok)

(defipc-command "nn::ts::server::IMeasurementServer" 3 "GetTemperatureMilliC"
  rc-ok)

(defipc-command "nn::ts::server::IMeasurementServer" 4 "OpenSession_2"
  :out-objects ((out-obj0 "nn::ts::server::ISession"))
  (sysmisc-give out-obj0 "nn::ts::server::ISession"))

(defipc-command "nn::ts::server::ISession" 1 "Cmd1"
  rc-ok)

(defipc-command "nn::ts::server::ISession" 2 "SetMeasurementMode"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-ts-mode* (wr8 in-raw)) rc-ok)

(defipc-command "nn::ts::server::ISession" 3 "Cmd3"
  rc-ok)

(defipc-command "nn::ts::server::ISession" 5 "SetAlertThreshold"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-ts-alert* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ts::server::ISession" 6 "SetThermThreshold"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-ts-therm* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ts::server::ISession" 7 "GetTemperatureWithError"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (/= *sg-tc-virt-en* 0) *sg-tc-virt-temp* 35000)) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::ts::server::ISession" 0 "GetTemperatureRange"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 4 0)
  (out-put (+ out-raw 4) 4 90000)
  rc-ok)

(defipc-command "nn::ts::server::ISession" 4 "GetTemperature"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 35000)                     ; 35 C in milli-C
  rc-ok)
