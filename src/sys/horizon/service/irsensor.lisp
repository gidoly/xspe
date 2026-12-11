;;;; irsensor.lisp - Horizon irsensor IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for irsensor promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *sh-irs-func*)
  (type (unsigned-byte 8) *sh-irs-active* *sh-irs-proc-run*)
)

(defparameter *sh-irs-active* 0)
(defparameter *sh-irs-func* 0)
(defparameter *sh-irs-proc-run* 0)

(defun irsensor-reset ()
  "reset irsensor batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-irs-active* 0 *sh-irs-func* 0 *sh-irs-proc-run* 0)
  nil)

(defipc-command "nn::irsensor::IIrSensorSystemServer" 500 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorSystemServer" 501 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorSystemServer" 502 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorSystemServer" 503 "EnableAppletToGetInput"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 302 "ActivateIrsensor"
  :args ((pid pid))
  (setq *sh-irs-active* 1) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 305 "StopImageProcessor"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-proc-run* 0) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 306 "RunMomentProcessor"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  (setq *sh-irs-proc-run* 1) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 307 "RunClusteringProcessor"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  (setq *sh-irs-proc-run* 2) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 308 "RunImageTransferProcessor"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  :handles ((handle0 copy))
  (setq *sh-irs-proc-run* 3) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 309 "GetImageTransferProcessorState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 310 "RunTeraPluginProcessor"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  (setq *sh-irs-proc-run* 4) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 312 "RunPointingProcessor"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  (setq *sh-irs-proc-run* 5) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 313 "SuspendImageProcessor"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-proc-run* 0) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 314 "CheckFirmwareVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 315 "SetFunctionLevel"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-func* (wr32 in-raw)) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 316 "RunImageTransferExProcessor"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :handles ((handle0 copy))
  (setq *sh-irs-proc-run* 6) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 317 "RunIrLedProcessor"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  (setq *sh-irs-proc-run* 7) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 318 "StopImageProcessorAsync"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-proc-run* 0) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 319 "ActivateIrsensorWithFunctionLevel"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-active* 1 *sh-irs-func* (wr32 in-raw)) rc-ok)
