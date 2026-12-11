;;;; uart.lisp - Horizon uart IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for uart promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 8) *sg-uart-open*)
)

(defparameter *sg-uart-open* 0)

(defun uart-reset ()
  "reset uart batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-uart-open* 0)
  nil)

(defipc-command "nn::uart::IManager" 0 "HasPort"
  rc-ok)

(defipc-command "nn::uart::IManager" 1 "HasPortForDev"
  rc-ok)

(defipc-command "nn::uart::IManager" 2 "IsSupportedBaudRate"
  rc-ok)

(defipc-command "nn::uart::IManager" 3 "IsSupportedBaudRateForDev"
  rc-ok)

(defipc-command "nn::uart::IManager" 4 "IsSupportedFlowControlMode"
  rc-ok)

(defipc-command "nn::uart::IManager" 5 "IsSupportedFlowControlModeForDev"
  rc-ok)

(defipc-command "nn::uart::IManager" 6 "CreatePortSession"
  :out-objects ((out-obj0 "nn::uart::IPortSession"))
  (sysmisc-give out-obj0 "nn::uart::IPortSession"))

(defipc-command "nn::uart::IManager" 7 "IsSupportedPortEvent"
  rc-ok)

(defipc-command "nn::uart::IManager" 8 "IsSupportedPortEventForDev"
  rc-ok)

(defipc-command "nn::uart::IManager" 9 "IsSupportedDeviceVariation"
  rc-ok)

(defipc-command "nn::uart::IManager" 10 "IsSupportedDeviceVariationForDev"
  rc-ok)

(defipc-command "nn::uart::IPortSession" 0 "OpenPort"
  :args ((in-raw (bytes #x28 8)))
  :handles ((handle0 copy) (handle1 copy))
  :outs ((out-raw (bytes #x1 1)))
  (setq *sg-uart-open* 1) (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::uart::IPortSession" 1 "OpenPortForDev"
  :args ((in-raw (bytes #x28 8)))
  :handles ((handle0 copy) (handle1 copy))
  :outs ((out-raw (bytes #x1 1)))
  (setq *sg-uart-open* 1) (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::uart::IPortSession" 2 "GetWritableLength"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 4096) rc-ok)

(defipc-command "nn::uart::IPortSession" 3 "Send_2"
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 buf0-size) rc-ok)

(defipc-command "nn::uart::IPortSession" 4 "GetReadableLength"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::uart::IPortSession" 5 "Receive_2"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::uart::IPortSession" 6 "BindPortEvent"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (out-put out-raw 1 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::uart::IPortSession" 7 "UnbindPortEvent"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::uart::IPortSession" 8 "OpenPort2"
  :args ((in-raw (bytes #x28 8)))
  :handles ((handle0 copy) (handle1 copy))
  rc-ok)
