;;;; hidbus.lisp - Horizon hidbus IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for hidbus promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::hidbus::IHidbusServer" 1 "GetBusHandle"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 1) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 2 "IsExternalDeviceConnected"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 3 "Initialize"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 4 "Finalize"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 5 "EnableExternalDevice"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 6 "GetExternalDeviceId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 7 "SendCommandAsync"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 8 "GetSendCommandAsynceResult"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 9 "SetEventForSendCommandAsycResult"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hidbus::IHidbusServer" 10 "GetSharedMemoryHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hidbus::IHidbusServer" 11 "EnableJoyPollingReceiveMode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 12 "DisableJoyPollingReceiveMode"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 13 "GetPollingData"
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 14 "SetStatusManagerType"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 500 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 501 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 502 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)
