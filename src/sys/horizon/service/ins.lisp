;;;; ins.lisp - Horizon ins IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ins promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::ins::IReceiverManager" 0 "GetInputSourceState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::ins::IReceiverManager" 1 "GetTriggerTargetEvent"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ins::ISenderManager" 0 "GetNotifyEvent"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))
