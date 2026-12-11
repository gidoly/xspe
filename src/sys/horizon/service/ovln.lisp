;;;; ovln.lisp - Horizon ovln IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ovln promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::ovln::ISenderService" 0 "OpenSender"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::ovln::ISender"))
  (sysmisc-give out-obj0 "nn::ovln::ISender"))

(defipc-command "nn::ovln::ISender" 0 "Send"
  :args ((in-raw (bytes #x88 8)))
  rc-ok)

(defipc-command "nn::ovln::ISender" 1 "GetUnreceivedMessageCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::ovln::IReceiverService" 0 "OpenReceiver"
  :out-objects ((out-obj0 "nn::ovln::IReceiver"))
  (sysmisc-give out-obj0 "nn::ovln::IReceiver"))

(defipc-command "nn::ovln::IReceiver" 0 "AddSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 1 "RemoveSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 2 "GetReceiveEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ovln::IReceiver" 3 "Receive"
  :outs ((out-raw (bytes #x80 8)))
  (sysg-zero-out out-raw 128)
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 4 "ReceiveWithTick"
  :outs ((out-raw (bytes #x88 8)))
  (sysg-zero-out out-raw 136)
  rc-ok)
