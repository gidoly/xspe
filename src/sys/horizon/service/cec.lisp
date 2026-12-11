;;;; cec.lisp - Horizon cec IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for cec promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::cec::ICecManager" 0 "RegisterCallback"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (out-put out-raw 8 1)
  (sysmisc-event out-handle0 0))

(defipc-command "nn::cec::ICecManager" 1 "UnregisterCallback"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::cec::ICecManager" 2 "TriggerSystemEvent"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::cec::ICecManager" 3 "PerformAction"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 4 "QueryState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x18 8)))
  (sysg-zero-out out-raw 24)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 5 "OnSystemEvent"
  :outs ((out-raw (bytes #x20 8)))
  (sysg-zero-out out-raw 32)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 6 "CancelCurrentCall"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 100 "GetHdcpServiceObject"
  :out-objects ((out-obj0 "nn::hdcp::detail::IHdcpController"))
  (sysmisc-give out-obj0 "nn::hdcp::detail::IHdcpController"))
