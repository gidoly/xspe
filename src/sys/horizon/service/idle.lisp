;;;; idle.lisp - Horizon idle IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for idle promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 0 "GetAutoPowerDownEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 1 "IsAutoPowerDownRequested100302"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 2 "Cmd2"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 3 "SetHandlingContext"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 4 "LoadAndApplySettings"
  rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 5 "ReportUserIsActive"
  rc-ok)
