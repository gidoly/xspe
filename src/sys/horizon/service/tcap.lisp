;;;; tcap.lisp - Horizon tcap IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for tcap promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::tcap::server::IManager" 0 "GetContinuousHighSkinTemperatureEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::tcap::server::IManager" 1 "SetOperationMode"
  rc-ok)

(defipc-command "nn::tcap::server::IManager" 2 "LoadAndApplySettings"
  rc-ok)
