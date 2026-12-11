;;;; ro.lisp - Horizon ro IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ro promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::ro::detail::IDebugMonitorInterface" 0 "GetProcessModuleInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)
