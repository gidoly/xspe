;;;; aocsrv.lisp - Horizon aocsrv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for aocsrv promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 300 "SetupHostAddOnContent"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 301 "GetRegisteredAddOnContentPath"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 302 "UpdateCachedList"
  rc-ok)
