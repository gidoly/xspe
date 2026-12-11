;;;; fatalsrv.lisp - Horizon fatalsrv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for fatalsrv promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::fatalsrv::IPrivateService" 0 "GetFatalEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::fatalsrv::IPrivateService" 10 "GetFatalContext"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::fatalsrv::IService" 3 "Cmd3"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)
