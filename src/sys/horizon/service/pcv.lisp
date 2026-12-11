;;;; pcv.lisp - Horizon pcv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pcv promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::pcv::detail::IPcvService" 26 "GetFuseInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 27 "GetDramId"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::pcv::IArbitrationManager" 0 "ReleaseControl"
  rc-ok)

(defipc-command "nn::pcv::IImmediateManager" 0 "SetClockRate"
  rc-ok)
