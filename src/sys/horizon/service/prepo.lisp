;;;; prepo.lisp - Horizon prepo IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for prepo promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30400 "GetStatistics"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30401 "GetThroughputHistory"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30500 "GetLastUploadError"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30600 "GetApplicationUploadSummary"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 50100 "ReadAllApplicationReportFiles"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)
