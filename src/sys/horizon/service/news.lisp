;;;; news.lisp - Horizon news IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for news promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::news::detail::ipc::INewsService" 10100 "PostLocalNews"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 20100 "SetPassphrase"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30100 "GetSubscriptionStatus"
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30101 "GetTopicList"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30200 "IsSystemUpdateRequired"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30300 "RequestImmediateReception"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40100 "SetSubscriptionStatus"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40101 "RequestAutoSubscription"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40200 "ClearStorage"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40201 "ClearSubscriptionStatusAll"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 90100 "GetNewsDatabaseDump"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30110 "Cmd30110"
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30201 "CMd30201"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysg-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30210 "Cmd30210"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30400 "DecodeArchiveFile"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30500 "Cmd30500"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::news::detail::ipc::INewsService" 30900 "Cmd30900"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30901 "Cmd30901"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30902 "Cmd30902"
  rc-ok)
