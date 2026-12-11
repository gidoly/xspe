;;;; ns.lisp - Horizon ns IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ns promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-interface "nn::ns::detail::ISystemUpdateControl" :prefix "ns-suc" :fallback "stub_ok")
(defipc-interface "nn::ns::detail::ISystemUpdateInterface" :prefix "ns-sui" :fallback "stub_ok")

(defipc-command "nn::ns::detail::ISystemUpdateControl" 0 "HasDownloaded"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 1 "RequestCheckLatestUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 2 "RequestDownloadLatestUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 3 "GetDownloadProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 4 "ApplyDownloadedUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 5 "RequestPrepareCardUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 6 "GetPrepareCardUpdateProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 7 "HasPreparedCardUpdate"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 8 "ApplyCardUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 9 "GetDownloadedEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 10 "GetDownloadedEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 11 "SetupCardUpdate"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 12 "GetPreparedCardUpdateEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 13 "GetPreparedCardUpdateEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 14 "SetupCardUpdateViaSystemUpdater"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 15 "HasReceived"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 16 "RequestReceiveSystemUpdate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 17 "GetReceiveProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 18 "ApplyReceivedUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 19 "GetReceivedEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 20 "GetReceivedEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 21 "SetupToReceiveSystemUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 22 "RequestCheckLatestUpdateIncludesRebootlessUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 0 "GetBackgroundNetworkUpdateState"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 1 "OpenSystemUpdateControl"
  :out-objects ((out-obj0 "nn::ns::detail::ISystemUpdateControl"))
  (sysmisc-give out-obj0 "nn::ns::detail::ISystemUpdateControl"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 2 "NotifyExFatDriverRequired"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 3 "ClearExFatDriverStatusForDebug"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 4 "RequestBackgroundNetworkUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 5 "NotifyBackgroundNetworkUpdate"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 6 "NotifyExFatDriverDownloadedForDebug"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 9 "GetSystemUpdateNotificationEventForContentDelivery"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 10 "NotifySystemUpdateForContentDelivery"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 11 "PrepareShutdown"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 16 "DestroySystemUpdateTask"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 17 "RequestSendSystemUpdate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 18 "GetSendSystemUpdateProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)
