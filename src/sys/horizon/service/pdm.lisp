;;;; pdm.lisp - Horizon pdm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pdm promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::pdm::detail::INotifyService" 0 "NotifyAppletEvent"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 2 "NotifyOperationModeChangeEvent"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 3 "NotifyPowerStateChangeEvent"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 4 "NotifyClearAllEvent"
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 5 "NotifyEventForDebug"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 6 "SuspendUserAccountEventService"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 7 "ResumeUserAccountEventService"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 8 "NotifyLibraryAppletEvent"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 9 "Cmd9"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 20 "Cmd20"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 30 "Cmd30"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 100 "Cmd100"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::pdm::detail::INotifyService" 101 "Cmd101"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::pdm::detail::IQueryService" 9 "GetAvailablePlayEventRange"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 10 "QueryAccountEvent"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 11 "QueryAccountPlayEvent"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 12 "GetAvailableAccountPlayEventRange"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 17 "QueryLastPlayTime"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 18 "QueryApplicationPlayStatisticsForSystem"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 19 "QueryApplicationPlayStatisticsByUserAccountIdForSystem"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 30 "Cmd30"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 31 "Cmd31"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 100 "Cmd100"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 110 "Cmd110"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 118 "Cmd118"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 119 "Cmd119"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::pdm::detail::IQueryService" 0 "QueryAppletEvent"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (misc-zero-buf buf0 buf0-size)
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 4 "QueryPlayStatisticsByApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x48 8)))
  (misc-zero-raw out-raw #x48)
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 5 "QueryPlayStatisticsByApplicationIdAndUserAccountId"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x48 8)))
  (misc-zero-raw out-raw #x48)
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 8 "QueryPlayEvent"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (misc-zero-buf buf0 buf0-size)
  (out-put out-raw 4 0)
  rc-ok)
