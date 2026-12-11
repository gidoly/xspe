;;;; pdm.lisp - the IPC declarations of pdm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::pdm::detail::INotifyService" :services ("pdm:ntfy") :fallback "stub_ok")
(defipc-interface "nn::pdm::detail::IQueryService" :services ("pdm:qry") :fallback "stub_ok")

(defipc-command "nn::pdm::detail::IQueryService" 0 "QueryAppletEvent"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "QueryAppletEvent 0.0.0+; QueryApplicationEvent 1.0.0-7.0.1" :layout "ns1/23.0.1")

(defipc-command "nn::pdm::detail::IQueryService" 1 "QueryPlayStatistics"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")

(defipc-command "nn::pdm::detail::IQueryService" 2 "QueryPlayStatisticsByUserAccountId"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")

(defipc-command "nn::pdm::detail::IQueryService" 3 "QueryPlayStatisticsByNetworkServiceAccountId"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")

(defipc-command "nn::pdm::detail::IQueryService" 4 "QueryPlayStatisticsByApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x48 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pdm::detail::IQueryService" 5 "QueryPlayStatisticsByApplicationIdAndUserAccountId"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x48 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pdm::detail::IQueryService" 6 "QueryPlayStatisticsByApplicationIdAndNetworkServiceAccountId"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")

(defipc-command "nn::pdm::detail::IQueryService" 7 "QueryLastPlayTimeV0"
  :unserved t :nosig t :firmware "QueryLastPlayTime 1.0.0-9.2.0; QueryLastPlayTimeV0 10.0.0-14.1.2")

(defipc-command "nn::pdm::detail::IQueryService" 8 "QueryPlayEvent"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::pdm::detail::IQueryService" 13 "QueryApplicationPlayStatisticsForSystemV0"
  :unserved t :nosig t :firmware "QueryApplicationPlayStatisticsForSystem 5.0.0-9.2.0; QueryApplicationPlayStatisticsForSystemV0 10.0.0-14.1.2")

(defipc-command "nn::pdm::detail::IQueryService" 14 "QueryRecentlyPlayedApplication"
  :unserved t :nosig t :firmware "6.0.0-14.1.2")

(defipc-command "nn::pdm::detail::IQueryService" 15 "GetRecentlyPlayedApplicationUpdateEvent"
  :unserved t :nosig t :firmware "6.0.0-14.1.2")

(defipc-command "nn::pdm::detail::IQueryService" 16 "QueryApplicationPlayStatisticsByUserAccountIdForSystemV0"
  :unserved t :nosig t :firmware "QueryApplicationPlayStatisticsByUserAccountIdForSystem 6.0.0-9.2.0; QueryApplicationPlayStatisticsByUserAccountIdForSystemV0 10.0.0-14.1.2")
