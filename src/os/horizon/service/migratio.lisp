;;;; migratio.lisp - Horizon migratio IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for migratio promoted from service/stubs.

(in-package :os.horizon.service)

(defipc-interface "nn::migration::detail::IAsyncContext" :prefix "si-migra-iasynccont" :fallback "stub_ok")
(defipc-interface "nn::migration::savedata::IClient" :prefix "si-migra-iclient" :fallback "stub_ok")
(defipc-interface "nn::migration::savedata::IServer" :prefix "si-migra-iserver" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IClient" :prefix "si-migra-iclient-2" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IServer" :prefix "si-migra-iserver-2" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IService" :prefix "si-migra-iservice" :fallback "stub_ok")

(defipc-command "nn::migration::detail::IAsyncContext" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::migration::detail::IAsyncContext" 1 "Cancel"
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::migration::detail::IAsyncContext" 2 "HasDone"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (= (aref *obj-data* self) 0) 1 0)) rc-ok)

(defipc-command "nn::migration::detail::IAsyncContext" 3 "GetResult"
  rc-ok)

(defipc-command "nn::migration::savedata::IClient" 0 "GetClientProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 100 "GetConnectionRequirement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 200 "ScanServersAsync"
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::savedata::IClient" 201 "ListServers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 210 "ConnectByServerIdAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 220 "AcceptAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 300 "GetStorageShortfall"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 301 "GetTotalTransferInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 302 "GetImmigrantUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 303 "GetApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 304 "ListApplicationIds"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 310 "GetCurrentTransferInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 320 "TransferNextAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 350 "SuspendAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 400 "CompleteAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 996 "DebugTryGetState"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 997 "DebugSynchronizeStateInFinalization"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 998 "DebugSynchronizeStateInFinalization_998"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 999 "DebugSynchronizeStateFinalizedAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 0 "GetUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 2 "GetServerProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 3 "ListApplicationIds"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 100 "PrepareAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 101 "GetConnectionRequirement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 200 "WaitConnectionAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 201 "GetClientProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 210 "WaitAcceptanceAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 300 "ProcessTransferAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 400 "CompleteAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 998 "DebugTryGetState"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 999 "DebugWaitStateSynchronizationFinalizedAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 0 "GetClientProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::user::IClient" 10 "CreateLoginSession"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IClient" 11 "GetNetworkServiceAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::user::IClient" 12 "GetUserNickname"
  :outs ((out-raw (bytes #x21 1)))
  (sysh-zero-out out-raw 33) rc-ok)

(defipc-command "nn::migration::user::IClient" 13 "GetUserProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IClient" 100 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 101 "GetConnectionRequirement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::user::IClient" 102 "Cmd102"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::user::IClient" 200 "ScanServersAsync"
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::user::IClient" 201 "ListServers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IClient" 210 "ConnectByServerIdAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::user::IClient" 300 "GetStorageShortfall"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::user::IClient" 301 "GetTotalTransferInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IClient" 302 "GetImmigrantUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IClient" 310 "GetCurrentTransferInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IClient" 311 "GetCurrentRelatedApplications"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IClient" 320 "TransferNextAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 350 "SuspendAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 400 "CompleteAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 500 "Abort"
  rc-ok)

(defipc-command "nn::migration::user::IClient" 999 "DebugSynchronizeStateInFinalizationAsync"
  :out-objects ((out-obj0 "nn::nfp::detail::IDebug"))
  (sysmisc-give out-obj0 "nn::nfp::detail::IDebug"))

(defipc-command "nn::migration::user::IServer" 0 "GetUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IServer" 1 "GetServerProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::user::IServer" 100 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 101 "GetConnectionRequirement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::user::IServer" 102 "Cmd102"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::user::IServer" 200 "WaitConnectionAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 201 "GetClientProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::user::IServer" 202 "AcceptConnectionAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 203 "DeclineConnectionAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 300 "ProcessTransferAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 400 "CompleteAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 500 "Abort"
  rc-ok)

(defipc-command "nn::migration::user::IService" 0 "Cmd0"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::migration::user::IService" 1 "Cmd1"
  rc-ok)

(defipc-command "nn::migration::user::IService" 2 "Cmd2"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::migration::user::IService" 11 "Cmd11"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 100 "CreateUserMigrationServer"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::user::IService" 101 "ResumeUserMigrationServer"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::user::IService" 200 "CreateUserMigrationClient"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::user::IClient"))
  (sysmisc-give out-obj0 "nn::migration::user::IClient"))

(defipc-command "nn::migration::user::IService" 201 "ResumeUserMigrationClient"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::user::IClient"))
  (sysmisc-give out-obj0 "nn::migration::user::IClient"))

(defipc-command "nn::migration::user::IService" 1010 "TryGetLastSaveDataMigrationInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 1100 "CreateSaveDataMigrationServer"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x5))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IServer"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IServer"))

(defipc-command "nn::migration::user::IService" 1101 "TryGetLastSaveDataMigrationInfo_1101"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IServer"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IServer"))

(defipc-command "nn::migration::user::IService" 1110 "Cmd1110"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x5))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IServer"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IServer"))

(defipc-command "nn::migration::user::IService" 1200 "CreateSaveDataMigrationClient"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IClient"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IClient"))

(defipc-command "nn::migration::user::IService" 1201 "ResumeSaveDataMigrationClient"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IClient"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IClient"))

(defipc-command "nn::migration::user::IService" 2001 "Cmd2xxx"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 2010 "Cmd2xxx_2010"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 2100 "Cmd2xxx_2100"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2110 "Cmd2xxx_2110"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2200 "Cmd2xxx_2200"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2210 "Cmd2xxx_2210"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2220 "Cmd2xxx_2220"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 2230 "Cmd2xxx_2230"
  rc-ok)

(defipc-command "nn::migration::user::IService" 2231 "Cmd2xxx_2231"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::user::IService" 2232 "Cmd2xxx_2232"
  :outs ((out-raw (bytes #x21 1)))
  (sysh-zero-out out-raw 33) rc-ok)

(defipc-command "nn::migration::user::IService" 2233 "Cmd2xxx_2233"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IService" 2234 "Cmd2xxx_2234"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IService" 2250 "Cmd2xxx_2250"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2260 "Cmd2xxx_2260"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2270 "Cmd2xxx_2270"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::migration::user::IService" 2280 "Cmd2xxx_2280"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IService" 2310 "Cmd2xxx_2310"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2400 "Cmd2xxx_2400"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2420 "Cmd2xxx_2420"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))
