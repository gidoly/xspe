;;;; npns.lisp - the IPC declarations of npns's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::npns::ICreateTokenAsyncContext" :fallback "stub_ok")
(defipc-interface "nn::npns::IFuture" :fallback "stub_ok")
(defipc-interface "nn::npns::INotificationReceiver" :fallback "stub_ok")
(defipc-interface "nn::npns::INpnsSystem" :services ("npns:s") :fallback "stub_ok")
(defipc-interface "nn::npns::INpnsUser" :services ("npns:u") :fallback "stub_ok")
(defipc-interface "nn::npns::ISubscriptionUpdateNotifier" :fallback "stub_ok")

(defipc-command "nn::npns::ICreateTokenAsyncContext" 1 "GetFinishEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::ICreateTokenAsyncContext" 2 "Cancel"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::ICreateTokenAsyncContext" 3 "GetResult"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::ICreateTokenAsyncContext" 10 "GetToken"
  :outs ((out-raw (bytes #x28 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INotificationReceiver" 1 "ListenTo"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INotificationReceiver" 2 "ListenToMyApplicationId"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INotificationReceiver" 3 "Receive"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INotificationReceiver" 4 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsSystem" 1 "ListenAll"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsSystem" 5 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsSystem" 7 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsSystem" 13 "QueryIsTopicExist"
  :unserved t :nosig t :firmware "1.0.0-17.0.1")

(defipc-command "nn::npns::INpnsSystem" 34 "SetBaasDeviceAccountIdList"
  :unserved t :nosig t :firmware "7.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 103 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsSystem" 120 "CreateNotificationReceiver"
  :out-objects ((out-obj0 "nn::npns::INotificationReceiver"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsSystem" 301 "GetPassword"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 302 "GetAllImmigration"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 303 "GetNotificationHistories"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 304 "GetPersistentConnectionSummary"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 305 "GetDigitalTwinSummary"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 306 "GetDigitalTwinValue"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsUser" 1 "ListenAll"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 2 "ListenTo"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 3 "Receive"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 4 "ReceiveRaw"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 5 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 7 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 21 "CreateToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x28 8)))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 23 "DestroyToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 25 "QueryIsTokenValid"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 26 "ListenToMyApplicationId"
  :args ((pid pid))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 101 "Suspend"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 102 "Resume"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 103 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 120 "CreateNotificationReceiver"
  :out-objects ((out-obj0 "nn::npns::INotificationReceiver"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::npns::INpnsUser" 154 "CreateTokenAsync"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  :unserved t :unsorted t :firmware "12.0.0+" :layout "ns1/23.0.1")
